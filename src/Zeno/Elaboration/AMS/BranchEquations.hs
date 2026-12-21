{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.AMS.BranchEquations
-- Description : Elaboration of VHDL-AMS branch equations (KVL, KCL, contributions)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
-- Stability   : experimental
--
-- This module lowers VHDL-AMS electrical branches, nature terminals, and
-- across/through quantities into discrete differential-algebraic equations (DAEs).
-- It synthesizes:
--
--   1. KVL compatibility equations (\(v_{across} - (u_p - u_m) = 0\)).
--   2. KCL continuity equations (\(\sum i_{in} - \sum i_{out} = 0\)).
--   3. Terminal contribution equations (\(i_{contrib} = \sum i_{through}\)).
--   4. Canonical derivative register allocation and chained-dot resolution.
--
module Zeno.Elaboration.AMS.BranchEquations
    ( ResolvedBranch (..)
    , synthesizeBranchEquations
    )
where

import Control.Monad (foldM, unless, when, (>=>))
import Control.Monad.State.Strict (get, gets, modify')
import Data.Foldable (forM_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable (forM)

import qualified Zeno.Elaboration.Decl as Decl
import Zeno.Elaboration.IR
    ( BinOpKind (..)
    , HierarchicalName
    , Instr (..)
    , MemIndex
    , UnOpKind (..)
    , Value (..)
    )
import Zeno.Elaboration.Types
    ( BranchInfo (..)
    , ElabM
    , ElabState (..)
    , RampDesc (..)
    , SlewDesc (..)
    , ZtfDescriptor (..)
    , allocMem
    , emit
    , emitConst
    , esBranchDAEs
    , esBranches
    , esDAEs
    , esGlobalEnv
    , esNodeContribs
    , esNodePotentials
    , esQuantities
    , esRampDescs
    , esRefTerminals
    , esSlewDescs
    , esZtfDescs
    , gatherInstrs
    , insertGlobalObj
    , irBranchDAEs
    , irDAEs
    , irInitialValues
    , irNodePotentials
    , irQuantities
    , neGlobalEnv
    , overIrState
    , overNameEnv
    , setEsBranchDAEs
    , setEsDotCanonical
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.Types as ST

-- | Resolved branch with canonical terminal paths and resolved across/through registers.
data ResolvedBranch = ResolvedBranch
    { rbPlus :: !HierarchicalName
    , rbMinus :: !HierarchicalName
    , rbAcrossRegs :: ![MemIndex]
    , rbThroughRegs :: ![MemIndex]
    }
    deriving (Eq, Show)

-- | Check whether the elaborated design contains any VHDL-AMS constructs.
hasAMS :: ElabState -> Bool
hasAMS s =
    not (null (esBranches s))
        || not (Map.null (esNodePotentials s))
        || not (Map.null (esNodeContribs s))
        || not (null (esDAEs s))
        || not (null (esBranchDAEs s))
        || not (null (esSlewDescs s))
        || not (null (esRampDescs s))
        || not (null (esZtfDescs s))

-- | Standard semantic type for real-valued quantities and node potentials.
realVT :: ST.VType
realVT = ST.VReal Nothing (Just "real")

-- | Canonicalize a terminal path, mapping reference terminals to @[\"ground\"]@.
canonTerm :: HierarchicalName -> ElabM HierarchicalName
canonTerm path = canonicalizeRef <$> Decl.findTerminal path <*> gets esRefTerminals
    where
        canonicalizeRef root refs
            | (lastSeg : _) <- reverse root
            , T.toLower lastSeg `elem` map T.toLower refs =
                ["ground"]
            | otherwise =
                root

-- | Ensure a node has an allocated potential register (\(u_p\)) and is registered
-- as a quantity with initial value 0.0.
ensureNodePotential :: HierarchicalName -> ElabM MemIndex
ensureNodePotential ["ground"] = emitConst (VReal 0.0)
ensureNodePotential nodePath = do
    sCurr <- get
    case Map.lookup nodePath (esNodePotentials sCurr) of
        Just uIdx -> do
            let qPath = nodePath ++ ["_u"]
            unless (qPath `elem` esQuantities sCurr) $
                registerQuantity qPath uIdx
            pure uIdx
        Nothing -> do
            uIdx <- allocMem
            let qPath = nodePath ++ ["_u"]
            registerNodePotential nodePath qPath uIdx
            pure uIdx
    where
        registerQuantity :: HierarchicalName -> MemIndex -> ElabM ()
        registerQuantity qPath uIdx =
            modify' $
                overNameEnv (insertGlobalObj qPath (uIdx, realVT, AST.ObjQuantity))
                    . overIrState
                        ( \ir ->
                            ir
                                { irQuantities = qPath : irQuantities ir
                                , irInitialValues = Map.insert uIdx (VReal 0.0) (irInitialValues ir)
                                }
                        )

        registerNodePotential :: HierarchicalName -> HierarchicalName -> MemIndex -> ElabM ()
        registerNodePotential nodePath qPath uIdx =
            modify' $
                overNameEnv (insertGlobalObj qPath (uIdx, realVT, AST.ObjQuantity))
                    . overIrState
                        ( \ir ->
                            ir
                                { irQuantities = qPath : irQuantities ir
                                , irNodePotentials = Map.insert nodePath uIdx (irNodePotentials ir)
                                , irInitialValues = Map.insert uIdx (VReal 0.0) (irInitialValues ir)
                                }
                        )

-- | Resolve canonical terminals and across/through register indices for a branch.
resolveBranch :: BranchInfo -> ElabM ResolvedBranch
resolveBranch b =
    mkBranch
        <$> canonTerm (brPlus b)
        <*> maybe (pure ["ground"]) canonTerm (brMinus b)
        <*> gets esGlobalEnv
    where
        mkBranch pCanon mCanon env =
            ResolvedBranch
                { rbPlus = pCanon
                , rbMinus = mCanon
                , rbAcrossRegs = lookupRegs (brAcross b) env
                , rbThroughRegs = lookupRegs (brThrough b) env
                }
        lookupRegs names env =
            [idx | p <- names, Just (idx, _, _) <- [Map.lookup p env]]

-- | Construct the difference between two node potentials: \(u_p - u_m\).
buildPotentialDifference :: HierarchicalName -> HierarchicalName -> ElabM MemIndex
buildPotentialDifference ["ground"] ["ground"] = emitConst (VReal 0.0)
buildPotentialDifference pn ["ground"] = ensureNodePotential pn
buildPotentialDifference ["ground"] mn = do
    umIdx <- ensureNodePotential mn
    negIdx <- allocMem
    emit (UnOp OpNegReal umIdx negIdx)
    pure negIdx
buildPotentialDifference pn mn = do
    upIdx <- ensureNodePotential pn
    umIdx <- ensureNodePotential mn
    dIdx <- allocMem
    emit (BinOp OpSubReal upIdx umIdx dIdx)
    pure dIdx

-- | Emit KVL compatibility equations: \(v_a - (u_p - u_m) = 0\).
emitKVLEquations :: [ResolvedBranch] -> ElabM ()
emitKVLEquations branches =
    forM_ branches $ \rb ->
        forM_ (rbAcrossRegs rb) $ \vaIdx -> do
            ((), kvlInsts) <- gatherInstrs $ do
                diffIdx <- buildPotentialDifference (rbPlus rb) (rbMinus rb)
                resIdx <- allocMem
                emit (Equ vaIdx diffIdx resIdx)
            modify' $ \s -> setEsBranchDAEs (kvlInsts : esBranchDAEs s) s

-- | Accumulate a list of through quantities with addition.
sumRegisters :: [MemIndex] -> ElabM (Maybe MemIndex)
sumRegisters [] = pure Nothing
sumRegisters (i0 : rest) = Just <$> foldM addReg i0 rest
    where
        addReg :: MemIndex -> MemIndex -> ElabM MemIndex
        addReg acc i = do
            tmp <- allocMem
            emit (BinOp OpAddReal acc i tmp)
            pure tmp

-- | Construct the signed sum: \(\sum plus - \sum minus\).
buildThroughSum :: [MemIndex] -> [MemIndex] -> ElabM MemIndex
buildThroughSum plusIdxs minusIdxs = do
    mPlusSum <- sumRegisters plusIdxs
    mMinusSum <- sumRegisters minusIdxs
    combineSums mPlusSum mMinusSum
    where
        combineSums :: Maybe MemIndex -> Maybe MemIndex -> ElabM MemIndex
        combineSums Nothing Nothing = emitConst (VReal 0.0)
        combineSums (Just p) Nothing = pure p
        combineSums Nothing (Just m) = do
            negIdx <- allocMem
            emit (UnOp OpNegReal m negIdx)
            pure negIdx
        combineSums (Just p) (Just m) = do
            diffIdx <- allocMem
            emit (BinOp OpSubReal p m diffIdx)
            pure diffIdx

-- | Emit KCL continuity equations at non-reference nodes with >= 2 through quantities:
-- \(\sum i_{in} - \sum i_{out} = 0\).
emitKCLEquations :: [ResolvedBranch] -> ElabM ()
emitKCLEquations branches =
    forM_ allBranchNodes $ \node -> do
        let plusIdxs = [idx | b <- branches, rbPlus b == node, idx <- rbThroughRegs b]
            minusIdxs = [idx | b <- branches, rbMinus b == node, idx <- rbThroughRegs b]
        when (length plusIdxs + length minusIdxs >= 2) $ do
            ((), kclInsts) <- gatherInstrs $ do
                sumIdx <- buildThroughSum plusIdxs minusIdxs
                zeroIdx <- emitConst (VReal 0.0)
                resIdx <- allocMem
                emit (Equ sumIdx zeroIdx resIdx)
            modify' $ \s -> setEsBranchDAEs (kclInsts : esBranchDAEs s) s
    where
        allBranchNodes =
            Set.toList . Set.fromList $
                [ node
                | b <- branches
                , not (null (rbThroughRegs b))
                , node <- [rbPlus b, rbMinus b]
                , node /= ["ground"]
                ]

-- | Emit terminal contribution equations: \(i_{contrib} == \sum i_{plus} - \sum i_{minus}\).
emitContributionEquations :: [ResolvedBranch] -> ElabM ()
emitContributionEquations branches = do
    contribs <- gets esNodeContribs
    forM_ (Map.toList contribs) $ \(rawPath, cIdx) -> do
        node <- canonTerm rawPath
        let qPath = node ++ ["_contrib"]
        emit (LoadConst (VReal 0.0) cIdx)
        modify' $
            overNameEnv (insertGlobalObj qPath (cIdx, realVT, AST.ObjQuantity))
                . overIrState
                    ( \ir ->
                        ir
                            { irQuantities = qPath : irQuantities ir
                            , irInitialValues = Map.insert cIdx (VReal 0.0) (irInitialValues ir)
                            }
                    )
        let plusIdxs = [idx | b <- branches, rbPlus b == node, idx <- rbThroughRegs b]
            minusIdxs = [idx | b <- branches, rbMinus b == node, idx <- rbThroughRegs b]
        ((), contribInsts) <- gatherInstrs $ do
            sumIdx <- buildThroughSum plusIdxs minusIdxs
            resIdx <- allocMem
            emit (Equ cIdx sumIdx resIdx)
        modify' $ \s -> setEsBranchDAEs (contribInsts : esBranchDAEs s) s

-- | Canonicalize chained derivatives (@q'dot'dot@) and allocate canonical derivative registers.
canonicalizeDerivatives :: ElabM ()
canonicalizeDerivatives = canonicalizeChainedDots >> allocateCanonicalDots

-- | Canonicalize chained @Dot@ instructions into separate intermediate state quantities.
canonicalizeChainedDots :: ElabM ()
canonicalizeChainedDots = do
    sBeforeDot <- get
    let allDAEs0 = concat (esDAEs sBeforeDot ++ esBranchDAEs sBeforeDot)
        dotDests = IS.fromList [d | Dot _ d <- allDAEs0]
        dotSrcs = IS.fromList [src | Dot src _ <- allDAEs0]
        chainedRegs = IS.toList (IS.intersection dotDests dotSrcs)
    chainedMap <- IM.fromList <$> forM chainedRegs allocateStateDot
    unless (IM.null chainedMap) $
        modify' $
            overIrState $ \ir ->
                ir
                    { irDAEs = map (map (rewriteChainedDot chainedMap)) (irDAEs ir)
                    , irBranchDAEs = map (map (rewriteChainedDot chainedMap)) (irBranchDAEs ir)
                    }
    where
        allocateStateDot :: MemIndex -> ElabM (MemIndex, MemIndex)
        allocateStateDot innerDest = do
            vStateIdx <- allocMem
            resIdx <- allocMem
            let qPath = ["_dot_state_" <> T.pack (show vStateIdx)]
            emit (LoadConst (VReal 0.0) vStateIdx)
            emit (LoadConst (VReal 0.0) resIdx)
            modify' $
                overNameEnv (insertGlobalObj qPath (vStateIdx, realVT, AST.ObjQuantity))
                    . overIrState
                        ( \ir ->
                            ir
                                { irQuantities = qPath : irQuantities ir
                                , irBranchDAEs = [Equ vStateIdx innerDest resIdx] : irBranchDAEs ir
                                , irInitialValues =
                                    Map.insert vStateIdx (VReal 0.0) (irInitialValues ir)
                                }
                        )
            pure (innerDest, vStateIdx)

        rewriteChainedDot :: IM.IntMap MemIndex -> Instr -> Instr
        rewriteChainedDot chainedMap (Dot src dst)
            | Just vStateIdx <- IM.lookup src chainedMap = Dot vStateIdx dst
        rewriteChainedDot _ inst = inst

-- | Allocate canonical derivative registers for all unique derivative sources.
allocateCanonicalDots :: ElabM ()
allocateCanonicalDots = do
    sMidDot <- get
    let allDAEs1 = concat (esDAEs sMidDot ++ esBranchDAEs sMidDot)
        uniqueDotSrcs = IS.toList (IS.fromList [src | Dot src _ <- allDAEs1])
    dotCanonPairs <- forM uniqueDotSrcs $ \srcIdx -> do
        dotReg <- allocMem
        emit (LoadConst (VReal 0.0) dotReg)
        modify' $
            overIrState
                (\ir -> ir{irInitialValues = Map.insert dotReg (VReal 0.0) (irInitialValues ir)})
        pure (srcIdx, dotReg)
    modify' $ \s -> setEsDotCanonical (IM.fromList dotCanonPairs) s

-- | Initialize all DAE real-valued destination registers with 0.0
-- so memory pool tags are initialized to @TagReal@.
initializeRealDestinationRegisters :: ElabM ()
initializeRealDestinationRegisters = do
    sEndAMS <- get
    let allDAEs2 = concat (esDAEs sEndAMS ++ esBranchDAEs sEndAMS)
        daeDests = [dst | inst <- allDAEs2, dst <- extractDAEDest inst]
        descDests =
            map slewDest (esSlewDescs sEndAMS)
                ++ map rampDest (esRampDescs sEndAMS)
                ++ map ztfDestReg (esZtfDescs sEndAMS)
        realDestRegs = IS.toList (IS.fromList (daeDests ++ descDests))
    forM_ realDestRegs $ \dReg ->
        when (dReg >= 0) $
            emit (LoadConst (VReal 0.0) dReg)
    where
        extractDAEDest = \case
            Equ _ _ d -> [d]
            Dot _ d -> [d]
            Integ _ d -> [d]
            Delayed _ _ d -> [d]
            Slew _ _ d -> [d]
            Laplace _ _ d -> [d]
            ZTransform _ _ d -> [d]
            _ -> []

-- | Synthesize KVL, KCL, terminal contribution, and derivative canonicalization equations
-- for all VHDL-AMS constructs in the elaborated design.
synthesizeBranchEquations :: ElabM ()
synthesizeBranchEquations = do
    s0 <- get
    when (hasAMS s0) $ do
        forM_ (Map.keys (esNodePotentials s0)) (canonTerm >=> ensureNodePotential)
        resolvedBranches <- traverse resolveBranch (reverse (esBranches s0))
        emitKVLEquations resolvedBranches
        emitKCLEquations resolvedBranches
        emitContributionEquations resolvedBranches
        canonicalizeDerivatives
        initializeRealDestinationRegisters
