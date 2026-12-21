{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Elaboration.IR.FSMLowering
-- Description : Finite State Machine Lowering & Basic Block Segmentation pass
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module partitions process instruction sequences into basic blocks
-- demarcated by 'Wait', 'Jump', and 'JumpIf'/'JumpIfNot' instructions, and
-- lowers subprograms containing 'Wait' by inlining them into calling processes.
-- This ensures that only top-level processes contain suspension points,
-- directly mapping to a switch-based PC state machine for C and WebAssembly.
module Zeno.Elaboration.IR.FSMLowering
    ( -- * Basic Block & CFG Construction
      lowerProcessBlocks
    , lowerSubprogramBlocks
    , lowerProcessBlockStarts
    , lowerProcessInstToBlock
    , lowerProcessToFSM
    , lowerSubprogramToFSM

      -- * Wait Subprogram Inlining
    , findWaitSubprogs
    , inlineWaitProcedures
    , inlineWaitProceduresAll
    )
where

-- Standard Libraries
import Data.Array (Array, bounds, elems, listArray, (!))
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
-- External Libraries
import Data.Text (Text)
import qualified Data.Text as T

-- Zeno Modules
import Zeno.Elaboration.IR.Core
    ( BBTerminator (..)
    , BasicBlock (..)
    , CallTarget (..)
    , Instr (..)
    , MemIndex
    , ProcessG (..)
    , ProcessID
    , SubprogramG (..)
    , renameInstr
    )

-- ============================================================================
-- Wait Subprogram Inlining
-- ============================================================================

-- | Identify all subprograms that contain 'Wait' instructions either directly
-- or transitively via procedure calls.
findWaitSubprogs :: Map.Map Text (SubprogramG step) -> Set.Set Text
findWaitSubprogs subprogMap = fixpoint directWaits
    where
        directWaits = Map.keysSet (Map.filter hasDirectWait subprogMap)

        hasDirectWait sub = any isWait (elems (subInsts sub))

        isWait Wait{} = True
        isWait _ = False

        subCalls = Map.map extractUserCalls subprogMap

        extractUserCalls sub =
            [ callee
            | Call (UserSubprog _ callee) _ _ <- elems (subInsts sub)
            ]

        fixpoint currSet =
            let nextSet = Map.foldlWithKey' checkCalls currSet subCalls
                checkCalls acc name callees
                    | any (`Set.member` acc) callees = Set.insert name acc
                    | otherwise = acc
             in if Set.size nextSet == Set.size currSet
                    then currSet
                    else fixpoint nextSet

-- | Instruction tag for tracking origins during inlining.
data InstTag = OriginalTag !Int | InlinedTag !Int !Int
    deriving (Show, Eq, Ord)

-- | Total lookup helper.
lookupAt :: Int -> [a] -> Maybe a
lookupAt n xs
    | n < 0 = Nothing
    | otherwise = listToMaybe (drop n xs)

-- | Inline all procedures containing 'Wait' statements into an instruction stream.
inlineWaitProcedures
    :: Int
    -> Map.Map Text (SubprogramG step)
    -> [Instr]
    -> (Int, [Instr])
inlineWaitProcedures nextMem subprogMap =
    inlineWaitProceduresWith (findWaitSubprogs subprogMap) nextMem subprogMap

-- | Inline wait-containing procedures using a precomputed set of wait subprograms.
inlineWaitProceduresWith
    :: Set.Set Text
    -> Int
    -> Map.Map Text (SubprogramG step)
    -> [Instr]
    -> (Int, [Instr])
inlineWaitProceduresWith waitSubs nextMem subprogMap insts
    | Set.null waitSubs = (nextMem, insts)
    | otherwise = (finalMem, zipWith resolveJumps [0 ..] finalTagged)
    where
        initialTagged = zipWith (\idx inst -> (OriginalTag idx, inst)) [0 ..] insts

        (finalMem, _, redirects, finalTagged) =
            inlineWaitHelper waitSubs nextMem 0 subprogMap initialTagged

        finalIdxMap =
            Map.fromList [(tag, idx) | (idx, (tag, _)) <- zip [0 ..] finalTagged]

        resolveTag t = maybe t resolveTag (Map.lookup t redirects)

        resolveJumps idx (tag, inst) = case inst of
            Jump offset -> Jump (relOffset offset)
            JumpIf c offset -> JumpIf c (relOffset offset)
            JumpIfNot c offset -> JumpIfNot c (relOffset offset)
            _ -> inst
            where
                relOffset offset =
                    Map.findWithDefault
                        (idx + offset)
                        (resolveTag (getTargetTag tag offset))
                        finalIdxMap
                        - idx

        getTargetTag (OriginalTag idx) offset = OriginalTag (idx + offset)
        getTargetTag (InlinedTag cid origPC) offset = InlinedTag cid (origPC + offset)

-- | Recursive helper to inline wait procedures.
inlineWaitHelper
    :: Set.Set Text
    -> Int
    -> Int
    -> Map.Map Text (SubprogramG step)
    -> [(InstTag, Instr)]
    -> (Int, Int, Map.Map InstTag InstTag, [(InstTag, Instr)])
inlineWaitHelper waitSubs initMem initCid subprogMap tagsAndInsts =
    (finalMem, finalCid, redirects, reverse resAcc)
    where
        (finalMem, finalCid, redirects, resAcc) =
            go initMem initCid Map.empty [] tagsAndInsts

        go mem cid redAcc acc [] = (mem, cid, redAcc, acc)
        go mem cid redAcc acc ((tag, Call target actuals retDest) : rest)
            | UserSubprog _ name <- target
            , Set.member name waitSubs
            , Just sub <- Map.lookup name subprogMap =
                let numLocals = subLocalCount sub
                    newLocalsStart = mem
                    newNextMem = mem + numLocals

                    remap idx
                        | idx >= 0 = idx
                        | abs idx <= subParamCount sub =
                            fromMaybe idx (lookupAt (abs idx - 1) actuals)
                        | abs idx <= numLocals = newLocalsStart + (abs idx - 1)
                        | otherwise = idx

                    retCount = subReturnCount sub
                    retBase = subReturnIdx sub

                    finalRemap idx
                        | retCount > 0 && idx <= retBase && idx > retBase - retCount && idx < 0 =
                            retDest + (retBase - idx)
                        | otherwise = remap idx

                    remapMap =
                        Map.fromList [(i, finalRemap i) | i <- [-numLocals .. -1]]
                    subBody = elems (subInsts sub)
                    subLen = length subBody

                    replaceReturn idx Return = Jump (subLen - idx)
                    replaceReturn _ inst = inst

                    bodyWithJumps = zipWith replaceReturn [0 ..] subBody
                    bodyTagged =
                        zipWith
                            (\idx inst -> (InlinedTag cid idx, renameInstr inst remapMap))
                            [0 ..]
                            bodyWithJumps

                    (mem', cid', bodyRedirs, inlinedBody) =
                        inlineWaitHelper waitSubs newNextMem (cid + 1) subprogMap bodyTagged

                    newRedirects = case inlinedBody of
                        (firstBodyTag, _) : _ ->
                            Map.union bodyRedirs (Map.insert tag firstBodyTag redAcc)
                        [] -> redAcc
                 in go mem' cid' newRedirects (reverse inlinedBody ++ acc) rest
            | otherwise = go mem cid redAcc ((tag, Call target actuals retDest) : acc) rest
        go mem cid redAcc acc (x : rest) = go mem cid redAcc (x : acc) rest

-- | Batch helper to inline wait procedures across all process instruction streams.
inlineWaitProceduresAll
    :: Int
    -> Map.Map Text (SubprogramG step)
    -> [([Instr], ProcessID)]
    -> (Int, [([Instr], ProcessID)])
inlineWaitProceduresAll initMem subprogMap procs
    | Set.null waitSubs = (initMem, procs)
    | otherwise = (finalMem, reverse revProcs)
    where
        !waitSubs = findWaitSubprogs subprogMap
        (finalMem, revProcs) = foldl' inlineProc (initMem, []) procs
        inlineProc (!currMem, acc) (insts, pid) =
            let (newMem, inlinedInsts) = inlineWaitProceduresWith waitSubs currMem subprogMap insts
             in (newMem, (inlinedInsts, pid) : acc)

-- ============================================================================
-- Basic Block & FSM Lowering
-- ============================================================================

-- | Partition a linear process instruction stream into basic blocks demarcated
-- | Decompose an instruction stream into raw indexed blocks demarcated by leaders.
decomposeRawBlocks :: [Instr] -> [[(Int, Instr)]]
decomposeRawBlocks [] = []
decomposeRawBlocks insts = buildRawBlocks indexed leaders
    where
        n = length insts
        indexed = zip [0 ..] insts

        leaders = foldl' addLeader (Set.singleton 0) indexed
            where
                addLeader s (idx, inst) = case inst of
                    Jump offset -> insertValid (idx + offset) (insertValid (idx + 1) s)
                    JumpIf _ offset -> insertValid (idx + offset) (insertValid (idx + 1) s)
                    JumpIfNot _ offset -> insertValid (idx + offset) (insertValid (idx + 1) s)
                    Wait _ _ -> insertValid (idx + 1) s
                    Halt -> insertValid (idx + 1) s
                    Stop -> insertValid (idx + 1) s
                    Return -> insertValid (idx + 1) s
                    _ -> s

                insertValid k s
                    | k >= 0 && k < n = Set.insert k s
                    | otherwise = s

        buildRawBlocks [] _ = []
        buildRawBlocks ((i, inst) : rest) ldrs =
            let (blkRest, others) = break (\(k, _) -> Set.member k ldrs) rest
             in ((i, inst) : blkRest) : buildRawBlocks others ldrs

-- | Extract the starting instruction indices for all basic blocks.
lowerProcessBlockStarts :: [Instr] -> [Int]
lowerProcessBlockStarts [] = [0]
lowerProcessBlockStarts insts =
    case decomposeRawBlocks insts of
        [] -> [0]
        raw -> [maybe 0 fst (listToMaybe blk) | blk <- raw]

-- | Build a lookup function mapping instruction index to its basic block ID.
lowerProcessInstToBlock :: [Instr] -> (Int -> Int)
lowerProcessInstToBlock [] = const 0
lowerProcessInstToBlock insts =
    let raw = zip [0 ..] (decomposeRawBlocks insts)
        numBlocks = length raw
        instMap = Map.fromList [(idx, bId) | (bId, blk) <- raw, (idx, _) <- blk]
     in \k -> Map.findWithDefault numBlocks k instMap

-- | Partition a linear process instruction stream into basic blocks demarcated
-- by 'Wait', 'Jump', 'JumpIf', 'JumpIfNot', 'Halt', and 'Stop' instructions.
lowerProcessBlocks :: [Instr] -> [BasicBlock]
lowerProcessBlocks = lowerBlocksWithDefault TermHalt

-- | Partition a linear subprogram instruction stream into basic blocks.
lowerSubprogramBlocks :: [Instr] -> [BasicBlock]
lowerSubprogramBlocks = lowerBlocksWithDefault TermReturn

-- | Shared CFG segmentation over an instruction stream using a default exit terminator.
lowerBlocksWithDefault :: BBTerminator -> [Instr] -> [BasicBlock]
lowerBlocksWithDefault defaultTerm [] = [BasicBlock 0 [] defaultTerm]
lowerBlocksWithDefault defaultTerm insts =
    let n = length insts
        rawGrouped = decomposeRawBlocks insts
        rawBlocks = zip [0 ..] rawGrouped
        numBlocks = length rawBlocks

        -- Map instruction indices to basic block IDs.
        instToBlock =
            Map.fromList [(idx, bId) | (bId, blk) <- rawBlocks, (idx, _) <- blk]

        toBlockId k = Map.findWithDefault numBlocks k instToBlock

        splitInitLast [] = ([], (0, Halt))
        splitInitLast [x] = ([], x)
        splitInitLast (x : xs) =
            let (hs, l) = splitInitLast xs
             in (x : hs, l)

        -- Convert each raw block to an explicit BasicBlock.
        convertRawBlock (bId, blk) =
            let (initPairs, (lastIdx, lastInst)) = splitInitLast blk
                bodyInsts = map snd initPairs
             in case lastInst of
                    Wait sigs timeout ->
                        let nextIdx = lastIdx + 1
                            resumeBB
                                | nextIdx < n =
                                    case lookupAt nextIdx insts of
                                        Just (Jump off) ->
                                            let tgt = nextIdx + off
                                             in if tgt >= 0 && tgt < n
                                                    then toBlockId tgt
                                                    else toBlockId nextIdx
                                        _ -> toBlockId nextIdx
                                | otherwise = numBlocks
                         in BasicBlock bId bodyInsts (TermWait sigs timeout resumeBB)
                    Jump offset ->
                        let tgt = lastIdx + offset
                            targetBB = if tgt >= 0 && tgt < n then toBlockId tgt else numBlocks
                         in BasicBlock bId bodyInsts (TermJump targetBB)
                    JumpIf cond offset ->
                        let tgt = lastIdx + offset
                            trueBB = if tgt >= 0 && tgt < n then toBlockId tgt else numBlocks
                            falseBB = toBlockId (lastIdx + 1)
                         in BasicBlock bId bodyInsts (TermBranch cond trueBB falseBB)
                    JumpIfNot cond offset ->
                        let tgt = lastIdx + offset
                            falseBB = if tgt >= 0 && tgt < n then toBlockId tgt else numBlocks
                            trueBB = toBlockId (lastIdx + 1)
                         in BasicBlock bId bodyInsts (TermBranch cond trueBB falseBB)
                    Halt -> BasicBlock bId bodyInsts TermHalt
                    Stop -> BasicBlock bId bodyInsts TermStop
                    Return -> BasicBlock bId bodyInsts TermReturn
                    _ ->
                        let nextBB = toBlockId (lastIdx + 1)
                            term = if lastIdx + 1 >= n then defaultTerm else TermJump nextBB
                         in BasicBlock bId (map snd blk) term

        blocks = map convertRawBlock rawBlocks

        -- If any block targets the past-end index 'numBlocks', append a default terminal block.
        hasEndTarget = any (targetsEnd numBlocks . bbTerm) blocks
        targetsEnd endId = \case
            TermWait _ _ r -> r == endId
            TermJump t -> t == endId
            TermBranch _ t f -> t == endId || f == endId
            TermHalt -> False
            TermStop -> False
            TermReturn -> False

        finalBlocks
            | hasEndTarget = blocks ++ [BasicBlock numBlocks [] defaultTerm]
            | otherwise = blocks
     in finalBlocks

-- | Lower a Process by partitioning its instruction array into basic blocks.
lowerProcessToFSM :: ProcessG step frame -> ProcessG step frame
lowerProcessToFSM p =
    p{procBlocks = listArray (0, length blocks - 1) blocks}
    where
        blocks = lowerProcessBlocks (elems (procInsts p))

-- | Lower a Subprogram by partitioning its instruction array into basic blocks.
lowerSubprogramToFSM :: SubprogramG step -> SubprogramG step
lowerSubprogramToFSM s =
    s{subBlocks = listArray (0, length blocks - 1) blocks}
    where
        blocks = lowerSubprogramBlocks (elems (subInsts s))
