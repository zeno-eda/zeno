{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module      : Zeno.Execution.AMS
-- Description : Native unboxed DAE solver and mixed-signal kernel for VHDL-AMS
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements the IEEE 1076.1-2017 analog and mixed-signal (AMS)
-- simulation kernel, operating directly on unboxed 'MemoryPool' registers and
-- pre-compiled 'CombStep' continuations.
module Zeno.Execution.AMS
    ( initAMSState
    , initAMSStateFromLowered
    , solveAMSOperatingPoint
    , stepAMSTransient
    , solveNewtonSystem
    , solveLinearSystem
    )
where

import Control.Monad (foldM, unless, when)
import Data.Array (bounds, elems, listArray, (!))
import Data.Array.IO (IOUArray, newArray, newListArray)
import Data.Foldable (forM_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
-- External Libraries
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Traversable (forM, mapM)
import Data.Word (Word8)
-- Standard Libraries
import Prelude hiding (mapM, mapM_)

import Zeno.Compat.IO (unsafeReadArray, unsafeWriteArray)
import Zeno.Elaboration.IR
    ( ElaboratedDesign (..)
    , Instr (..)
    , MemIndex
    , RampDesc (..)
    , SignalDriverMap
    , SlewDesc (..)
    , StepLimitDesc (..)
    , Time
    , Value (..)
    )
-- Zeno Modules
import Zeno.Execution.FST (dumpFST)
import Zeno.Execution.LoweredDesign
    ( LoweredAMS (..)
    , LoweredDesign (..)
    , LoweredZtf (..)
    , buildLoweredAMS
    )
import Zeno.Execution.Sparse (solveSparseSystem)
import Zeno.Execution.StepCompiler
    ( CompiledSubprogs
    , TypeTag (..)
    , compileCombStepsWithCS
    , compileSubprograms
    , compileSubprogramsFromAnalysisWithVecs
    )
import Zeno.Execution.Types
    ( AMSAttributes (..)
    , AMSState (..)
    , AMSUnknowns (..)
    , AMSWorkBuffers (..)
    , AMSZtfRuntime (..)
    , CombStep (..)
    , MemoryPool (..)
    , Process
    , ProcessG (..)
    , SimState (..)
    , Subprogram
    , SubprogramG (..)
    , TrajectoryMap (..)
    , TrajectoryRef (..)
    , amsAbovePrev
    , amsAboveRegs
    , amsAlgRegs
    , amsCommittedDot
    , amsCommittedQ
    , amsDelayMeta
    , amsDelayRegs
    , amsDelayTimes
    , amsDelayVals
    , amsDiffDotRegs
    , amsDiffQuantRegs
    , amsIntegDestRegs
    , amsIntegSrcRegs
    , amsIntegState
    , amsLimitRegs
    , amsNumAboves
    , amsNumAlg
    , amsNumDelays
    , amsNumDiff
    , amsNumIntegs
    , amsNumLimits
    , amsNumRamps
    , amsNumSlews
    , amsPrevDot
    , amsPrevQ
    , amsRampRegs
    , amsRampState
    , amsSlewRegs
    , amsSlewState
    , amsStageDot
    , amsStageQ
    , amsWorkActive
    , amsWorkDx
    , amsWorkF
    , amsWorkFPert
    , amsWorkJac
    , amsWorkSysA
    , amsWorkSysB
    , amsWorkX
    , amsZtfs
    , dummyCombStep
    , pattern TagBool
    , pattern TagEnum
    , pattern TagInt
    , pattern TagReal
    , pattern TagTime
    )

-- | Ring buffer capacity per 'delayed attribute instance.
delayBufCap :: Int
delayBufCap = 4096

-- | Register indices for a 'slew attribute instance.
data SlewRegisters = SlewRegisters
    { srSrc :: !MemIndex
    , srRise :: !MemIndex
    , srFall :: !MemIndex
    , srDest :: !MemIndex
    }

-- | Register indices for a 'ramp attribute instance.
data RampRegisters = RampRegisters
    { rrSig :: !MemIndex
    , rrTr :: !MemIndex
    , rrTf :: !MemIndex
    , rrDest :: !MemIndex
    }

-- | Dynamic state values for a 'ramp attribute instance.
data RampState = RampState
    { rsYCurr :: !Double
    , rsLastTarget :: !Double
    , rsOldSlope :: !Double
    }

-- | Read all 4 register indices for slew instance @k@.
readSlewRegisters :: AMSState -> Int -> IO SlewRegisters
readSlewRegisters ams !k = do
    let !base = 4 * k
        regs = amsSlewRegs ams
    SlewRegisters
        <$> unsafeReadArray regs base
        <*> unsafeReadArray regs (base + 1)
        <*> unsafeReadArray regs (base + 2)
        <*> unsafeReadArray regs (base + 3)
{-# INLINE readSlewRegisters #-}

-- | Read destination register index for slew instance @k@.
readSlewDestRegister :: AMSState -> Int -> IO MemIndex
readSlewDestRegister ams !k = unsafeReadArray (amsSlewRegs ams) (4 * k + 3)
{-# INLINE readSlewDestRegister #-}

-- | Read all 4 register indices for ramp instance @k@.
readRampRegisters :: AMSState -> Int -> IO RampRegisters
readRampRegisters ams !k = do
    let !base = 4 * k
        regs = amsRampRegs ams
    RampRegisters
        <$> unsafeReadArray regs base
        <*> unsafeReadArray regs (base + 1)
        <*> unsafeReadArray regs (base + 2)
        <*> unsafeReadArray regs (base + 3)
{-# INLINE readRampRegisters #-}

-- | Read destination register index for ramp instance @k@.
readRampDestRegister :: AMSState -> Int -> IO MemIndex
readRampDestRegister ams !k = unsafeReadArray (amsRampRegs ams) (4 * k + 3)
{-# INLINE readRampDestRegister #-}

-- | Read the 3-entry dynamic state for ramp instance @k@.
readRampState :: AMSState -> Int -> IO RampState
readRampState ams !k = do
    let !base = 3 * k
        st = amsRampState ams
    RampState
        <$> unsafeReadArray st base
        <*> unsafeReadArray st (base + 1)
        <*> unsafeReadArray st (base + 2)
{-# INLINE readRampState #-}

-- | Write the 3-entry dynamic state for ramp instance @k@.
writeRampState :: AMSState -> Int -> RampState -> IO ()
writeRampState ams !k (RampState y target slope) = do
    let !base = 3 * k
        st = amsRampState ams
    unsafeWriteArray st base y
    unsafeWriteArray st (base + 1) target
    unsafeWriteArray st (base + 2) slope
{-# INLINE writeRampState #-}

-- | Step slew rate outputs for step size @stepH@.
stepSlewOutputs :: MemoryPool -> AMSState -> Double -> IO ()
stepSlewOutputs mem ams !stepH =
    forM_ [0 .. amsNumSlews ams - 1] $ \k -> do
        SlewRegisters srcReg riseReg fallReg dstReg <- readSlewRegisters ams k
        srcVal <- unsafeReadArray (mpReals mem) srcReg
        riseRate <- unsafeReadArray (mpReals mem) riseReg
        fallRate <- unsafeReadArray (mpReals mem) fallReg
        prevSlew <- unsafeReadArray (amsSlewState ams) k
        let !effFall = if fallRate > 0.0 then negate fallRate else fallRate
            !dv = srcVal - prevSlew
            !clampedDv = max (effFall * stepH) (min (riseRate * stepH) dv)
        unsafeWriteArray (mpReals mem) dstReg (prevSlew + clampedDv)

-- | Commit converged slew outputs into dynamic state.
commitSlewOutputs :: MemoryPool -> AMSState -> IO ()
commitSlewOutputs mem ams =
    forM_ [0 .. amsNumSlews ams - 1] $ \k -> do
        dstReg <- readSlewDestRegister ams k
        sv <- unsafeReadArray (mpReals mem) dstReg
        unsafeWriteArray (amsSlewState ams) k sv

-- | Initialize the 'AMSState' of a 'SimState' from the elaborated 'ElaboratedDesign'.
initAMSState :: MemoryPool -> ElaboratedDesign -> SimState -> IO SimState
initAMSState mem ed simState =
    initAMSStateWithDescriptors
        mem
        compiledCS
        (buildLoweredAMS (edAMS ed) (edGlobalSyms ed) [])
        IM.empty
        simState
    where
        (_, compiledCS) = compileSubprograms (simNextDynMem simState) (edSubprograms ed)

-- | Initialize the 'AMSState' of a 'SimState' from a 'LoweredDesign'.
initAMSStateFromLowered :: MemoryPool -> LoweredDesign -> SimState -> IO SimState
initAMSStateFromLowered mem lowered simState
    | not (lamsActive (ldAMS lowered)) = return simState
    | otherwise =
        initAMSStateWithDescriptors mem compiledCS (ldAMS lowered) (ldDrivers lowered) simState
    where
        compiledCS =
            compileSubprogramsFromAnalysisWithVecs (ldVecLayout lowered) (ldPureSubprograms lowered)

initAMSStateWithDescriptors
    :: MemoryPool
    -> CompiledSubprogs
    -> LoweredAMS
    -> SignalDriverMap
    -> SimState
    -> IO SimState
initAMSStateWithDescriptors mem compiledCS lams drivers simState
    | not (lamsActive lams) = return simState
    | otherwise = do
        let dotCanon = lamsDotCanon lams
            uniqueQuants = lamsUniqueQuants lams
            aboveTriples = lamsAboveTriples lams
            slewQuads = lamsSlewDescs lams
            rampQuads = lamsRampDescs lams
            ztfDescs = lamsZtfDescs lams
            domReg = lamsDomainReg lams
            fusedArr = lamsFusedInsts lams
            fusedLen = snd (bounds fusedArr) + 1

        forM_ (lamsStaticConsts lams) $ \(dst, val) -> case val of
            VReal d -> do
                unsafeWriteArray (mpTags mem) dst TagReal
                unsafeWriteArray (mpReals mem) dst d
            VInt n -> do
                unsafeWriteArray (mpTags mem) dst TagInt
                unsafeWriteArray (mpInts mem) dst n
            VTime t -> do
                unsafeWriteArray (mpTags mem) dst TagTime
                unsafeWriteArray (mpInts mem) dst t
            VBool b -> do
                unsafeWriteArray (mpTags mem) dst TagBool
                unsafeWriteArray (mpInts mem) dst (if b then 1 else 0)
            VEnum e -> do
                unsafeWriteArray (mpTags mem) dst TagEnum
                unsafeWriteArray (mpInts mem) dst e
            _ -> return ()

        forM_ uniqueQuants $ \qReg ->
            unsafeWriteArray (mpTags mem) qReg TagReal
        forM_ (IM.elems dotCanon) $ \dReg ->
            when (dReg >= 0) $
                unsafeWriteArray (mpTags mem) dReg TagReal

        when (domReg >= 0) $ do
            unsafeWriteArray (mpTags mem) domReg TagEnum
            unsafeWriteArray (mpInts mem) domReg 0

        let combSteps =
                compileCombStepsWithCS
                    compiledCS
                    drivers
                    (-1)
                    0
                    (lamsFusedRegTypes lams)
                    fusedArr
            evalStep =
                if fusedLen <= 0
                    then dummyCombStep
                    else combSteps ! 0

            diffPairs = lamsDiffPairs lams
            algList = lamsAlgRegs lams
            numAlg = length algList
            numDiff = length diffPairs
            (diffQList, diffDotList) = unzip diffPairs

            equResList = lamsEquResRegs lams
            numEqus = length equResList

            integPairs = lamsIntegPairs lams
            numIntegs = length integPairs
            (integSrcList, integDestList) = unzip integPairs

            delayTriples = lamsDelayTriples lams
            numDelays = length delayTriples
            delayFlat = concatMap (\(s, d, dst) -> [s, d, dst]) delayTriples

            numSlews = length slewQuads
            slewFlat =
                concatMap (\s -> [slewSrc s, slewRise s, slewFall s, slewDest s]) slewQuads

            numRamps = length rampQuads
            rampFlat =
                concatMap (\r -> [rampSig r, rampTr r, rampTf r, rampDest r]) rampQuads

            numAboves = length aboveTriples
            aboveFlat = concatMap (\(q, th, dst) -> [q, th, dst]) aboveTriples

            limitPairs = lamsLimitDescs lams
            numLimits = length limitPairs
            limitFlat = concatMap (\l -> [sldQuantity l, sldLimit l]) limitPairs

            maxUnk = max 1 (numAlg + numDiff)
            maxEq = max 1 numEqus

        algArr <- newListArray (0, numAlg - 1) algList
        diffQArr <- newListArray (0, numDiff - 1) diffQList
        diffDotArr <- newListArray (0, numDiff - 1) diffDotList
        commQArr <- newArray (0, numDiff - 1) 0.0
        commDotArr <- newArray (0, numDiff - 1) 0.0

        equResArr <- newListArray (0, numEqus - 1) equResList

        integSrcArr <- newListArray (0, numIntegs - 1) integSrcList
        integDestArr <- newListArray (0, numIntegs - 1) integDestList
        integStateArr <- newArray (0, numIntegs - 1) 0.0

        slewRegsArr <- newListArray (0, 4 * numSlews - 1) slewFlat
        slewStateArr <- newArray (0, numSlews - 1) 0.0

        rampRegsArr <- newListArray (0, 4 * numRamps - 1) rampFlat
        rampStateArr <- newArray (0, 3 * numRamps - 1) 0.0

        delayRegsArr <- newListArray (0, 3 * numDelays - 1) delayFlat
        delayMetaArr <- newArray (0, 2 * numDelays - 1) 0
        delayTimesArr <- newArray (0, numDelays * delayBufCap - 1) 0
        delayValsArr <- newArray (0, numDelays * delayBufCap - 1) 0.0

        aboveRegsArr <- newListArray (0, 3 * numAboves - 1) aboveFlat
        abovePrevArr <- newArray (0, numAboves - 1) 0

        limitRegsArr <- newListArray (0, 2 * numLimits - 1) limitFlat

        ztfRts <- forM ztfDescs $ \zd -> do
            let normNum = lztfNumCoeffs zd
                normDen = lztfDenCoeffs zd
                nLen = length normNum
                dLen = length normDen
            numArr <- newListArray (0, nLen - 1) normNum
            denArr <- newListArray (0, dLen - 1) normDen
            uHist <- newArray (0, nLen - 1) 0.0
            yHist <- newArray (0, max 0 (dLen - 1)) 0.0
            nextRef <- newIORef (lztfDelay zd)
            return
                AMSZtfRuntime
                    { ztfRtSrcReg = lztfSrcReg zd
                    , ztfRtDestReg = lztfDestReg zd
                    , ztfRtPeriod = lztfPeriod zd
                    , ztfRtNextSample = nextRef
                    , ztfRtNumLen = nLen
                    , ztfRtDenLen = dLen
                    , ztfRtNumCoeffs = numArr
                    , ztfRtDenCoeffs = denArr
                    , ztfRtUHist = uHist
                    , ztfRtYHist = yHist
                    }

        workActive <- newArray (0, maxUnk - 1) 0
        workX <- newArray (0, maxUnk - 1) 0.0
        workF <- newArray (0, maxEq - 1) 0.0
        workFPert <- newArray (0, maxEq - 1) 0.0
        workDx <- newArray (0, maxUnk - 1) 0.0
        workJac <- newArray (0, maxEq * maxUnk - 1) 0.0
        workSysA <- newArray (0, maxUnk * maxUnk - 1) 0.0
        workSysB <- newArray (0, maxUnk - 1) 0.0

        stageQArr <- newArray (0, max 0 (numDiff - 1)) 0.0
        stageDotArr <- newArray (0, max 0 (numDiff - 1)) 0.0
        prevQArr <- newArray (0, max 0 (numDiff - 1)) 0.0
        prevDotArr <- newArray (0, max 0 (numDiff - 1)) 0.0
        hRef <- newIORef 1.0e-9

        let unknowns =
                AMSUnknowns
                    { unkNumAlg = numAlg
                    , unkAlgRegs = algArr
                    , unkNumDiff = numDiff
                    , unkDiffQuantRegs = diffQArr
                    , unkDiffDotRegs = diffDotArr
                    , unkCommittedQ = commQArr
                    , unkCommittedDot = commDotArr
                    , unkStageQ = stageQArr
                    , unkStageDot = stageDotArr
                    , unkPrevQ = prevQArr
                    , unkPrevDot = prevDotArr
                    }
            attributes =
                AMSAttributes
                    { attrNumIntegs = numIntegs
                    , attrIntegSrc = integSrcArr
                    , attrIntegDest = integDestArr
                    , attrIntegState = integStateArr
                    , attrNumSlews = numSlews
                    , attrSlewRegs = slewRegsArr
                    , attrSlewState = slewStateArr
                    , attrNumRamps = numRamps
                    , attrRampRegs = rampRegsArr
                    , attrRampState = rampStateArr
                    , attrNumDelays = numDelays
                    , attrDelayRegs = delayRegsArr
                    , attrDelayMeta = delayMetaArr
                    , attrDelayTimes = delayTimesArr
                    , attrDelayVals = delayValsArr
                    , attrNumAboves = numAboves
                    , attrAboveRegs = aboveRegsArr
                    , attrAbovePrev = abovePrevArr
                    , attrNumLimits = numLimits
                    , attrLimitRegs = limitRegsArr
                    , attrZtfs = ztfRts
                    }
            workspace =
                AMSWorkBuffers
                    { wbActive = workActive
                    , wbX = workX
                    , wbF = workF
                    , wbFPert = workFPert
                    , wbDx = workDx
                    , wbJac = workJac
                    , wbSysA = workSysA
                    , wbSysB = workSysB
                    }
            amsState =
                AMSState
                    { amsActive = True
                    , amsEvalDAEs = evalStep
                    , amsNumEqus = numEqus
                    , amsEquResRegs = equResArr
                    , amsUnknowns = unknowns
                    , amsAttributes = attributes
                    , amsWorkspace = workspace
                    , amsDomainReg = domReg
                    , amsLastTime = 0
                    , amsInitialized = False
                    , amsAdaptiveH = hRef
                    }
        return (simState{simAMS = amsState})

-- | Read a numeric register (Real, Int, Time, Bool, Enum) as a 'Double'.
readNumericAsDouble :: MemoryPool -> MemIndex -> IO Double
readNumericAsDouble mem !reg = do
    tag <- unsafeReadArray (mpTags mem) reg
    case tag of
        TagReal -> unsafeReadArray (mpReals mem) reg
        _ -> fromIntegral <$> unsafeReadArray (mpInts mem) reg

-- | Read a time duration register in femtoseconds.
readTimeFs :: MemoryPool -> MemIndex -> IO Time
readTimeFs mem !reg = do
    tag <- unsafeReadArray (mpTags mem) reg
    case tag of
        TagReal -> do
            d <- unsafeReadArray (mpReals mem) reg
            return (round (d * 1.0e15))
        _ -> unsafeReadArray (mpInts mem) reg

-- | Solve the DC / quiescent operating point (or post-break re-initialization) at h = 0.
solveAMSOperatingPoint :: MemoryPool -> SimState -> IO (SimState, [MemIndex])
solveAMSOperatingPoint mem state
    | not (amsActive ams) = return (state, [])
    | otherwise = do
        let !curTime = simTime state
            !isFirst = not (amsInitialized ams)

        if isFirst
            then do
                -- Initialize slew states from pre-solve initial values
                forM_ [0 .. amsNumSlews ams - 1] $ \k -> do
                    SlewRegisters srcReg _ _ dstReg <- readSlewRegisters ams k
                    v0 <- unsafeReadArray (mpReals mem) srcReg
                    unsafeWriteArray (amsSlewState ams) k v0
                    unsafeWriteArray (mpTags mem) dstReg TagReal
                    unsafeWriteArray (mpReals mem) dstReg v0

                -- Initialize ramp states from initial signal values
                forM_ [0 .. amsNumRamps ams - 1] $ \k -> do
                    RampRegisters sigReg _ _ dstReg <- readRampRegisters ams k
                    v0 <- readNumericAsDouble mem sigReg
                    writeRampState ams k (RampState v0 v0 0.0)
                    unsafeWriteArray (mpTags mem) dstReg TagReal
                    unsafeWriteArray (mpReals mem) dstReg v0

                -- Initialize integral states to 0.0
                forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                    dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                    unsafeWriteArray (amsIntegState ams) k 0.0
                    unsafeWriteArray (mpTags mem) dstReg TagReal
                    unsafeWriteArray (mpReals mem) dstReg 0.0

                -- Initialize delayed states at t = 0
                forM_ [0 .. amsNumDelays ams - 1] $ \k -> do
                    srcReg <- unsafeReadArray (amsDelayRegs ams) (3 * k)
                    dstReg <- unsafeReadArray (amsDelayRegs ams) (3 * k + 2)
                    v0 <- unsafeReadArray (mpReals mem) srcReg
                    unsafeWriteArray (amsDelayMeta ams) (2 * k) 0
                    unsafeWriteArray (amsDelayMeta ams) (2 * k + 1) 1
                    unsafeWriteArray (amsDelayTimes ams) (k * delayBufCap) curTime
                    unsafeWriteArray (amsDelayVals ams) (k * delayBufCap) v0
                    unsafeWriteArray (mpTags mem) dstReg TagReal
                    unsafeWriteArray (mpReals mem) dstReg v0
            else do
                -- Maintain continuous slew, ramp, and integral states across break/event
                forM_ [0 .. amsNumSlews ams - 1] $ \k -> do
                    dstReg <- readSlewDestRegister ams k
                    vSlew <- unsafeReadArray (amsSlewState ams) k
                    unsafeWriteArray (mpReals mem) dstReg vSlew

                forM_ [0 .. amsNumRamps ams - 1] $ \k -> do
                    dstReg <- readRampDestRegister ams k
                    RampState vRamp _ _ <- readRampState ams k
                    unsafeWriteArray (mpReals mem) dstReg vRamp

                forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                    dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                    vInt <- unsafeReadArray (amsIntegState ams) k
                    unsafeWriteArray (mpReals mem) dstReg vInt

                updateDelayedOutputs mem ams curTime

        -- Set up active unknowns for h = 0: algebraic quantities + differential derivatives
        let !nAlg = amsNumAlg ams
            !nDiff = amsNumDiff ams
            !nAct = nAlg + nDiff
            !activeArr = amsWorkActive ams
        forM_ [0 .. nAlg - 1] $ \i -> do
            r <- unsafeReadArray (amsAlgRegs ams) i
            unsafeWriteArray (amsWorkActive ams) i r
        forM_ [0 .. nDiff - 1] $ \i -> do
            r <- unsafeReadArray (amsDiffDotRegs ams) i
            unsafeWriteArray (amsWorkActive ams) (nAlg + i) r

        _ <- solveNewtonSystem mem ams nAct (return ())

        -- Evaluate ZTF filters due at curTime (after algebraic inputs settle)
        ztfChanged <- evalZtfFilters mem (amsZtfs ams) curTime
        when ztfChanged $ do
            _ <- solveNewtonSystem mem ams nAct (return ())
            return ()

        -- Commit differential quantities and derivatives
        forM_ [0 .. nDiff - 1] $ \k -> do
            qReg <- unsafeReadArray (amsDiffQuantRegs ams) k
            dReg <- unsafeReadArray (amsDiffDotRegs ams) k
            qv <- unsafeReadArray (mpReals mem) qReg
            dv <- unsafeReadArray (mpReals mem) dReg
            unsafeWriteArray (amsCommittedQ ams) k qv
            unsafeWriteArray (amsCommittedDot ams) k dv

        -- Update initial delay sample at curTime if first initialization
        when isFirst $
            forM_ [0 .. amsNumDelays ams - 1] $ \k -> do
                srcReg <- unsafeReadArray (amsDelayRegs ams) (3 * k)
                dstReg <- unsafeReadArray (amsDelayRegs ams) (3 * k + 2)
                v0 <- unsafeReadArray (mpReals mem) srcReg
                unsafeWriteArray (amsDelayVals ams) (k * delayBufCap) v0
                unsafeWriteArray (mpReals mem) dstReg v0

        -- Update 'above boolean outputs
        aboveChanged <- updateAboveOutputs mem ams isFirst

        -- Transition domain signal to time_domain (1) on first initialization
        domRegs <-
            if isFirst && amsDomainReg ams >= 0
                then do
                    let dReg = amsDomainReg ams
                    unsafeWriteArray (mpTags mem) dReg TagEnum
                    unsafeWriteArray (mpInts mem) dReg 1
                    return [dReg]
                else return []

        algRegsList <- mapM (unsafeReadArray (amsAlgRegs ams)) [0 .. nAlg - 1]
        diffQRegsList <- mapM (unsafeReadArray (amsDiffQuantRegs ams)) [0 .. nDiff - 1]

        let !ams' =
                ams
                    { amsInitialized = True
                    , amsLastTime = curTime
                    }
            !changedRegs = domRegs ++ aboveChanged ++ algRegsList ++ diffQRegsList
        return (state{simAMS = ams'}, changedRegs)
    where
        ams = simAMS state

-- | Integrate the VHDL-AMS DAE system from 'simTime' toward 'targetTime'.
-- Stops early if a 'Q\'above(E)' threshold crossing is detected.
stepAMSTransient :: MemoryPool -> Time -> SimState -> IO (SimState, Time, [MemIndex])
stepAMSTransient mem targetTime state
    | not (amsActive ams) || targetTime <= simTime state =
        return (state, targetTime, [])
    | otherwise = do
        let !startTime = simTime state
            !totalSpan = targetTime - startTime
            !maxStepFs
                | totalSpan <= 1000 = max 1 totalSpan
                | totalSpan <= 20000000 = max 1000 (totalSpan `div` 200)
                | otherwise = 100000

            !nAlg = amsNumAlg ams
            !nDiff = amsNumDiff ams
            !nAct = nAlg + nDiff
            !activeArr = amsWorkActive ams

        -- Active unknowns for h > 0: algebraic quantities + differential quantities
        forM_ [0 .. nAlg - 1] $ \i -> do
            r <- unsafeReadArray (amsAlgRegs ams) i
            unsafeWriteArray (amsWorkActive ams) i r
        forM_ [0 .. nDiff - 1] $ \i -> do
            r <- unsafeReadArray (amsDiffQuantRegs ams) i
            unsafeWriteArray (amsWorkActive ams) (nAlg + i) r

        algRegsList <- mapM (unsafeReadArray (amsAlgRegs ams)) [0 .. nAlg - 1]
        diffQRegsList <- mapM (unsafeReadArray (amsDiffQuantRegs ams)) [0 .. nDiff - 1]

        let recordTraj !tSec =
                let !tMap = unTrajectoryMap (simTrajectoryRecorders state)
                 in unless (IM.null tMap) $
                        IM.foldlWithKey'
                            ( \acc targetIdx (TrajectoryRef trajRef) -> do
                                acc
                                val <- unsafeReadArray (mpReals mem) targetIdx
                                modifyIORef' trajRef ((tSec, val) :)
                            )
                            (pure ())
                            tMap

        when (startTime == 0) $ recordTraj 0.0

        let !gamma = 2.0 - sqrt 2.0
            !oneMinusGamma = 1.0 - gamma
            !alpha2Coeff = (2.0 - gamma) / oneMinusGamma
            !cGammaCoeff = 1.0 / (gamma * oneMinusGamma)
            !c0Coeff = oneMinusGamma / gamma
            !lteCoeff = abs ((-3.0 * gamma * gamma + 4.0 * gamma - 2.0) / (12.0 * (2.0 - gamma)))

        -- Checkpoint storage for trial step rollback
        (savedActive :: IOUArray Int Double) <- newArray (0, max 0 (nAct - 1)) 0.0
        (savedRamp :: IOUArray Int Double) <- newArray (0, max 0 (3 * amsNumRamps ams - 1)) 0.0
        (savedInteg :: IOUArray Int Double) <- newArray (0, max 0 (amsNumIntegs ams - 1)) 0.0
        (savedSlew :: IOUArray Int Double) <- newArray (0, max 0 (amsNumSlews ams - 1)) 0.0

        let saveCheckpoint :: IO ()
            saveCheckpoint = do
                forM_ [0 .. nAct - 1] $ \j -> do
                    reg <- unsafeReadArray activeArr j
                    v <- unsafeReadArray (mpReals mem) reg
                    unsafeWriteArray savedActive j v
                forM_ [0 .. 3 * amsNumRamps ams - 1] $ \k -> do
                    v <- unsafeReadArray (amsRampState ams) k
                    unsafeWriteArray savedRamp k v
                forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                    v <- unsafeReadArray (amsIntegState ams) k
                    unsafeWriteArray savedInteg k v
                forM_ [0 .. amsNumSlews ams - 1] $ \k -> do
                    v <- unsafeReadArray (amsSlewState ams) k
                    unsafeWriteArray savedSlew k v

            restoreCheckpoint :: IO ()
            restoreCheckpoint = do
                forM_ [0 .. nAct - 1] $ \j -> do
                    reg <- unsafeReadArray activeArr j
                    v <- unsafeReadArray savedActive j
                    unsafeWriteArray (mpReals mem) reg v
                forM_ [0 .. 3 * amsNumRamps ams - 1] $ \k -> do
                    v <- unsafeReadArray savedRamp k
                    unsafeWriteArray (amsRampState ams) k v
                forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                    v <- unsafeReadArray savedInteg k
                    unsafeWriteArray (amsIntegState ams) k v
                forM_ [0 .. amsNumSlews ams - 1] $ \k -> do
                    v <- unsafeReadArray savedSlew k
                    unsafeWriteArray (amsSlewState ams) k v

        let loopStep :: Time -> Int -> IO (Time, [MemIndex])
            loopStep !tCurr !retryCount
                | tCurr >= targetTime = return (targetTime, [])
                | otherwise = do
                    nextZtfTime <- earliestZtfSample (amsZtfs ams) targetTime
                    hCurSec <- readIORef (amsAdaptiveH ams)
                    let !rawHCurFs = max 1000 (round (hCurSec * 1.0e15) :: Time)
                        !hCurFs =
                            if amsNumAboves ams > 0 then min maxStepFs rawHCurFs else rawHCurFs
                        !tStepLim = min targetTime (min nextZtfTime (tCurr + hCurFs))
                        !tNext = if tStepLim <= tCurr then min targetTime (tCurr + 1) else tStepLim
                        !dtFs = tNext - tCurr
                        !h = fromIntegral dtFs * 1.0e-15
                        !dtGammaFs = max 1 (round (fromIntegral dtFs * gamma) :: Time)
                        !tGamma = min tNext (tCurr + dtGammaFs)
                        !hGamma = fromIntegral dtGammaFs * 1.0e-15
                        !alpha1 = if hGamma > 1.0e-30 then 2.0 / hGamma else 0.0
                        !alpha2 = if h > 1.0e-30 then alpha2Coeff / h else 0.0
                        !cGamma = if h > 1.0e-30 then cGammaCoeff / h else 0.0
                        !c0 = if h > 1.0e-30 then c0Coeff / h else 0.0

                    saveCheckpoint

                    if nDiff <= 0
                        then do
                            -- Pure algebraic circuit: single solve over full step h
                            stepRampOutputs mem ams h
                            updateDelayedOutputs mem ams tNext
                            _ <- evalZtfFilters mem (amsZtfs ams) tNext

                            let preEvalHook :: IO ()
                                preEvalHook = do
                                    forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                                        srcReg <- unsafeReadArray (amsIntegSrcRegs ams) k
                                        dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                                        srcVal <- unsafeReadArray (mpReals mem) srcReg
                                        prevInt <- unsafeReadArray (amsIntegState ams) k
                                        unsafeWriteArray (mpReals mem) dstReg (prevInt + h * srcVal)

                                    stepSlewOutputs mem ams h

                            _ <- solveNewtonSystem mem ams nAct preEvalHook
                            preEvalHook
                            runCombStep (amsEvalDAEs ams) mem

                            forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                                dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                                iv <- unsafeReadArray (mpReals mem) dstReg
                                unsafeWriteArray (amsIntegState ams) k iv

                            commitSlewOutputs mem ams

                            recordDelaySamples mem ams tNext
                            when (simTracing state) $ do
                                let !changedSet = IS.fromList algRegsList
                                dumpFST tNext 0 mem (Just changedSet)
                            let !tSec = fromIntegral tNext * 1.0e-15
                            recordTraj tSec
                            aboveChanged <- updateAboveOutputs mem ams False
                            if not (null aboveChanged)
                                then return (tNext, aboveChanged)
                                else loopStep tNext 0
                        else do
                            -- Differential circuit: TR-BDF2 two-stage L-stable solve
                            -- Stage 1: Trapezoidal over gamma * h
                            stepRampOutputs mem ams hGamma
                            updateDelayedOutputs mem ams tGamma
                            _ <- evalZtfFilters mem (amsZtfs ams) tGamma

                            let preEvalStage1 :: IO ()
                                preEvalStage1 = do
                                    forM_ [0 .. nDiff - 1] $ \k -> do
                                        qReg <- unsafeReadArray (amsDiffQuantRegs ams) k
                                        dReg <- unsafeReadArray (amsDiffDotRegs ams) k
                                        qTrial <- unsafeReadArray (mpReals mem) qReg
                                        qPrev <- unsafeReadArray (amsCommittedQ ams) k
                                        dPrev <- unsafeReadArray (amsCommittedDot ams) k
                                        let !dTrial = alpha1 * (qTrial - qPrev) - dPrev
                                        unsafeWriteArray (mpReals mem) dReg dTrial

                                    forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                                        srcReg <- unsafeReadArray (amsIntegSrcRegs ams) k
                                        dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                                        srcVal <- unsafeReadArray (mpReals mem) srcReg
                                        prevInt <- unsafeReadArray (amsIntegState ams) k
                                        unsafeWriteArray
                                            (mpReals mem)
                                            dstReg
                                            (prevInt + hGamma * srcVal)

                                    stepSlewOutputs mem ams hGamma

                            conv1 <- solveNewtonSystem mem ams nAct preEvalStage1
                            preEvalStage1
                            runCombStep (amsEvalDAEs ams) mem

                            forM_ [0 .. nDiff - 1] $ \k -> do
                                qReg <- unsafeReadArray (amsDiffQuantRegs ams) k
                                dReg <- unsafeReadArray (amsDiffDotRegs ams) k
                                qv <- unsafeReadArray (mpReals mem) qReg
                                dv <- unsafeReadArray (mpReals mem) dReg
                                unsafeWriteArray (amsStageQ ams) k qv
                                unsafeWriteArray (amsStageDot ams) k dv

                            -- Stage 2: BDF-2 over full step h
                            stepRampOutputs mem ams ((1.0 - gamma) * h)
                            updateDelayedOutputs mem ams tNext
                            _ <- evalZtfFilters mem (amsZtfs ams) tNext

                            let preEvalStage2 :: IO ()
                                preEvalStage2 = do
                                    forM_ [0 .. nDiff - 1] $ \k -> do
                                        qReg <- unsafeReadArray (amsDiffQuantRegs ams) k
                                        dReg <- unsafeReadArray (amsDiffDotRegs ams) k
                                        qTrial <- unsafeReadArray (mpReals mem) qReg
                                        qGamma <- unsafeReadArray (amsStageQ ams) k
                                        q0 <- unsafeReadArray (amsCommittedQ ams) k
                                        let !dTrial = alpha2 * qTrial - cGamma * qGamma + c0 * q0
                                        unsafeWriteArray (mpReals mem) dReg dTrial

                                    forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                                        srcReg <- unsafeReadArray (amsIntegSrcRegs ams) k
                                        dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                                        srcVal <- unsafeReadArray (mpReals mem) srcReg
                                        prevInt <- unsafeReadArray (amsIntegState ams) k
                                        unsafeWriteArray (mpReals mem) dstReg (prevInt + h * srcVal)

                                    stepSlewOutputs mem ams h

                            conv2 <- solveNewtonSystem mem ams nAct preEvalStage2
                            preEvalStage2
                            runCombStep (amsEvalDAEs ams) mem

                            -- Compute Local Truncation Error (LTE)
                            let calcLTE :: Int -> Double -> IO Double
                                calcLTE !k !acc
                                    | k >= nDiff = return (sqrt (acc / fromIntegral (max 1 nDiff)))
                                    | otherwise = do
                                        qReg <- unsafeReadArray (amsDiffQuantRegs ams) k
                                        x1 <- unsafeReadArray (mpReals mem) qReg
                                        xG <- unsafeReadArray (amsStageQ ams) k
                                        x0 <- unsafeReadArray (amsCommittedQ ams) k
                                        let !diff2 = (x1 - xG) / oneMinusGamma
                                            !diff1 = (xG - x0) / gamma
                                            !err = lteCoeff * abs (diff2 - diff1)
                                            !sc = 1.0e-3 * max (abs x1) (abs x0) + 1.0e-6
                                            !ratio = err / sc
                                        calcLTE (k + 1) (acc + ratio * ratio)

                            errNorm <- calcLTE 0 0.0
                            let !stepAccepted =
                                    (conv1 && conv2 && errNorm <= 1.0)
                                        || retryCount >= 6
                                        || dtFs <= 1000

                            if stepAccepted
                                then do
                                    -- Adapt step size for next step: expand if error small, clamp to [0.2, 2.0]
                                    let !factor =
                                            min
                                                2.0
                                                (max 0.2 (0.9 * (errNorm + 1.0e-4) ** (-1.0 / 3.0)))
                                        !hNew = min 1.0e-7 (max 1.0e-12 (h * factor))
                                    writeIORef (amsAdaptiveH ams) hNew

                                    -- Commit state at tNext
                                    forM_ [0 .. nDiff - 1] $ \k -> do
                                        qReg <- unsafeReadArray (amsDiffQuantRegs ams) k
                                        dReg <- unsafeReadArray (amsDiffDotRegs ams) k
                                        qv <- unsafeReadArray (mpReals mem) qReg
                                        dv <- unsafeReadArray (mpReals mem) dReg
                                        unsafeWriteArray (amsCommittedQ ams) k qv
                                        unsafeWriteArray (amsCommittedDot ams) k dv

                                    forM_ [0 .. amsNumIntegs ams - 1] $ \k -> do
                                        dstReg <- unsafeReadArray (amsIntegDestRegs ams) k
                                        iv <- unsafeReadArray (mpReals mem) dstReg
                                        unsafeWriteArray (amsIntegState ams) k iv

                                    commitSlewOutputs mem ams

                                    recordDelaySamples mem ams tNext

                                    when (simTracing state) $ do
                                        let !changedSet = IS.fromList (algRegsList ++ diffQRegsList)
                                        dumpFST tNext 0 mem (Just changedSet)
                                    let !tSec = fromIntegral tNext * 1.0e-15
                                    recordTraj tSec

                                    -- Check for 'above threshold crossings
                                    aboveChanged <- updateAboveOutputs mem ams False
                                    if not (null aboveChanged)
                                        then return (tNext, aboveChanged)
                                        else loopStep tNext 0
                                else do
                                    -- Step rejected: roll back state and retry with reduced h
                                    restoreCheckpoint
                                    let !factor = max 0.1 (0.5 * (errNorm + 1.0e-4) ** (-1.0 / 3.0))
                                        !hRetry = max 1.0e-15 (h * factor)
                                    writeIORef (amsAdaptiveH ams) hRetry
                                    loopStep tCurr (retryCount + 1)

        (!tDone, aboveEvs) <- loopStep startTime 0
        let !ams' = ams{amsLastTime = tDone}
            !allChanged = aboveEvs ++ algRegsList ++ diffQRegsList
        return (state{simAMS = ams'}, tDone, allChanged)
    where
        ams = simAMS state

-- | Advance all 'ramp attributes by step duration @h@ seconds.
stepRampOutputs :: MemoryPool -> AMSState -> Double -> IO ()
stepRampOutputs mem ams !h =
    forM_ [0 .. amsNumRamps ams - 1] $ \k -> do
        RampRegisters sigReg trReg tfReg dstReg <- readRampRegisters ams k
        vTarget <- readNumericAsDouble mem sigReg
        tr <- unsafeReadArray (mpReals mem) trReg
        tf <- unsafeReadArray (mpReals mem) tfReg
        RampState yCurr lastTarget oldSlope <- readRampState ams k

        (newSlope, updatedTarget) <-
            if abs (vTarget - lastTarget) > 1.0e-15
                then do
                    let !diff = vTarget - yCurr
                        !dur = if diff >= 0.0 then tr else tf
                        !computedSlope =
                            if dur <= 1.0e-18
                                then diff / max 1.0e-18 h
                                else diff / dur
                    pure (computedSlope, vTarget)
                else pure (oldSlope, lastTarget)

        let !yNext
                | abs (vTarget - yCurr) <= 1.0e-15 = vTarget
                | newSlope > 0.0 = min vTarget (yCurr + newSlope * h)
                | newSlope < 0.0 = max vTarget (yCurr + newSlope * h)
                | otherwise = vTarget
        writeRampState ams k (RampState yNext updatedTarget newSlope)
        unsafeWriteArray (mpReals mem) dstReg yNext

-- | Update all 'delayed quantity outputs at @curTime@ by linear interpolation.
updateDelayedOutputs :: MemoryPool -> AMSState -> Time -> IO ()
updateDelayedOutputs mem ams !curTime =
    forM_ [0 .. amsNumDelays ams - 1] $ \k -> do
        dlyReg <- unsafeReadArray (amsDelayRegs ams) (3 * k + 1)
        dstReg <- unsafeReadArray (amsDelayRegs ams) (3 * k + 2)
        delayFs <- readTimeFs mem dlyReg
        let !tQuery = curTime - max 0 delayFs
        val <- interpolateDelayHistory ams k tQuery
        unsafeWriteArray (mpReals mem) dstReg val

-- | Linearly interpolate the ring buffer of delay instance @k@ at @tQuery@.
interpolateDelayHistory :: AMSState -> Int -> Time -> IO Double
interpolateDelayHistory ams !k !tQuery = do
    writePos <- unsafeReadArray (amsDelayMeta ams) (2 * k)
    cnt <- unsafeReadArray (amsDelayMeta ams) (2 * k + 1)
    let !base = k * delayBufCap
    if cnt <= 0
        then return 0.0
        else do
            let !oldestIdx =
                    if cnt < delayBufCap
                        then 0
                        else (writePos + 1) `mod` delayBufCap
                !newestIdx = writePos
            tOldest <- unsafeReadArray (amsDelayTimes ams) (base + oldestIdx)
            if tQuery <= tOldest
                then unsafeReadArray (amsDelayVals ams) (base + oldestIdx)
                else do
                    tNewest <- unsafeReadArray (amsDelayTimes ams) (base + newestIdx)
                    if tQuery >= tNewest
                        then unsafeReadArray (amsDelayVals ams) (base + newestIdx)
                        else do
                            let scanBack :: Int -> Int -> IO Double
                                scanBack !idx !remSteps
                                    | remSteps <= 1 =
                                        unsafeReadArray (amsDelayVals ams) (base + idx)
                                    | otherwise = do
                                        let !prevIdx =
                                                if idx == 0
                                                    then delayBufCap - 1
                                                    else idx - 1
                                        t1 <- unsafeReadArray (amsDelayTimes ams) (base + prevIdx)
                                        t2 <- unsafeReadArray (amsDelayTimes ams) (base + idx)
                                        if tQuery >= t1 && tQuery <= t2
                                            then do
                                                v1 <-
                                                    unsafeReadArray
                                                        (amsDelayVals ams)
                                                        (base + prevIdx)
                                                v2 <-
                                                    unsafeReadArray (amsDelayVals ams) (base + idx)
                                                if t2 <= t1
                                                    then return v2
                                                    else do
                                                        let !alpha =
                                                                fromIntegral (tQuery - t1)
                                                                    / fromIntegral (t2 - t1)
                                                        return (v1 + alpha * (v2 - v1))
                                            else scanBack prevIdx (remSteps - 1)
                            scanBack newestIdx cnt

-- | Append a sample at @curTime@ to each 'delayed ring buffer.
recordDelaySamples :: MemoryPool -> AMSState -> Time -> IO ()
recordDelaySamples mem ams !curTime =
    forM_ [0 .. amsNumDelays ams - 1] $ \k -> do
        srcReg <- unsafeReadArray (amsDelayRegs ams) (3 * k)
        val <- unsafeReadArray (mpReals mem) srcReg
        writePos <- unsafeReadArray (amsDelayMeta ams) (2 * k)
        cnt <- unsafeReadArray (amsDelayMeta ams) (2 * k + 1)
        let !base = k * delayBufCap
        tLast <- unsafeReadArray (amsDelayTimes ams) (base + writePos)
        if cnt > 0 && curTime == tLast
            then unsafeWriteArray (amsDelayVals ams) (base + writePos) val
            else do
                let !nextPos = (writePos + 1) `mod` delayBufCap
                    !nextCnt = min delayBufCap (cnt + 1)
                unsafeWriteArray (amsDelayTimes ams) (base + nextPos) curTime
                unsafeWriteArray (amsDelayVals ams) (base + nextPos) val
                unsafeWriteArray (amsDelayMeta ams) (2 * k) nextPos
                unsafeWriteArray (amsDelayMeta ams) (2 * k + 1) nextCnt

-- | Find the earliest upcoming sample time across all 'ztf filters.
earliestZtfSample :: [AMSZtfRuntime] -> Time -> IO Time
earliestZtfSample zs !limit =
    foldM (\acc z -> min acc <$> readIORef (ztfRtNextSample z)) limit zs

-- | Evaluate any discrete Z-transform ('ztf) filters whose sample time has arrived.
evalZtfFilters :: MemoryPool -> [AMSZtfRuntime] -> Time -> IO Bool
evalZtfFilters mem zs !curTime = or <$> traverse checkAndStep zs
    where
        checkAndStep z = do
            tSample <- readIORef (ztfRtNextSample z)
            if curTime >= tSample
                then stepSingleZtf mem z curTime >> return True
                else return False

-- | Advance a single 'ztf filter at sample time.
stepSingleZtf :: MemoryPool -> AMSZtfRuntime -> Time -> IO ()
stepSingleZtf mem z !curTime = do
    let !nLen = ztfRtNumLen z
        !dLen = ztfRtDenLen z
        !uHist = ztfRtUHist z
        !yHist = ztfRtYHist z
        !bArr = ztfRtNumCoeffs z
        !aArr = ztfRtDenCoeffs z

    -- Shift input history u[k-j]
    let shiftDown :: IOUArray Int Double -> Int -> IO ()
        shiftDown arr !idx
            | idx <= 0 = return ()
            | otherwise = do
                prev <- unsafeReadArray arr (idx - 1)
                unsafeWriteArray arr idx prev
                shiftDown arr (idx - 1)

    shiftDown uHist (nLen - 1)
    uVal <- unsafeReadArray (mpReals mem) (ztfRtSrcReg z)
    unsafeWriteArray uHist 0 uVal

    -- Compute sum_{i=0}^{m} b_i * u[k-i]
    let sumNum :: Int -> Double -> IO Double
        sumNum !i !acc
            | i >= nLen = return acc
            | otherwise = do
                bi <- unsafeReadArray bArr i
                ui <- unsafeReadArray uHist i
                sumNum (i + 1) (acc + bi * ui)

    -- Compute sum_{j=1}^{n} a_j * y[k-j]
    let sumDen :: Int -> Double -> IO Double
        sumDen !j !acc
            | j >= dLen = return acc
            | otherwise = do
                aj <- unsafeReadArray aArr j
                yj <- unsafeReadArray yHist (j - 1)
                sumDen (j + 1) (acc + aj * yj)

    numPart <- sumNum 0 0.0
    denPart <- sumDen 1 0.0
    let !yNew = numPart - denPart

    when (dLen > 1) $ do
        shiftDown yHist (dLen - 2)
        unsafeWriteArray yHist 0 yNew

    unsafeWriteArray (mpTags mem) (ztfRtDestReg z) TagReal
    unsafeWriteArray (mpReals mem) (ztfRtDestReg z) yNew

    tPrev <- readIORef (ztfRtNextSample z)
    let !period = ztfRtPeriod z
        advanceSample !t
            | t > curTime = t
            | otherwise = advanceSample (t + period)
    writeIORef (ztfRtNextSample z) (advanceSample tPrev)

-- | Update all 'above boolean outputs and return registers whose boolean state changed.
updateAboveOutputs :: MemoryPool -> AMSState -> Bool -> IO [MemIndex]
updateAboveOutputs mem ams !isFirst = go 0 []
    where
        !nAboves = amsNumAboves ams
        go :: Int -> [MemIndex] -> IO [MemIndex]
        go !k !acc
            | k >= nAboves = return (reverse acc)
            | otherwise = do
                qReg <- unsafeReadArray (amsAboveRegs ams) (3 * k)
                thReg <- unsafeReadArray (amsAboveRegs ams) (3 * k + 1)
                dstReg <- unsafeReadArray (amsAboveRegs ams) (3 * k + 2)
                qv <- unsafeReadArray (mpReals mem) qReg
                thv <- unsafeReadArray (mpReals mem) thReg
                prevW8 <- unsafeReadArray (amsAbovePrev ams) k
                let !newW8 = if qv > thv then (1 :: Word8) else 0
                    !newInt = if newW8 /= 0 then (1 :: Int) else 0
                unsafeWriteArray (mpTags mem) dstReg TagBool
                unsafeWriteArray (mpInts mem) dstReg newInt
                unsafeWriteArray (amsAbovePrev ams) k newW8
                if isFirst || newW8 /= prevW8
                    then go (k + 1) (dstReg : acc)
                    else go (k + 1) acc

-- | Solve the active nonlinear system F(x) = 0 using damped Newton-Raphson
-- and Levenberg-Marquardt normal equations.
-- Returns 'True' if the system converged within tolerance, 'False' otherwise.
solveNewtonSystem :: MemoryPool -> AMSState -> Int -> IO () -> IO Bool
solveNewtonSystem mem ams !nAct preEvalHook
    | nAct <= 0 || mEqu <= 0 = do
        preEvalHook
        runCombStep (amsEvalDAEs ams) mem
        return True
    | otherwise = iterateNR 0
    where
        !mEqu = amsNumEqus ams
        !activeArr = amsWorkActive ams
        !equArr = amsEquResRegs ams
        !workX = amsWorkX ams
        !workF = amsWorkF ams
        !workDx = amsWorkDx ams
        !workJac = amsWorkJac ams
        !workSysA = amsWorkSysA ams
        !workSysB = amsWorkSysB ams
        !maxIter = 80

        evalSystemResiduals :: Bool -> IO (Bool, Double, Double)
        evalSystemResiduals !recordWorkF = do
            forM_ [0 .. mEqu - 1] $ \i -> do
                r <- unsafeReadArray equArr i
                unsafeWriteArray (mpReals mem) r 0.0
            preEvalHook
            runCombStep (amsEvalDAEs ams) mem
            let checkLoop :: Int -> Bool -> Double -> Double -> IO (Bool, Double, Double)
                checkLoop !i !bad !maxAbs !sumSq
                    | i >= mEqu = return (bad, maxAbs, sumSq)
                    | otherwise = do
                        r <- unsafeReadArray equArr i
                        fv <- unsafeReadArray (mpReals mem) r
                        when recordWorkF $
                            unsafeWriteArray workF i fv
                        let !isBad = isNaN fv || isInfinite fv
                        checkLoop
                            (i + 1)
                            (bad || isBad)
                            (if isBad then maxAbs else max maxAbs (abs fv))
                            (if isBad then sumSq else sumSq + fv * fv)
            checkLoop 0 False 0.0 0.0

        evalResiduals :: IO (Double, Double)
        evalResiduals = (\(_, maxAbs, sumSq) -> (maxAbs, sumSq)) <$> evalSystemResiduals True

        evalTrialNorm :: IO (Bool, Double, Double)
        evalTrialNorm = evalSystemResiduals False

        iterateNR :: Int -> IO Bool
        iterateNR !iter
            | iter >= maxIter = return False
            | otherwise = do
                forM_ [0 .. nAct - 1] $ \j -> do
                    reg <- unsafeReadArray activeArr j
                    xj <- unsafeReadArray (mpReals mem) reg
                    unsafeWriteArray workX j xj

                (!maxAbsF, !normF2) <- evalResiduals
                if maxAbsF < 1.0e-13
                    then return True
                    else do
                        -- Finite-difference Jacobian J_{i,j}
                        forM_ [0 .. nAct - 1] $ \j -> do
                            reg <- unsafeReadArray activeArr j
                            xj <- unsafeReadArray workX j
                            let !eps = 1.0e-7 * max 1.0 (abs xj)
                            unsafeWriteArray (mpReals mem) reg (xj + eps)
                            forM_ [0 .. mEqu - 1] $ \i -> do
                                r <- unsafeReadArray equArr i
                                unsafeWriteArray (mpReals mem) r 0.0
                            preEvalHook
                            runCombStep (amsEvalDAEs ams) mem
                            forM_ [0 .. mEqu - 1] $ \i -> do
                                r <- unsafeReadArray equArr i
                                fPert <- unsafeReadArray (mpReals mem) r
                                fNom <- unsafeReadArray workF i
                                let !rawDf = (fPert - fNom) / eps
                                    !df = if isNaN rawDf || isInfinite rawDf then 0.0 else rawDf
                                unsafeWriteArray workJac (i * nAct + j) df
                            unsafeWriteArray (mpReals mem) reg xj

                        -- Normal equations: (J^T J + lambda * I) dx = -J^T F
                        let !lambda = 1.0e-12
                        forM_ [0 .. nAct - 1] $ \r -> do
                            let sumRHS :: Int -> Double -> IO Double
                                sumRHS !i !acc
                                    | i >= mEqu = return acc
                                    | otherwise = do
                                        jir <- unsafeReadArray workJac (i * nAct + r)
                                        fi <- unsafeReadArray workF i
                                        sumRHS (i + 1) (acc - jir * fi)
                            rhsVal <- sumRHS 0 0.0
                            unsafeWriteArray workSysB r rhsVal

                            forM_ [r .. nAct - 1] $ \c -> do
                                let sumJTJ :: Int -> Double -> IO Double
                                    sumJTJ !i !acc
                                        | i >= mEqu = return acc
                                        | otherwise = do
                                            jir <- unsafeReadArray workJac (i * nAct + r)
                                            jic <- unsafeReadArray workJac (i * nAct + c)
                                            sumJTJ (i + 1) (acc + jir * jic)
                                jtjVal <- sumJTJ 0 0.0
                                let !entry = if r == c then jtjVal + lambda else jtjVal
                                unsafeWriteArray workSysA (r * nAct + c) entry
                                when (r /= c) $
                                    unsafeWriteArray workSysA (c * nAct + r) entry

                        if nAct > 30
                            then solveSparseSystem nAct workSysA workSysB workDx
                            else solveLinearSystem nAct workSysA workSysB workDx

                        -- Apply user 'limit q with step_limit' scaling
                        applyStepLimits mem ams nAct

                        -- Backtracking line search
                        let lineSearch :: Double -> Int -> IO (Double, Double)
                            lineSearch !alpha !tries = do
                                forM_ [0 .. nAct - 1] $ \j -> do
                                    reg <- unsafeReadArray activeArr j
                                    xj <- unsafeReadArray workX j
                                    dxj <- unsafeReadArray workDx j
                                    unsafeWriteArray (mpReals mem) reg (xj + alpha * dxj)
                                (!isBad, !tMaxAbs, !tNorm2) <- evalTrialNorm
                                if not isBad && (tNorm2 < normF2 || tries >= 22)
                                    then return (alpha, tMaxAbs)
                                    else lineSearch (alpha * 0.5) (tries + 1)

                        (!acceptedAlpha, !newMaxAbsF) <- lineSearch 1.0 0
                        let maxDxLoop :: Int -> Double -> IO Double
                            maxDxLoop !j !acc
                                | j >= nAct = return acc
                                | otherwise = do
                                    dxj <- unsafeReadArray workDx j
                                    maxDxLoop (j + 1) (max acc (acceptedAlpha * abs dxj))

                            maxValLoop :: Int -> Double -> IO Double
                            maxValLoop !j !acc
                                | j >= nAct = return acc
                                | otherwise = do
                                    reg <- unsafeReadArray activeArr j
                                    xj <- unsafeReadArray (mpReals mem) reg
                                    maxValLoop (j + 1) (max acc (abs xj))

                        maxStep <- maxDxLoop 0 0.0
                        maxVal <- maxValLoop 0 0.0
                        let !isConverged =
                                newMaxAbsF < 1.0e-9
                                    || ( maxStep < 1.0e-9 * max 1.0 maxVal + 1.0e-12
                                            && newMaxAbsF < 1.0e-3
                                       )
                                    || (maxStep < 1.0e-6 * max 1.0 maxVal && newMaxAbsF < 1.0e-5)
                        if isConverged
                            then return True
                            else iterateNR (iter + 1)

-- | Scale step vector 'amsWorkDx' if any quantity has a 'limit' specification.
applyStepLimits :: MemoryPool -> AMSState -> Int -> IO ()
applyStepLimits mem ams !nAct
    | amsNumLimits ams <= 0 = return ()
    | otherwise = do
        let findScale :: Int -> Double -> IO Double
            findScale !k !scaleAcc
                | k >= amsNumLimits ams = return scaleAcc
                | otherwise = do
                    qReg <- unsafeReadArray (amsLimitRegs ams) (2 * k)
                    limReg <- unsafeReadArray (amsLimitRegs ams) (2 * k + 1)
                    limVal <- unsafeReadArray (mpReals mem) limReg
                    if limVal <= 0.0
                        then findScale (k + 1) scaleAcc
                        else do
                            let matchAct :: Int -> Double -> IO Double
                                matchAct !j !sc
                                    | j >= nAct = return sc
                                    | otherwise = do
                                        actReg <- unsafeReadArray (amsWorkActive ams) j
                                        if actReg == qReg
                                            then do
                                                dxj <- unsafeReadArray (amsWorkDx ams) j
                                                let !sc' =
                                                        if abs dxj > limVal
                                                            then min sc (limVal / abs dxj)
                                                            else sc
                                                matchAct (j + 1) sc'
                                            else matchAct (j + 1) sc
                            scaleAcc' <- matchAct 0 scaleAcc
                            findScale (k + 1) scaleAcc'

        scale <- findScale 0 1.0
        when (scale < 1.0) $
            forM_ [0 .. nAct - 1] $ \j -> do
                dxj <- unsafeReadArray (amsWorkDx ams) j
                unsafeWriteArray (amsWorkDx ams) j (dxj * scale)

-- | Solve an @n x n@ dense linear system @A * x = b@ in-place using Gaussian
-- elimination with partial pivoting.
solveLinearSystem
    :: Int
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IOUArray Int Double
    -> IO ()
solveLinearSystem !n matA vecB vecX = do
    -- Forward elimination with partial pivoting
    forM_ [0 .. n - 1] $ \k -> do
        let findPivot :: Int -> Int -> Double -> IO (Int, Double)
            findPivot !i !bestRow !bestVal
                | i >= n = return (bestRow, bestVal)
                | otherwise = do
                    v <- abs <$> unsafeReadArray matA (i * n + k)
                    if v > bestVal
                        then findPivot (i + 1) i v
                        else findPivot (i + 1) bestRow bestVal

        p0 <- abs <$> unsafeReadArray matA (k * n + k)
        (!pivRow, !pivAbs) <- findPivot (k + 1) k p0

        when (pivRow /= k) $ do
            forM_ [k .. n - 1] $ \c -> do
                v1 <- unsafeReadArray matA (k * n + c)
                v2 <- unsafeReadArray matA (pivRow * n + c)
                unsafeWriteArray matA (k * n + c) v2
                unsafeWriteArray matA (pivRow * n + c) v1
            b1 <- unsafeReadArray vecB k
            b2 <- unsafeReadArray vecB pivRow
            unsafeWriteArray vecB k b2
            unsafeWriteArray vecB pivRow b1

        when (pivAbs > 1.0e-30) $ do
            pivVal <- unsafeReadArray matA (k * n + k)
            forM_ [k + 1 .. n - 1] $ \i -> do
                aik <- unsafeReadArray matA (i * n + k)
                let !factor = aik / pivVal
                when (abs factor > 0.0) $ do
                    forM_ [k + 1 .. n - 1] $ \c -> do
                        aic <- unsafeReadArray matA (i * n + c)
                        akc <- unsafeReadArray matA (k * n + c)
                        unsafeWriteArray matA (i * n + c) (aic - factor * akc)
                    bi <- unsafeReadArray vecB i
                    bk <- unsafeReadArray vecB k
                    unsafeWriteArray vecB i (bi - factor * bk)

    -- Back-substitution
    let backSub :: Int -> IO ()
        backSub !i
            | i < 0 = return ()
            | otherwise = do
                let sumUpper :: Int -> Double -> IO Double
                    sumUpper !c !acc
                        | c >= n = return acc
                        | otherwise = do
                            aic <- unsafeReadArray matA (i * n + c)
                            xc <- unsafeReadArray vecX c
                            sumUpper (c + 1) (acc + aic * xc)
                bi <- unsafeReadArray vecB i
                s <- sumUpper (i + 1) 0.0
                aii <- unsafeReadArray matA (i * n + i)
                let !xi = if abs aii > 1.0e-30 then (bi - s) / aii else 0.0
                unsafeWriteArray vecX i xi
                backSub (i - 1)
    backSub (n - 1)
