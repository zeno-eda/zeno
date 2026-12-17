{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Zeno.Optimization.DeadSignalElimination
-- Description : Inter-process Dead Signal & Dead Process Elimination pass.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module performs inter-process liveness analysis to eliminate dead signals,
-- unused concurrent signal assignments, and unobserved processes whose outputs
-- never reach any observable side-effect (assertions, reports, file I/O, or waveform traces).
module Zeno.Optimization.DeadSignalElimination
    ( eliminateDeadProcessesAndSignals
    , eliminateDeadProcessesAndSignalsWithStats
    , DeadCodeStats (..)
    )
where

import Data.Array (elems)
import qualified Data.IntSet as IS
import Data.List (foldl')
import qualified Data.Set as Set
import qualified Data.Text as T

import Zeno.Elaboration.IR.Core (Instr (..), MemIndex, ProcessG (..), ProcessID, getDef, getUses)

-- | Statistics collected during global dead code elimination.
data DeadCodeStats = DeadCodeStats
    { statsInitialProcs :: !Int
    , statsLiveProcs :: !Int
    , statsPrunedProcs :: !Int
    , statsLiveSignals :: !Int
    }
    deriving (Show, Eq)

-- | Eliminate dead processes and dead signals.
eliminateDeadProcessesAndSignals
    :: Set.Set MemIndex
    -- ^ Root observable signals (traceMap, top-level ports)
    -> [ProcessG step frame]
    -> [ProcessG step frame]
eliminateDeadProcessesAndSignals rootSignals procs =
    fst (eliminateDeadProcessesAndSignalsWithStats rootSignals procs)

-- | Eliminate dead processes and dead signals and return statistics.
eliminateDeadProcessesAndSignalsWithStats
    :: Set.Set MemIndex
    -- ^ Root observable signals (traceMap, top-level ports)
    -> [ProcessG step frame]
    -> ([ProcessG step frame], DeadCodeStats)
eliminateDeadProcessesAndSignalsWithStats rootSignals procs =
    let initialCount = length procs

        -- Pre-analyze each process
        procInfo = [(p, procDrivenSigs p, procReadSigs p, isIntrinsicallyLive p) | p <- procs]

        -- Initial live processes and root live signals
        initialLiveProcs = IS.fromList [procID p | (p, _, _, isLive) <- procInfo, isLive]
        initialLiveSignals =
            Set.unions (rootSignals : [rSigs | (_, _, rSigs, isLive) <- procInfo, isLive])

        -- Fixed-point iteration to propagate signal liveness backwards
        (finalLiveProcSet, finalLiveSigSet) =
            fixpoint initialLiveProcs initialLiveSignals procInfo

        liveProcs = filter (\p -> IS.member (procID p) finalLiveProcSet) procs
        finalCount = length liveProcs

        stats =
            DeadCodeStats
                { statsInitialProcs = initialCount
                , statsLiveProcs = finalCount
                , statsPrunedProcs = initialCount - finalCount
                , statsLiveSignals = Set.size finalLiveSigSet
                }
     in (liveProcs, stats)
    where
        fixpoint !liveProcs !liveSigs info =
            let (newLiveProcs, newlyReadSigsList) =
                    unzip
                        [ (procID p, rSigs)
                        | (p, dSigs, rSigs, _) <- info
                        , not (IS.member (procID p) liveProcs)
                        , not (Set.null (Set.intersection dSigs liveSigs))
                        ]
             in if null newLiveProcs
                    then (liveProcs, liveSigs)
                    else
                        let nextLiveProcs = foldl' (flip IS.insert) liveProcs newLiveProcs
                            nextLiveSigs = Set.union liveSigs (Set.unions newlyReadSigsList)
                         in fixpoint nextLiveProcs nextLiveSigs info

-- | Collect signals and variables driven/defined by a process.
procDrivenSigs :: ProcessG step frame -> Set.Set MemIndex
procDrivenSigs proc =
    Set.fromList
        [ target
        | inst <- elems (procInsts proc)
        , target <- case inst of
            ScheduleAssign _ t _ -> [t]
            ScheduleArrayAssign _ _ t _ -> [t]
            ScheduleSliceAssign _ _ _ _ _ _ t _ -> [t]
            ScheduleArraySliceAssign _ _ _ _ _ _ _ t _ -> [t]
            StoreArray a _ _ _ _ -> [a]
            StoreSlice a _ _ _ _ _ _ -> [a]
            StoreRecordField r _ _ -> [r]
            StoreGCField h _ _ -> [h]
            CopyMem _ d count -> if count > 0 then [d .. d + count - 1] else [d]
            StoreGCElem h _ _ -> [h]
            Resolve _ _ t -> [t]
            Break _ bElems _ -> map fst bElems
            _ -> maybe [] pure (getDef inst)
        ]

-- | Collect signals read by a process (via instructions and sensitivity lists).
procReadSigs :: ProcessG step frame -> Set.Set MemIndex
procReadSigs proc =
    Set.fromList
        [ idx
        | inst <- elems (procInsts proc)
        , idx <- case inst of
            Wait sigs _ -> sigs
            other -> getUses other
        , idx >= 0
        ]

-- | Determine if a process is intrinsically observable (root of liveness).
isIntrinsicallyLive :: ProcessG step frame -> Bool
isIntrinsicallyLive proc
    | procPath proc == [T.pack "initialization"] = True
    | isExplicitUserProcess proc = True
    | otherwise = any hasObservableSideEffect (elems (procInsts proc))
    where
        isExplicitUserProcess p =
            case reverse (procPath p) of
                (name : _) ->
                    not (T.isPrefixOf "sig_assign" name)
                        && not (T.isPrefixOf "cond_sig_assign" name)
                        && not (T.isPrefixOf "select_sig_assign" name)
                [] -> True

        hasObservableSideEffect Assert{} = True
        hasObservableSideEffect Report{} = True
        hasObservableSideEffect Halt = True
        hasObservableSideEffect Stop = True
        hasObservableSideEffect Call{} = True
        hasObservableSideEffect AllocGC{} = True
        hasObservableSideEffect FreeGC{} = True
        hasObservableSideEffect StoreGCElem{} = True
        hasObservableSideEffect StoreArray{} = True
        hasObservableSideEffect StoreSlice{} = True
        hasObservableSideEffect StoreRecordField{} = True
        hasObservableSideEffect StoreGCField{} = True
        hasObservableSideEffect CopyMem{} = True
        hasObservableSideEffect Break{} = True
        hasObservableSideEffect _ = False
