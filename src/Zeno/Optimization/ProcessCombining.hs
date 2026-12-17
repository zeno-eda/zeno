{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Zeno.Optimization.ProcessCombining
-- Description : Combines static-sensitivity VHDL processes to reduce VM dispatch overhead.
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module merges multiple processes that share identical static sensitivity lists
-- into combined composite processes, drastically cutting context switches, priority queue
-- updates, and memory overhead during simulation.
module Zeno.Optimization.ProcessCombining
    ( combineProcesses
    , combineProcessesWithStats
    , ProcessCombineStats (..)
    , isCombinableProcess
    , extractProcessBody
    )
where

import Data.Array (Array, assocs, bounds, elems, listArray, (!))
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T

import Zeno.Elaboration.IR.ClockGating (isClockGatedProcess, isRisingEdgeProcess)
import Zeno.Elaboration.IR.Core (Instr (..), MemIndex, ProcessG (..), ProcessState (..))

-- | Statistics collected during process combination pass.
data ProcessCombineStats = ProcessCombineStats
    { statsInitialProcesses :: !Int
    , statsCombinedProcesses :: !Int
    , statsMergedGroups :: !Int
    }
    deriving (Show, Eq)

-- | Check if a process is a single-wait loop process suitable for combination from an Instr array.
-- Returns (sensKey, wRelIndex, normalizedInstrs)
isCombinableProcessArray :: Array Int Instr -> Maybe ([MemIndex], Int, [Instr])
isCombinableProcessArray arr
    | len < 2 = Nothing
    | otherwise = case waits of
        [(wIdx, sigs)]
            | wIdx + 1 <= high
            , Jump loopOff <- arr ! (wIdx + 1)
            , (wIdx + 1) + loopOff == low
            , validInstrs low high wIdx arr ->
                let sensKey = IS.toList (IS.fromList sigs)
                    wRel = wIdx - low
                    normInsts = [arr ! (low + i) | i <- [0 .. len - 1]]
                 in Just (sensKey, wRel, normInsts)
        _ -> Nothing
    where
        (low, high) = bounds arr
        len = high - low + 1
        waits = [(i, sigs) | (i, Wait sigs Nothing) <- assocs arr]

        validInstrs l h w a = check l
            where
                check !i
                    | i > h = True
                    | i == w = check (i + 1)
                    | i == w + 1 = check (i + 1)
                    | i > w + 1 = case a ! i of
                        Jump off ->
                            let tgt = i + off
                             in tgt >= l && tgt <= h && check (i + 1)
                        _ -> False -- trailing instructions after loop jump must be bridge jumps
                    | otherwise = case a ! i of
                        Wait{} -> False
                        Halt -> False
                        Stop -> False
                        Jump off ->
                            let tgt = i + off
                             in tgt >= l && tgt <= h && check (i + 1)
                        JumpIf _ off ->
                            let tgt = i + off
                             in tgt >= l && tgt <= h && check (i + 1)
                        JumpIfNot _ off ->
                            let tgt = i + off
                             in tgt >= l && tgt <= h && check (i + 1)
                        _ -> check (i + 1)

-- | Check if a process is a single-wait loop process suitable for combination from an Instr list.
isCombinableProcess :: [Instr] -> Maybe ([MemIndex], [Instr])
isCombinableProcess insts =
    case isCombinableProcessArray (listArray (0, length insts - 1) insts) of
        Just (sensKey, wRel, is) -> Just (sensKey, take wRel is)
        Nothing -> Nothing

-- | Extract body instructions from a combinable process.
extractProcessBody :: [Instr] -> [Instr]
extractProcessBody insts
    | length insts >= 2 = take (length insts - 2) insts
    | otherwise = insts

-- | Combine processes with identical static sensitivity lists.
combineProcesses :: [ProcessG step frame] -> [ProcessG step frame]
combineProcesses procs = fst (combineProcessesWithStats procs)

-- | Combine processes with identical static sensitivity lists and return statistics.
combineProcessesWithStats :: [ProcessG step frame] -> ([ProcessG step frame], ProcessCombineStats)
combineProcessesWithStats procs =
    let initialCount = length procs

        isCompilerGeneratedConcurrent p = case reverse (procPath p) of
            [] -> False
            (l : _) ->
                T.isPrefixOf "assert_" l
                    || T.isPrefixOf "sig_assign" l
                    || T.isPrefixOf "cond_sig_assign" l
                    || T.isPrefixOf "select_sig_assign" l

        -- Categorize each process using direct array inspection
        categorize (combinables, others) p =
            if isClockGatedProcess p
                then (combinables, p : others)
                else case isCombinableProcessArray (procInsts p) of
                    Just (sensKey, wRel, insts)
                        | not (null sensKey) || isCompilerGeneratedConcurrent p ->
                            let !isRising = isRisingEdgeProcess p
                             in (((sensKey, isRising), (p, wRel, insts)) : combinables, others)
                    _ ->
                        (combinables, p : others)

        (combList, otherProcs) = foldl' categorize ([], []) procs

        -- Group combinable processes by sensitivity key preserving initial order
        groupedMap =
            foldl'
                (\m (k, v) -> Map.insertWith (++) k [v] m)
                Map.empty
                (reverse combList)

        chunksOf _ [] = []
        chunksOf n xs =
            let (h, t) = splitAt n xs
             in h : chunksOf n t

        -- Merge each group in bounded chunks of 30 to keep instruction streams cache-friendly
        mergeGroup (sensKey, isRising) members =
            concatMap (mergeSubGroup sensKey isRising) (chunksOf 30 members)

        mergeSubGroup _ _ [] = []
        mergeSubGroup sensKey isRising members@((firstProc, _, _) : _) =
            let m = length members
                lens = [length insts | (_, _, insts) <- members]
                bases = scanl (+) 0 lens
                basePairs = zip bases (drop 1 bases)

                transformMember k (base_k, base_next) (_p, wRel, insts) =
                    let isLast = (k == m - 1)
                        nInsts = length insts

                        transInstr i inst =
                            let pos = base_k + i
                             in if not isLast
                                    then
                                        if i == wRel || i == wRel + 1
                                            then Jump (base_next - pos)
                                            else case inst of
                                                Jump off ->
                                                    let tgt = i + off
                                                     in if tgt == wRel || tgt == wRel + 1
                                                            then Jump (base_next - pos)
                                                            else Jump off
                                                JumpIf r off ->
                                                    let tgt = i + off
                                                     in if tgt == wRel || tgt == wRel + 1
                                                            then JumpIf r (base_next - pos)
                                                            else JumpIf r off
                                                JumpIfNot r off ->
                                                    let tgt = i + off
                                                     in if tgt == wRel || tgt == wRel + 1
                                                            then JumpIfNot r (base_next - pos)
                                                            else JumpIfNot r off
                                                other -> other
                                    else
                                        if i == wRel
                                            then Wait sensKey Nothing
                                            else
                                                if i == wRel + 1
                                                    then Jump (-pos)
                                                    else inst
                     in zipWith transInstr [0 .. nInsts - 1] insts

                rawMerged = concat (zipWith3 transformMember [0 ..] basePairs members)
                mergedInsts = compactCombinedJumps rawMerged
                mergedProc =
                    firstProc
                        { procInsts = listArray (0, length mergedInsts - 1) mergedInsts
                        , procSteps = listArray (0, -1) []
                        , procBlocks = listArray (0, -1) []
                        , procBlockSteps = listArray (0, -1) []
                        , procPC = 0
                        , procPath =
                            if isRising
                                then "zeno:rising_edge" : procPath firstProc
                                else procPath firstProc
                        }
             in [mergedProc]

        mergedCombProcs =
            concatMap (uncurry mergeGroup) (Map.toList groupedMap)

        finalProcs = sortOn procID (mergedCombProcs ++ otherProcs)
        finalCount = length finalProcs
        mergedGroupCount =
            length (filter (\m -> length m > 1) (Map.elems groupedMap))

        stats =
            ProcessCombineStats
                { statsInitialProcesses = initialCount
                , statsCombinedProcesses = finalCount
                , statsMergedGroups = mergedGroupCount
                }
     in (finalProcs, stats)

-- | Thread jump-to-jump chains and drop redundant fallthrough @Jump 1@
-- instructions produced when combining process loops.
compactCombinedJumps :: [Instr] -> [Instr]
compactCombinedJumps [] = []
compactCombinedJumps raw
    | length finalInsts < length raw = compactCombinedJumps finalInsts
    | otherwise = finalInsts
    where
        !nOrig = length raw
        origMap = IM.fromList (zip [0 ..] raw)

        threadTarget :: Int -> Int -> Int
        threadTarget !fuel !idx
            | fuel <= 0 = idx
            | Just (Jump off) <- IM.lookup idx origMap =
                let !nxt = idx + off
                 in if nxt == idx then idx else threadTarget (fuel - 1) nxt
            | otherwise = idx

        keepIdx i = case IM.lookup i origMap of
            Just (Jump off) -> threadTarget 16 (i + off) /= i + 1
            _ -> True

        surviving = [(i, inst) | (i, inst) <- zip [0 ..] raw, keepIdx i]
        !nSurv = length surviving
        remappedPairs = zip [0 ..] surviving

        -- Forward table mapping every original PC [0..nOrig-1] to the next
        -- surviving PC, or nSurv if control falls past the end.
        oldToNew = buildForward nOrig nSurv remappedPairs
            where
                buildForward !origMax !endIdx = go 0
                    where
                        go !orig []
                            | orig >= origMax = IM.empty
                            | otherwise = IM.insert orig endIdx (go (orig + 1) [])
                        go !orig xs@((newIdx, (sIdx, _)) : rest)
                            | orig > sIdx = go orig rest
                            | orig == sIdx = IM.insert orig newIdx (go (orig + 1) rest)
                            | otherwise = IM.insert orig newIdx (go (orig + 1) xs)

        remapPC !origTgt
            | origTgt >= nOrig = nSurv
            | origTgt < 0 = 0
            | otherwise = IM.findWithDefault nSurv origTgt oldToNew

        remapInst newIdx origIdx inst = case inst of
            Jump off ->
                let !tgt = remapPC (threadTarget 16 (origIdx + off))
                 in Jump (tgt - newIdx)
            JumpIf c off ->
                let !tgt = remapPC (threadTarget 16 (origIdx + off))
                 in JumpIf c (tgt - newIdx)
            JumpIfNot c off ->
                let !tgt = remapPC (threadTarget 16 (origIdx + off))
                 in JumpIfNot c (tgt - newIdx)
            other -> other

        finalInsts = [remapInst newIdx origIdx inst | (newIdx, (origIdx, inst)) <- remappedPairs]
