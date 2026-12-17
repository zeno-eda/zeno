{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Zeno.Execution.StepCompiler
-- Description : Facade re-exporting compiled Step/CombStep translation for processes and subprograms.
module Zeno.Execution.StepCompiler
    ( TypeTag (..)
    , RegTypeMap
    , RegWidthMap
    , PureSubprogEntry
    , PureSubprogMap
    , PureSubprogNameMap
    , inferTypes
    , inferRegMeta
    , CompiledSubprogs (..)
    , emptyCompiledSubprogs
    , lookupPureSubprog
    , isPureCompiledSubprog
    , compileSubprograms
    , compileSubprogramsFromAnalysis
    , compileSubprogramsFromAnalysisWithVecs
    , compileSteps
    , compileStepsWithMode
    , compileBlocksWithCS
    , compileCombSteps
    , compileCombStepsWithCS
    , combStepToStep
    , compileCombNode
    , compileCombDAG
    , compileCombDAGWithCS
    , translateProcess
    , translateProcessWithDrivers
    , translateProcessWithCS
    , translateSubprogram
    )
where

import Data.Array (elems, (!))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Zeno.Elaboration.IR
import Zeno.Execution.LoweredDesign
    ( LoweredSubprogram (..)
    , PureSubprogAnalysis (..)
    , analyzePureSubprograms
    , inferRegMeta
    , inferTypes
    , toVMSubprogram
    )
import Zeno.Execution.StepCompiler.Comb
import Zeno.Execution.StepCompiler.Process
import Zeno.Execution.StepCompiler.Target
import Zeno.Execution.Types
import Zeno.Lowering.Vector
    ( VecLayout
    , emptyVecLayout
    )

-- | Pre-compile all subprograms, identifying non-recursive pure subprograms
-- and allocating dedicated static frame bases in the MemoryPool so calls
-- execute directly via 'CombStep' with zero stack-frame or Process overhead.
compileSubprograms :: Int -> Map.Map T.Text (SubprogramG step) -> (Int, CompiledSubprogs)
compileSubprograms startMem subprogMap =
    let psa = analyzePureSubprograms startMem subprogMap
     in (psaNextMem psa, compileSubprogramsFromAnalysis psa)

-- | Compile Haskell VM 'Step' and 'CombStep' continuations from a pure 'PureSubprogAnalysis'.
compileSubprogramsFromAnalysis :: PureSubprogAnalysis -> CompiledSubprogs
compileSubprogramsFromAnalysis = compileSubprogramsFromAnalysisWithVecs emptyVecLayout

-- | Compile Haskell VM 'Step' and 'CombStep' continuations with lowered vector layout @vl@.
compileSubprogramsFromAnalysisWithVecs :: VecLayout -> PureSubprogAnalysis -> CompiledSubprogs
compileSubprogramsFromAnalysisWithVecs vl psa = finalCS
    where
        (pureById, pureByName) =
            foldl' compilePureEntry (IM.empty, Map.empty) (psaOrderedNames psa)

        compilePureEntry (!accId, !accName) rName
            | Just (lsub, fBase) <- Map.lookup rName (psaByName psa) =
                let sub = toVMSubprogram lsub
                    partialCS = CompiledSubprogs accId accName IM.empty Map.empty vl
                    instsList = elems (subInsts sub)
                    cSteps =
                        compileCombStepsWithCS
                            partialCS
                            IM.empty
                            (-1)
                            fBase
                            (subRegTypes sub)
                            (subInsts sub)
                    entryCS = if null instsList then dummyCombStep else cSteps ! 0
                    entry = (sub, fBase, entryCS)
                    accId' = case subId sub of
                        SubprogId sid | sid >= 0 -> IM.insert sid entry accId
                        _ -> accId
                    accName' =
                        Map.insert (subRenderedName sub) entry $
                            Map.insert (subName sub) entry accName
                 in (accId', accName')
            | otherwise = (accId, accName)

        pureByNameFull =
            foldl'
                ( \acc (k, s) ->
                    maybe
                        acc
                        (\entry -> Map.insert k entry acc)
                        (Map.lookup (lsubRenderedName s) pureByName)
                )
                pureByName
                (Map.toList (psaAllByName psa))

        -- Tie the knot for all subprograms (Step arrays) so recursive/stateful calls have O(1) access to subSteps
        finalCS =
            CompiledSubprogs
                { csPureById = pureById
                , csPureByName = pureByNameFull
                , csAllById = allById
                , csAllByName = allByName
                , csVecLayout = vl
                }
        compiledUnique =
            Map.map (translateSubprogramWithCS finalCS . toVMSubprogram) (psaAllUnique psa)
        allById =
            IM.fromList
                [(sid, s) | s <- Map.elems compiledUnique, let SubprogId sid = subId s, sid >= 0]
        allByName =
            Map.fromList
                ( [(subRenderedName s, s) | s <- Map.elems compiledUnique]
                    ++ [(subName s, s) | s <- Map.elems compiledUnique]
                    ++ [ (k, cs)
                       | (k, v) <- Map.toList (psaAllByName psa)
                       , Just cs <- [Map.lookup (lsubRenderedName v) compiledUnique]
                       ]
                )
