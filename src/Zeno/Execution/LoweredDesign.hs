-- |
-- Module      : Zeno.Execution.LoweredDesign
-- Description : Haskell VM shell materialization from backend-neutral LoweredDesign
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Adapter layer translating backend-neutral 'Zeno.Lowering.Design' descriptors
-- into Haskell VM runtime structures ('Process', 'Subprogram', 'CombinatorialDAG')
-- while re-exporting 'Zeno.Lowering.Design' for execution modules.
module Zeno.Execution.LoweredDesign
    ( module Zeno.Lowering.Design
    , toVMProcess
    , toVMSubprogram
    , toVMCombDAG
    )
where

-- Standard Libraries
import Data.Array (listArray)

-- Zeno Modules
import Zeno.Execution.Types
    ( CombNode
    , CombNodeG (..)
    , CombinatorialDAG
    , CombinatorialDAGG (..)
    , Process
    , ProcessG (..)
    , ProcessState (..)
    , Subprogram
    , SubprogramG (..)
    , dummyCombStep
    , dummyStep
    )
import Zeno.Lowering.Design

-- | Materialize a Haskell VM 'Process' shell (with empty closure arrays) from 'LoweredProcess'.
toVMProcess :: LoweredProcess -> Process
toVMProcess lp =
    Process
        { procID = lpID lp
        , procPath = lpPath lp
        , procState = ProcRunning
        , procPC = 0
        , procInsts = lpInsts lp
        , procSteps = listArray (0, -1) []
        , procBlocks = lpBlocks lp
        , procBlockSteps = listArray (0, -1) []
        , procCallStack = []
        , procFrameBase = lpFrameBase lp
        , procNextDynMem = lpNextDynMem lp
        , procSubprog = lpSubprog lp
        , procSignalParams = lpSignalParams lp
        , procRegTypes = lpRegTypes lp
        , procRegWidths = lpRegWidths lp
        }

-- | Materialize a Haskell VM 'Subprogram' shell from 'LoweredSubprogram'.
toVMSubprogram :: LoweredSubprogram -> Subprogram
toVMSubprogram ls =
    Subprogram
        { subId = lsubId ls
        , subName = lsubName ls
        , subInsts = lsubInsts ls
        , subBlocks = lsubBlocks ls
        , subSteps = listArray (0, -1) []
        , subParamCount = length (lsubParamInfos ls)
        , subParamInfos = lsubParamInfos ls
        , subLocalCount = lsubLocalCount ls
        , subReturnIdx = lsubReturnIdx ls
        , subReturnCount = lsubReturnCount ls
        , subSpecText = lsubSpecText ls
        , subRenderedName = lsubRenderedName ls
        , subRegTypes = lsubRegTypes ls
        , subRegWidths = lsubRegWidths ls
        }

-- | Materialize a Haskell VM 'CombinatorialDAG' shell from 'LoweredCombDAG'.
toVMCombDAG :: LoweredCombDAG -> CombinatorialDAG
toVMCombDAG lcd =
    CombinatorialDAG
        { dagNodes = fmap toVMNode (lcdNodes lcd)
        , dagOrder = lcdOrder lcd
        , dagLevels = lcdLevels lcd
        , dagMaxLevel = lcdMaxLevel lcd
        , dagSignalDeps = lcdSignalDeps lcd
        , dagSignalDepsArray = lcdSignalDepsArray lcd
        , dagMaxSig = lcdMaxSig lcd
        , dagCyclicPids = lcdCyclicPids lcd
        }
    where
        toVMNode n =
            CombNode
                { nodeID = lcnID n
                , nodeProcID = lcnProcID n
                , nodeInputs = lcnInputs n
                , nodeTargets = lcnTargets n
                , nodeTarget = lcnTarget n
                , nodeLevel = lcnLevel n
                , nodeInstrs = lcnInstrs n
                , nodeIsTrigger = lcnIsTrigger n
                , nodeStep = dummyStep
                , nodeCombStep = dummyCombStep
                , nodeProcess = toVMProcess (lcnProcess n)
                }
