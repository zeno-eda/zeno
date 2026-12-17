-- |
-- Module      : Zeno.Elaboration.IR
-- Description : Stable IR boundary consumed by Execution and Backends
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Public IR facade exporting core instruction\/value types alongside
-- IR-level structural passes (CFG block lowering, clock-guard analysis,
-- and combinatorial DAG extraction) so execution engines and backends do not
-- depend on optimizer internals.
module Zeno.Elaboration.IR
    ( module Zeno.Elaboration.IR.Core

      -- * Clock Gating Analysis
    , ClockGuard (..)
    , ClockGatingInfo (..)
    , analyzeClockGuards
    , isClockGatedProcess
    , isRisingEdgeProcess
    , extractRisingEdge

      -- * Combinatorial DAG Extraction
    , buildCombinatorialDAG
    , buildCombinatorialDAGWithDrivers
    , buildCombinatorialDAGWithSubprogs
    , extractCombNode
    , extractCombNodeWith
    , isCombinatorialProcess
    , isCombinatorialProcessWith

      -- * Basic Block & CFG Lowering
    , lowerProcessBlocks
    , lowerSubprogramBlocks
    , lowerProcessBlockStarts
    , lowerProcessInstToBlock
    , lowerProcessToFSM
    , lowerSubprogramToFSM
    )
where

import Zeno.Elaboration.IR.ClockGating
    ( ClockGatingInfo (..)
    , ClockGuard (..)
    , analyzeClockGuards
    , extractRisingEdge
    , isClockGatedProcess
    , isRisingEdgeProcess
    )
import Zeno.Elaboration.IR.CombinatorialDAG
    ( buildCombinatorialDAG
    , buildCombinatorialDAGWithDrivers
    , buildCombinatorialDAGWithSubprogs
    , extractCombNode
    , extractCombNodeWith
    , isCombinatorialProcess
    , isCombinatorialProcessWith
    )
import Zeno.Elaboration.IR.Core
import Zeno.Elaboration.IR.FSMLowering
    ( lowerProcessBlockStarts
    , lowerProcessBlocks
    , lowerProcessInstToBlock
    , lowerProcessToFSM
    , lowerSubprogramBlocks
    , lowerSubprogramToFSM
    )
