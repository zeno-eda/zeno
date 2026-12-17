{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Zeno.Execution.VM
-- Description : Virtual Machine implementation facade for the simulator
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module implements the virtual machine and execution loop for
-- simulating VHDL-AMS systems. It acts as the top-level facade, re-exporting
-- the modular execution engine, static step compiler, composite memory
-- operations, and signal resolution.
module Zeno.Execution.VM
    ( -- * Submodules (re-exported for full backward compatibility)
      module Zeno.Execution.Engine
    , module Zeno.Execution.LoweredDesign
    , module Zeno.Execution.AMS
    , module Zeno.Execution.StepCompiler
    , module Zeno.Execution.Composite
    , module Zeno.Execution.Resolution
    )
where

import Zeno.Execution.AMS
import Zeno.Execution.Composite
import Zeno.Execution.Engine
import Zeno.Execution.LoweredDesign
import Zeno.Execution.Resolution
import Zeno.Execution.StepCompiler
