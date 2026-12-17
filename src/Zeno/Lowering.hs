-- |
-- Module      : Zeno.Lowering
-- Description : Stage 4 facade (backend-neutral IR lowering & vectorization)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Public Stage 4 API converting an 'ElaboratedDesign' into a pure,
-- closure-free 'LoweredDesign' consumed symmetrically by execution engines
-- and code-generating backends.
module Zeno.Lowering
    ( module Zeno.Lowering.Design
    , module Zeno.Lowering.Vector
    )
where

import Zeno.Lowering.Design
import Zeno.Lowering.Vector
