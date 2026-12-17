-- |
-- Module      : Zeno.Compat.System
-- Description : Platform and process compatibility helpers (GHC implementation)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Exposes GHC implementation of processor count queries for cross-compiler support.
module Zeno.Compat.System
    ( getNumProcessorsCompat
    )
where

import qualified GHC.Conc (getNumProcessors)

-- | Query the number of available host processors.
getNumProcessorsCompat :: IO Int
getNumProcessorsCompat = GHC.Conc.getNumProcessors
