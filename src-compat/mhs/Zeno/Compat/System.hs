-- |
-- Module      : Zeno.Compat.System
-- Description : Platform and process compatibility helpers (MicroHs implementation)
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- MicroHs-compatible shim for processor count queries.
module Zeno.Compat.System
    ( getNumProcessorsCompat
    )
where

-- | Conservative single-worker processor count for MicroHs.
getNumProcessorsCompat :: IO Int
getNumProcessorsCompat = return 1
