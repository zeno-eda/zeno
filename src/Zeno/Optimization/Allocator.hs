{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Optimization.Allocator
-- Description : Register allocation with explicit scope management
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module provides utilities for managing register indices during
-- VHDL-AMS elaboration, with clear separation between global and local scopes.
module Zeno.Optimization.Allocator
    ( -- * Allocation scope
      AllocScope (..)

      -- * Register allocator for SSA transformations
    , SSAAllocator
    , initSSAAllocator
    , allocSSAIndex

      -- * Index utilities
    , isGlobalIndex
    , isLocalIndex
    , localIndexCount
    )
where

import qualified Data.Map.Strict as Map

-- | Memory pool index alias
type MemIndex = Int

-- | Allocation scope for register indexing.
data AllocScope
    = -- | Global memory indices (signals, constants) - always >= 0
      GlobalScope
    | -- | Local/subprogram indices - negative during elaboration
      LocalScope
    deriving (Show, Eq, Ord)

-- | SSA allocator manages unique index generation for SSA form.
-- It starts from a base (typically after global indices) and allocates upward.
newtype SSAAllocator = SSAAllocator{ssaNext :: Int}
    deriving (Show, Eq)

-- | Initialize an SSA allocator starting after a given base.
initSSAAllocator :: Int -> SSAAllocator
initSSAAllocator base = SSAAllocator (max base 100000)

-- | Allocate a single SSA index.
allocSSAIndex :: SSAAllocator -> (MemIndex, SSAAllocator)
allocSSAIndex (SSAAllocator n) = (n, SSAAllocator (n + 1))

-- | Check if an index is global (non-negative).
isGlobalIndex :: MemIndex -> Bool
isGlobalIndex idx = idx >= 0

-- | Check if an index is local (negative, used in subprograms).
isLocalIndex :: MemIndex -> Bool
isLocalIndex idx = idx < 0

-- | Count how many local indices are in use.
-- Local indices are -1, -2, -3, ... so count = abs(firstLocalIndex)
localIndexCount :: [MemIndex] -> Int
localIndexCount = maximum . (0 :) . map (max 0 . negate) . filter isLocalIndex
