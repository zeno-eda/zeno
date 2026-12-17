{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Semantic.Env
-- Description : Environment and monad definitions for semantic analysis
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the analysis monad, environment state, and error handling
-- combinators for semantic analysis of VHDL-AMS ASTs.
module Zeno.Semantic.Env
    ( -- * Error Types
      AnalyzeError (..)

      -- * Context Kinds
    , ContextKind (..)
    , SubprogKind (..)

      -- * Environment & Monad
    , AnalyzerEnv (..)
    , Analyzer

      -- * Resolution & Error Combinators
    , recordExprResolution
    , throwError
    , atSpan
    , inContext
    , inPassiveEntity
    , inSubprogram
    , inProcess
    , inLoop
    , withEnclosingLabel
    , speculate
    , concatMapM
    )
where

import Control.Monad.Except (MonadError (catchError))
import Control.Monad.Reader (ReaderT, asks, local)
import Control.Monad.State (StateT, get, modify', put)
import Control.Monad.Trans (lift)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable (mapM)
import Prelude hiding (mapM, mapM_)

import Zeno.Frontend.AST (Ident, SrcSpan)
import Zeno.Semantic.SymbolTable (SymbolTable (..))
import Zeno.Semantic.Types (ResolutionMap, ResolvedBinding, VType)

-- | Informative error with source location.
data AnalyzeError = AnalyzeError
    { errSpan :: !(Maybe SrcSpan)
      -- ^ Optional source span where the error occurred
    , errMessage :: String
      -- ^ Error message description
    }
    deriving (Show, Eq)

-- | Context kinds for VHDL scoping and constructs.
data ContextKind
    = -- | Architecture context
      CtxArchitecture
    | -- | Entity declaration context
      CtxEntity
    | -- | Package declaration context
      CtxPackage
    | -- | Package body context
      CtxPackageBody
    | -- | Process statement context
      CtxProcess
    | -- | Procedure subprogram context
      CtxProcedure
    | -- | Function subprogram context
      CtxFunction
    deriving (Show, Eq)

-- | Kind of subprogram for context checking.
data SubprogKind
    = SubprogProcedure
    | SubprogFunction !VType
    deriving (Show, Eq)

-- | Environment context for semantic analysis.
data AnalyzerEnv = AnalyzerEnv
    { envSpan :: !(Maybe SrcSpan)
      -- ^ Current source span being analyzed
    , envContext :: !ContextKind
      -- ^ Current VHDL context
    , envSubprog :: !(Maybe SubprogKind)
      -- ^ Current subprogram kind (if inside subprogram)
    , envPassiveEntity :: !Bool
      -- ^ True if inside entity statement part (passive statements only)
    , envHasSensitivity :: !Bool
      -- ^ True if current process has a sensitivity list
    , envLoopLabels :: ![Ident]
      -- ^ Stack of enclosing loop labels
    , envLoopDepth :: !Int
      -- ^ Nesting depth of loops
    , envEnclosingLabels :: !(Set Ident)
      -- ^ Enclosing block/generate/unit labels (lowercased)
    }

-- | Analyzer stack: Tracks current Span and Context (Reader), SymbolTable
-- (State), and Errors (Either).
type Analyzer a =
    ReaderT AnalyzerEnv (StateT SymbolTable (Either AnalyzeError)) a

-- | Record resolution for an expression ID in the symbol table.
recordExprResolution :: Int -> VType -> ResolvedBinding -> Analyzer ()
recordExprResolution exprId ty binding =
    modify' $ \st ->
        st{stResolutions = Map.insert exprId (ty, binding) (stResolutions st)}

-- | Report a semantic error with the current source location.
throwError :: String -> Analyzer a
throwError msg = do
    sp <- asks envSpan
    lift (lift (Left (AnalyzeError sp msg)))

-- | Run a sub-analysis with a specific source location.
atSpan :: SrcSpan -> Analyzer a -> Analyzer a
atSpan sp = local (\e -> e{envSpan = Just sp})

-- | Run a sub-analysis in a specific VHDL context.
inContext :: ContextKind -> Analyzer a -> Analyzer a
inContext ctx = local (\e -> e{envContext = ctx})

-- | Run a sub-analysis inside an entity statement part (passive statements only).
inPassiveEntity :: Analyzer a -> Analyzer a
inPassiveEntity = local (\e -> e{envContext = CtxEntity, envPassiveEntity = True})

-- | Run analysis inside a subprogram.
inSubprogram :: SubprogKind -> Analyzer a -> Analyzer a
inSubprogram spKind =
    local
        ( \e ->
            e
                { envSubprog = Just spKind
                , envLoopLabels = []
                , envLoopDepth = 0
                }
        )

-- | Run analysis inside a process.
inProcess :: Bool -> Analyzer a -> Analyzer a
inProcess hasSens =
    local
        ( \e ->
            e
                { envContext = CtxProcess
                , envHasSensitivity = hasSens
                , envSubprog = Nothing
                , envLoopLabels = []
                , envLoopDepth = 0
                }
        )

-- | Run analysis inside a loop.
inLoop :: Maybe Ident -> Analyzer a -> Analyzer a
inLoop mLbl =
    local
        ( \e ->
            e
                { envLoopDepth = envLoopDepth e + 1
                , envLoopLabels = case mLbl of
                    Just lbl -> lbl : envLoopLabels e
                    Nothing -> envLoopLabels e
                }
        )

-- | Record an enclosing block or generate label while analyzing its interior.
withEnclosingLabel :: Maybe Ident -> Analyzer a -> Analyzer a
withEnclosingLabel Nothing action = action
withEnclosingLabel (Just lbl) action =
    local (\e -> e{envEnclosingLabels = Set.insert (T.toLower lbl) (envEnclosingLabels e)}) action

-- | Speculatively run an action, rolling back the symbol table on error.
speculate :: Analyzer a -> Analyzer (Either AnalyzeError a)
speculate action = do
    st <- get
    res <- (Right <$> action) `catchError` (return . Left)
    put st
    return res

-- | Monadic concatMap helper.
concatMapM :: Monad m => (a -> m [b]) -> [a] -> m [b]
concatMapM f xs = concat <$> mapM f xs
