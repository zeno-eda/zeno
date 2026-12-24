{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeSynonymInstances #-}

-- |
-- Module      : Zeno.Elaboration.Types
-- Description : Common types and monadic interface for elaboration
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- This module defines the read-only environments, mutable states, and
-- elaborator monads, along with typeclass interfaces used during VHDL-AMS elaboration.
module Zeno.Elaboration.Types
    ( -- * Domain Type Aliases
      GlobalObjInfo
    , PortAliasMap
    , PortProxyResult
    , ProjectedSignalInfo (..)
    , SignalDriverMap
    , FileInfoMap
    , DerivativeCanonicalMap
    , PotentialMap
    , ContributionMap

      -- * Resolved Subprograms and Instances
    , ResolvedSubprogDef (..)
    , PkgInstance (..)
    , StaticControl (..)
    , SignalStructure (..)
    , BranchInfo (..)
    , NatureDescriptor (..)
    , StepLimitDesc (..)
    , SlewDesc (..)
    , RampDesc (..)
    , ZtfDescriptor (..)
    , AcSourceDesc (..)
    , ToRealDouble (..)
    , ToTimeFs (..)
    , FormalKind (..)
    , InstanceKey (..)
    , SubprogCacheKey (..)
    , SubprogResolveKey (..)
    , renderSubprogName

      -- * Elaboration Monad & Environments
    , ElabEnv (..)
    , ElabState (..)
    , NameEnvState (..)
    , UnitEnvState (..)
    , ProtectedLocalEnv (..)
    , ProtectedEnvState (..)
    , IrState (..)
    , CacheState (..)
    , ElabM
    , MonadElaborate (..)

      -- * State Accessors (backward-compatible field projections)
    , esEnv
    , esAliases
    , esStaticEnv
    , esTypeEnv
    , esSubprogEnv
    , esSubprogDefs
    , esObjTypes
    , esSubtypes
    , esGlobalEnv
    , esGlobalIndex
    , esAttributes
    , esPkgInsts
    , esMergedAllPkgs
    , esEntities
    , esPackages
    , esPackageBodies
    , esArchs
    , esConfigs
    , esContexts
    , esEntityCtxItems
    , esArchCtxItems
    , esCompConfigs
    , esUnitFilePaths
    , esPkgFilePaths
    , esProtectedBodies
    , esProtectedSubprogs
    , esProtectedInstances
    , esProtectedEnvs
    , esNextMem
    , esNextProc
    , esInstrs
    , esProcesses
    , esNextLocalMem
    , esDrivers
    , esQuantities
    , esNatures
    , esBranches
    , esDAEs
    , esBranchDAEs
    , esNodePotentials
    , esNodeContribs
    , esLimits
    , esSlewDescs
    , esRampDescs
    , esZtfDescs
    , esAcSources
    , esDotCanonical
    , esDomainReg
    , esFreqReg
    , esRefTerminals
    , esSignalStructure
    , esProjectedValues
    , esProjectedFlagSlots
    , esProjectedElements
    , esInitialValues
    , esRegTypes
    , esRegWidths
    , esSubprogIR
    , esExpectedType
    , esExprTypeCache
    , esResolutionsMap
    , esStaticControl
    , esReturnIdx
    , esReturnType
    , esFileInfos
    , esTraceMap
    , esTracePaths
    , esTraceCfg
    , esResolutions
    , esTerminals
    , esSubprogResolveCache
    , esInferTypeCache
    , esNextSubprogId
    , setEsNextSubprogId

      -- * State Modifiers (sub-record scoped updates)
    , overNameEnv
    , overUnitEnv
    , overProtectedEnv
    , overIrState
    , overCacheState
    , nameEnvOf
    , unitEnvOf
    , protectedEnvOf
    , irStateOf
    , cacheStateOf
    , insertGlobalObj
    , withExpectedType
    , withScopedNameEnv

      -- * State Field Setters (single-field updates)
    , setEsEnv
    , setEsAliases
    , setEsStaticEnv
    , setEsTypeEnv
    , setEsSubprogEnv
    , setEsSubprogDefs
    , setEsObjTypes
    , setEsSubtypes
    , setEsGlobalEnv
    , setEsAttributes
    , setEsPkgInsts
    , setEsMergedAllPkgs
    , setEsEntities
    , setEsPackages
    , setEsPackageBodies
    , setEsArchs
    , setEsConfigs
    , setEsContexts
    , setEsCompConfigs
    , setEsUnitFilePaths
    , setEsProtectedBodies
    , setEsProtectedSubprogs
    , setEsProtectedInstances
    , setEsProtectedEnvs
    , setEsNextMem
    , setEsNextProc
    , setEsInstrs
    , setEsProcesses
    , setEsNextLocalMem
    , setEsDrivers
    , setEsQuantities
    , setEsNatures
    , setEsBranches
    , setEsDAEs
    , setEsBranchDAEs
    , setEsNodePotentials
    , setEsNodeContribs
    , setEsLimits
    , setEsSlewDescs
    , setEsRampDescs
    , setEsZtfDescs
    , setEsAcSources
    , setEsDotCanonical
    , setEsDomainReg
    , setEsFreqReg
    , setEsRefTerminals
    , setEsSignalStructure
    , setEsProjectedValues
    , setEsProjectedFlagSlots
    , setEsProjectedElements
    , setEsInitialValues
    , setEsSubprogIR
    , setEsExpectedType
    , setEsExprTypeCache
    , setEsResolutionsMap
    , setEsStaticControl
    , setEsReturnIdx
    , setEsReturnType
    , setEsFileInfos
    , setEsTraceMap
    , setEsTracePaths
    , setEsTraceCfg
    , setEsResolutions
    , setEsTerminals
    , setEsSubprogResolveCache
    , setEsInferTypeCache

      -- * Runner and State Actions
    , runElabM
    , allocMem
    , allocMemN
    , recordRegMeta
    , slotOffset
    , emit
    , emitConst
    , gatherInstrs
    , emptyEnv
    , emptyState
    )
where

-- Standard Libraries
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadReader (..))
import Control.Monad.State.Strict (MonadState (..), gets, modify')
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
-- Zeno Modules
-- External Libraries
import qualified Data.Text as T

import Zeno.Elaboration.IR
    ( AcSourceDesc (..)
    , BranchInfo (..)
    , ContributionMap
    , DerivativeCanonicalMap
    , ElabAMSData (..)
    , ElaboratedDesign (..)
    , FileInfoMap
    , ForeignTarget
    , HierarchicalName
    , IRProcess
    , IRSubprogram
    , Instr (LoadConst)
    , MemIndex
    , PotentialMap
    , ProcessID
    , RampDesc (..)
    , RegTypeMap
    , RegWidthMap
    , SignalDriverMap
    , SlewDesc (..)
    , StepLimitDesc (..)
    , Time
    , TraceConfig (..)
    , TraceMap
    , Value (..)
    , ZtfDescriptor (..)
    )
import Zeno.Elaboration.Intrinsics
    ( vtypeStaticWidth
    , vtypeToTypeTag
    )
import qualified Zeno.Frontend.AST as AST
import qualified Zeno.Semantic.RAST as RAST
import qualified Zeno.Semantic.Types as ST

-- | Global object metadata: memory index, semantic type, and object class.
type GlobalObjInfo = (MemIndex, ST.VType, AST.ObjectClass)

-- | Map from port/generic formal identifier to its bound memory index and resolved type.
type PortAliasMap = Map.Map AST.Ident (MemIndex, ST.VType)

-- | Result of creating a port proxy: alias map and generated concurrent copy-in/copy-out statements.
type PortProxyResult = (PortAliasMap, [AST.Located RAST.RConcStmt])

-- | Projected waveform metadata for sequential composite signal writes.
data ProjectedSignalInfo = ProjectedSignalInfo
    { psiTarget :: !MemIndex
      -- ^ Driver or signal register receiving the coalesced assignment.
    , psiHolder :: !MemIndex
      -- ^ Holder register staging intermediate whole/partial writes.
    , psiDelay :: !Time
      -- ^ Waveform delay in femtoseconds.
    , psiWrittenFlag :: !MemIndex
      -- ^ Boolean register tracking whether @psiHolder@ was written this cycle.
    }
    deriving (Show, Eq)

-- | A resolved subprogram definition, containing its formal specs, type specs,
-- declarations, and statements.
data ResolvedSubprogDef = ResolvedSubprogDef
    { rsdSpec :: !AST.SubprogSpec
      -- ^ The subprogram spec.
    , rsdFormals :: ![(AST.Ident, ST.VType, Maybe AST.Expr)]
      -- ^ Formal parameters mapped to names, types, and optional defaults.
    , rsdRetType :: !(Maybe ST.VType)
      -- ^ Expected return type of the subprogram, if any.
    , rsdRDecls :: ![AST.Located RAST.RDecl]
      -- ^ Resolved local declarations in the subprogram body.
    , rsdRStmts :: ![AST.Located RAST.RSeqStmt]
      -- ^ Resolved statements of the subprogram body.
    , rsdForeign :: !(Maybe ForeignTarget)
      -- ^ Optional foreign ABI binding attached via @attribute foreign@.
    , rsdPackage :: !(Maybe AST.Ident)
      -- ^ Lowercase defining package name, if declared in a package.
    }
    deriving (Show, Eq, Ord)

-- | Represents an elaborated instance of a package.
data PkgInstance = PkgInstance
    { piStaticEnv :: !(Map.Map AST.Ident Value)
      -- ^ Static value environment for package generics.
    , piTypeEnv :: !(Map.Map AST.Ident ST.VType)
      -- ^ Map of type names to their semantic types.
    , piSubprogDefs :: !(Map.Map AST.Ident [ResolvedSubprogDef])
      -- ^ Map of subprograms defined within the package.
    , piObjTypes :: !(Map.Map AST.Ident ST.VType)
      -- ^ Types of variables, constants, or signals defined in the package.
    , piEnv :: !(Map.Map AST.Ident MemIndex)
      -- ^ Mapping of variables/signals to memory indices.
    }
    deriving (Show)

-- | Represents compile-time control flow directives (return, next, exit).
data StaticControl
    = -- | A static return value.
      SReturn !Value
    | -- | A static next statement target.
      SNext !(Maybe AST.Ident)
    | -- | A static exit statement target.
      SExit !(Maybe AST.Ident)
    deriving (Show, Eq)

-- | Structure of VHDL-AMS composite signals.
data SignalStructure
    = -- | A scalar signal index.
      SScalar !MemIndex
    | -- | An array of signal structures.
      SArray ![SignalStructure]
    | -- | A record of signal structures.
      SRecord !(Map.Map Text SignalStructure)
    deriving (Show, Eq)

-- | Sub-record grouping: simple name to memory index environment and aliases.
data NameEnvState = NameEnvState
    { neEnv :: !(Map.Map AST.Ident MemIndex)
      -- ^ Simple name to memory index environment.
    , neAliases :: !(Map.Map AST.Ident AST.Name)
      -- ^ Alias mappings from declared names to resolved names.
    , neStaticEnv :: !(Map.Map AST.Ident Value)
      -- ^ Static constants (generics, loop variables).
    , neTypeEnv :: !(Map.Map AST.Ident ST.VType)
      -- ^ Formal type generics.
    , neSubprogEnv :: !(Map.Map AST.Ident AST.Ident)
      -- ^ Formal subprogram generic mappings.
    , neSubprogDefs :: !(Map.Map AST.Ident [ResolvedSubprogDef])
      -- ^ Resolved subprogram definitions (supporting overloading).
    , neObjTypes :: !(Map.Map AST.Ident ST.VType)
      -- ^ Variable, signal, and constant types.
    , neSubtypes :: !(Map.Map AST.Ident AST.Ident)
      -- ^ Mapping from subtype name to its parent base type name.
    , neGlobalEnv :: !(Map.Map HierarchicalName GlobalObjInfo)
      -- ^ Global hierarchical namespace map.
    , neGlobalIndex :: !(IM.IntMap (HierarchicalName, AST.ObjectClass))
      -- ^ Reverse index from global memory index to @(smallestPath, objectClass)@.
    , neAttributes :: !(Map.Map (HierarchicalName, AST.Ident) Value)
      -- ^ User-defined attributes.
    }
    deriving (Show)

-- | Sub-record grouping: declared unit environments (packages, entities, configs).
data UnitEnvState = UnitEnvState
    { uePkgInsts :: !(Map.Map AST.Ident PkgInstance)
      -- ^ Instantiated packages.
    , ueMergedAllPkgs :: !(Maybe PkgInstance)
      -- ^ Cached left-to-right merged @\"all\"@ view of 'uePkgInsts' (invalidated on 'setEsPkgInsts').
    , ueEntities :: !(Map.Map AST.Ident (AST.Located RAST.RDesignUnit))
      -- ^ Declared entity units.
    , uePackages :: !(Map.Map AST.Ident (AST.Located RAST.RDesignUnit))
      -- ^ Declared package units.
    , uePackageBodies :: !(Map.Map AST.Ident [AST.Located RAST.RDecl])
      -- ^ Package body declarations.
    , ueArchs :: !(Map.Map AST.Ident [AST.Located RAST.RDesignUnit])
      -- ^ Architecture bodies mapped by entity.
    , ueConfigs :: !(Map.Map AST.Ident (AST.Located RAST.RDesignUnit))
      -- ^ Configuration declarations.
    , ueContexts :: !(Map.Map AST.Ident [AST.Located AST.ContextItem])
      -- ^ Context declarations.
    , ueEntityCtxItems :: !(Map.Map AST.Ident [AST.Located AST.ContextItem])
      -- ^ Context items (library/use/context) immediately preceding each entity.
    , ueArchCtxItems :: !(Map.Map (AST.Ident, AST.Ident) [AST.Located AST.ContextItem])
      -- ^ Context items immediately preceding each @(entity, arch)@ body.
    , ueCompConfigs :: !(Map.Map AST.Ident (AST.InstUnit, [RAST.RAssocElem], [RAST.RAssocElem]))
      -- ^ Component configurations.
    , ueUnitFilePaths :: !(Map.Map AST.SrcSpan FilePath)
      -- ^ Design unit source file mapping.
    , uePkgFilePaths :: !(Map.Map AST.Ident FilePath)
      -- ^ Lowercase package name to defining source file mapping.
    }
    deriving (Show)

-- | Local non-variable declarations captured from a protected type body.
data ProtectedLocalEnv = ProtectedLocalEnv
    { pleTypeEnv :: !(Map.Map AST.Ident ST.VType)
      -- ^ Types and subtypes declared in the protected body.
    , pleStaticEnv :: !(Map.Map AST.Ident Value)
      -- ^ Static constants and enum literals declared in the protected body.
    , pleObjTypes :: !(Map.Map AST.Ident ST.VType)
      -- ^ Object and enum-literal types declared in the protected body.
    , pleSubtypes :: !(Map.Map AST.Ident AST.Ident)
      -- ^ Subtype-to-base-type mappings declared in the protected body.
    , pleSubprogEnv :: !(Map.Map AST.Ident AST.Ident)
      -- ^ Subprogram aliases declared in the protected body.
    , pleAliases :: !(Map.Map AST.Ident AST.Name)
      -- ^ Object aliases declared in the protected body.
    }
    deriving (Show)

-- | Sub-record grouping: protected type state.
data ProtectedEnvState = ProtectedEnvState
    { peProtectedBodies :: !(Map.Map AST.Ident [AST.Located AST.Decl])
      -- ^ Protected type bodies.
    , peProtectedSubprogs :: !(Map.Map AST.Ident (Map.Map AST.Ident [ResolvedSubprogDef]))
      -- ^ Protected subprograms.
    , peProtectedInstances :: !(Map.Map InstanceKey (Map.Map Text (MemIndex, ST.VType)))
      -- ^ Protected object instances.
    , peProtectedEnvs :: !(Map.Map AST.Ident ProtectedLocalEnv)
      -- ^ Local non-variable declaration environments captured per protected body.
    }
    deriving (Show)

-- | Sub-record grouping: IR generation state (instructions, memory indices, drivers).
data IrState = IrState
    { irNextMem :: !MemIndex
      -- ^ Next available global memory index.
    , irNextProc :: !ProcessID
      -- ^ Next available process ID.
    , irInstrs :: ![Instr]
      -- ^ Instructions generated for the current process.
    , irProcesses :: ![IRProcess]
      -- ^ List of elaborated processes.
    , irNextLocalMem :: !MemIndex
      -- ^ Next available local memory index.
    , irDrivers :: !SignalDriverMap
      -- ^ Map of driver indices.
    , irQuantities :: ![HierarchicalName]
      -- ^ All declared quantities.
    , irNatures :: !(Map.Map AST.Ident NatureDescriptor)
      -- ^ Nature declarations.
    , irBranches :: ![BranchInfo]
      -- ^ Branches.
    , irDAEs :: ![[Instr]]
      -- ^ DAE equations.
    , irBranchDAEs :: ![[Instr]]
      -- ^ Synthesized conservative KVL/KCL/LTF equations.
    , irNodePotentials :: !PotentialMap
      -- ^ Canonical terminal node potential registers.
    , irNodeContribs :: !ContributionMap
      -- ^ Terminal through-sum registers for 'contribution.
    , irLimits :: ![StepLimitDesc]
      -- ^ Step limit descriptors.
    , irSlewDescs :: ![SlewDesc]
      -- ^ Slew descriptors.
    , irRampDescs :: ![RampDesc]
      -- ^ Signal ramp descriptors.
    , irZtfDescs :: ![ZtfDescriptor]
      -- ^ Discrete Z-transform filter descriptors.
    , irAcSources :: ![AcSourceDesc]
      -- ^ Small-signal AC source descriptors.
    , irDotCanonical :: !DerivativeCanonicalMap
      -- ^ Canonical derivative register map (qIdx -> dotReg).
    , irDomainReg :: !MemIndex
      -- ^ Global register for predefined 'domain' signal (-1 if unused).
    , irFreqReg :: !MemIndex
      -- ^ Global register for predefined 'frequency' function (-1 if unused).
    , irRefTerminals :: ![AST.Ident]
      -- ^ Reference terminal identifiers.
    , irSignalStructure :: !(Map.Map MemIndex SignalStructure)
      -- ^ Signal structure.
    , irProjectedValues :: !(Map.Map MemIndex ProjectedSignalInfo)
      -- ^ Projected values.
    , irProjectedFlagSlots :: ![MemIndex]
      -- ^ Boolean written-flag registers allocated for projected holders in the current scope.
    , irProjectedElements :: !(Map.Map (MemIndex, Either Int AST.Expr) MemIndex)
      -- ^ Projected array elements: (arrIdx, elemKey) -> elemValIdx.
    , irInitialValues :: !(Map.Map MemIndex Value)
      -- ^ Initial value mappings.
    , irRegTypes :: !RegTypeMap
      -- ^ Declared/inferred static type tags per register.
    , irRegWidths :: !RegWidthMap
      -- ^ Declared/inferred static bit widths per register.
    }
    deriving (Show)

-- | Sub-record grouping: caches and transient elaboration context.
data CacheState = CacheState
    { csSubprogIR :: !(Map.Map SubprogCacheKey IRSubprogram)
      -- ^ Compiled subprogram IR database, keyed by structural cache key.
    , csNextSubprogId :: !Int
      -- ^ Next unique sequential subprogram ID.
    , csExpectedType :: !(Maybe ST.VType)
      -- ^ Expected type context.
    , csExprTypeCache :: !(Map.Map (RAST.RExpr, Maybe ST.VType) ST.VType)
      -- ^ Expression type cache.
    , csResolutionsMap :: !ST.ResolutionMap
      -- ^ Type resolutions map.
    , csStaticControl :: !(Maybe StaticControl)
      -- ^ Static function flow control.
    , csReturnIdx :: !(Maybe MemIndex)
      -- ^ Return memory index for the current function.
    , csReturnType :: !(Maybe ST.VType)
      -- ^ Return type for the current function.
    , csFileInfos :: !FileInfoMap
      -- ^ File descriptor environments.
    , csTraceMap :: !TraceMap
      -- ^ Populated trace map.
    , csTracePaths :: !(Set.Set HierarchicalName)
      -- ^ Deduplication set of lowercased trace paths in 'csTraceMap'.
    , csTraceCfg :: !TraceConfig
      -- ^ Trace configuration.
    , csResolutions :: !(Map.Map MemIndex AST.Ident)
      -- ^ Map of signal resolution function names.
    , csTerminals :: !(Map.Map HierarchicalName HierarchicalName)
      -- ^ Union-Find DSU for terminals.
    , csSubprogResolveCache :: !(Map.Map SubprogResolveKey ResolvedSubprogDef)
      -- ^ Cache for resolved subprogram definitions, keyed by
      --   'SubprogResolveKey'. This prevents redundant overload resolution
      --   when the same subprogram is resolved speculatively (in 'EBinary'/'EUnary')
      --   and then again during actual elaboration (in 'EFuncCall').
    , csInferTypeCache :: !(Map.Map RAST.RExpr [ST.VType])
      -- ^ Expression type inference cache, keyed by 'AST.Expr' alone (no
      --   expected-type component).  This cache is populated by
      --   'inferExprType' and used by 'checkOneCandidate' to avoid
      --   per-candidate cache fragmentation in 'esExprTypeCache'.
      --   Because the key is just 'Expr', all candidates of an outer
      --   overloaded call share a single cache entry for each actual
      --   expression, yielding O(D × M) instead of O(M^D) overload
      --   resolution on nested calls like f(g(h(x))).
    }
    deriving (Show)

-- | Nature definition specifying across and through type identifiers.
data NatureDescriptor = NatureDescriptor
    { ndAcrossType :: !AST.Ident
      -- ^ Across type identifier.
    , ndThroughType :: !AST.Ident
      -- ^ Through type identifier.
    }
    deriving (Show, Eq)

-- | Typeclass for types convertible to a real-valued 'Double' representation.
class ToRealDouble a where
    toRealDouble :: a -> Maybe Double

instance ToRealDouble Value where
    toRealDouble (VReal d) = Just d
    toRealDouble (VInt i) = Just (fromIntegral i)
    toRealDouble (VTime t) = Just (fromIntegral t * 1.0e-15)
    toRealDouble _ = Nothing

instance ToRealDouble AST.Expr where
    toRealDouble (AST.ELit (AST.LFloat d _)) = Just d
    toRealDouble (AST.ELit (AST.LInt i _)) = Just (fromIntegral i)
    toRealDouble (AST.EAnnotated _ inner) = toRealDouble inner
    toRealDouble _ = Nothing

instance ToRealDouble Double where
    toRealDouble = Just

instance ToRealDouble Int where
    toRealDouble = Just . fromIntegral

instance ToRealDouble Integer where
    toRealDouble = Just . fromIntegral

-- | Typeclass for types convertible to femtosecond simulation 'Time'.
class ToTimeFs a where
    toTimeFs :: a -> Maybe Time

instance ToTimeFs Value where
    toTimeFs (VTime fs) = Just fs
    toTimeFs (VReal sec) = Just (round (sec * 1.0e15))
    toTimeFs (VInt i) = Just (fromIntegral i)
    toTimeFs _ = Nothing

instance ToTimeFs AST.Expr where
    toTimeFs (AST.ELit (AST.LFloat d _)) = Just (round (d * 1.0e15))
    toTimeFs (AST.ELit (AST.LInt i _)) = Just (fromIntegral i)
    toTimeFs (AST.EAnnotated _ inner) = toTimeFs inner
    toTimeFs _ = Nothing

-- | Classification of formal generic parameters.
data FormalKind
    = -- | Object generic parameter.
      FormalObj !AST.Ident !(Either AST.SubtypeInd ST.VType) !(Maybe AST.Mode) !(Maybe AST.Expr)
    | -- | Type generic parameter.
      FormalType !AST.Ident
    | -- | Subprogram generic parameter.
      FormalSubprog !AST.Ident !AST.SubprogSpec
    | -- | Package generic parameter.
      FormalPkg !AST.Ident !AST.Name ![AST.AssocElem]
    deriving (Show, Eq)

-- | Unique identifier key for an object instance.
data InstanceKey
    = -- | Base memory index.
      InstIdx !MemIndex
    | -- | Field projection.
      InstField !InstanceKey !Text
    | -- | Array index projection.
      InstIndex !InstanceKey !Int
    deriving (Show, Eq, Ord)

-- | Structural cache key for compiled subprograms.
--
-- This replaces the previous fragile `show`-based `Text` key. The cache
-- lookup in `esSubprogIR` uses `Eq`/`Ord` (structural comparison) instead
-- of string comparison, making it robust against `Show` instance changes
-- and avoiding `show`-ing complex types on every cache lookup.
--
-- A `Text` name is still derived via `renderSubprogName` for use in `Call`
-- instructions and `Subprogram.subName`, but this is only done on cache
-- misses, not on every call.
data SubprogCacheKey = SubprogCacheKey
    { ckSpec :: !AST.SubprogSpec
      -- ^ Resolved subprogram specification.
    , ckActualTypes :: ![ST.VType]
      -- ^ Resolved types of the actual arguments.
    , ckGenericsMap :: !(Map.Map AST.Ident Value)
      -- ^ Static generic association values.
    , ckExpectedType :: !(Maybe ST.VType)
      -- ^ Expected return type (only relevant for functions).
    , ckProtectedCtx :: !(Maybe (AST.Ident, [MemIndex]))
      -- ^ Active protected-type instance context @(lowerTypeName, varSlots)@
      -- when compiling a sibling method of a protected type.
    , ckPkgCtx :: !(Maybe AST.Ident)
      -- ^ Active package instance context isolating subprograms from
      -- distinct instantiations of the same generic package.
    }
    deriving (Show, Eq, Ord)

-- | Cache key for resolved subprogram definitions.
--
-- This cache stores the result of 'resolveSubprogImpl' so that the speculative
-- overload check in 'EBinary'/'EUnary' (Expr.hs) and the real elaboration in
-- 'EFuncCall' (Expr.hs) can share a single overload-resolution pass instead
-- of running 'checkAllCandidates' twice.
--
-- The key captures all inputs that affect overload selection: the package
-- prefix and protected type context (which determine which definition map is
-- searched), the resolved actual name, the explicit signature, the actual
-- arguments, and the expected return type.
data SubprogResolveKey = SubprogResolveKey
    { srkPkgPrefix :: !(Maybe AST.Ident)
      -- ^ Package prefix from name classification (Nothing if unqualified).
    , srkProtectedType :: !(Maybe AST.Ident)
      -- ^ Protected type name from name classification (Nothing if not a protected method).
    , srkActualName :: !AST.Ident
      -- ^ Resolved actual name after 'esSubprogEnv' mapping.
    , srkSignature :: !(Maybe AST.Signature)
      -- ^ Explicit signature from name classification (affects candidate filtering).
    , srkActuals :: ![RAST.RAssocElem]
      -- ^ Actual arguments (expressions determine which overload is viable).
    , srkExpectedRet :: !(Maybe (Maybe ST.VType))
      -- ^ Expected return type (affects return-type compatibility check).
    }
    deriving (Show, Eq, Ord)

-- | Generate a stable `Text` name from a structural cache key, for use in
-- `Call` instructions and `Subprogram.subName`. Uses `show` on the key
-- (not on individual components), but this is only called on cache misses.
-- The name format preserves compatibility with `extractDesignator` in the VM.
renderSubprogName :: SubprogCacheKey -> Text
renderSubprogName = T.toLower . T.pack . show

-- | Read-only lexical environment context during elaboration.
data ElabEnv = ElabEnv
    { eePath :: !HierarchicalName
      -- ^ Current hierarchy path.
    , eeInstPath :: !HierarchicalName
      -- ^ Current instance path.
    , eeInSubprog :: !Bool
      -- ^ Whether we are currently elaborating a subprogram body.
    , eeLoc :: !AST.SrcSpan
      -- ^ Current source span context.
    , eeFilePath :: !FilePath
      -- ^ Current file path context.
    , eeInlining :: !Bool
      -- ^ Whether we are currently inlining a subprogram body.
    , eeProtectedCtx
        :: !(Maybe (AST.Ident, Map.Map Text (MemIndex, ST.VType), [AST.SubprogSpec]))
      -- ^ Active protected-type method context for unqualified sibling calls:
      -- @(typeName, instanceVarMap, activeCallSpecs)@.
    , eePkgCtx :: !(Maybe AST.Ident)
      -- ^ Active package instance name set by 'withPackageContext'.
    }
    deriving (Show)

-- | Mutable elaboration state tracking compiled designs and metadata.
--
-- The previously monolithic 30+ field record has been broken into five
-- domain-focused sub-records.  This reduces the cost of every @modify'@ call
-- (only the affected sub-record is copied rather than the entire state)
-- and improves modularity.
data ElabState = ElabState
    { nameEnv :: !NameEnvState
      -- ^ Simple name to memory index environment and aliases.
    , unitEnv :: !UnitEnvState
      -- ^ Declared unit environments (packages, entities, configurations).
    , protectedEnv :: !ProtectedEnvState
      -- ^ Protected type bodies and subprograms.
    , irState :: !IrState
      -- ^ IR generation state (instructions, memory indices, drivers).
    , cacheState :: !CacheState
      -- ^ Caches and transient elaboration context.
    }
    deriving (Show)

-- | Project a 'NameEnvState' sub-record from 'ElabState'.
{-# INLINE nameEnvOf #-}
nameEnvOf :: ElabState -> NameEnvState
nameEnvOf = nameEnv

-- | Project a 'UnitEnvState' sub-record from 'ElabState'.
{-# INLINE unitEnvOf #-}
unitEnvOf :: ElabState -> UnitEnvState
unitEnvOf = unitEnv

-- | Project a 'ProtectedEnvState' sub-record from 'ElabState'.
{-# INLINE protectedEnvOf #-}
protectedEnvOf :: ElabState -> ProtectedEnvState
protectedEnvOf = protectedEnv

-- | Project an 'IrState' sub-record from 'ElabState'.
{-# INLINE irStateOf #-}
irStateOf :: ElabState -> IrState
irStateOf = irState

-- | Project a 'CacheState' sub-record from 'ElabState'.
{-# INLINE cacheStateOf #-}
cacheStateOf :: ElabState -> CacheState
cacheStateOf = cacheState

-- ---------------------------------------------------------------------------
-- Backward-compatible accessor functions (preserving the old 'esX' names)
--
-- These let every existing call site that reads an 'ElabState' field compile
-- unchanged — only record-update sites need modification.
-- ---------------------------------------------------------------------------

-- | Simple name to memory index environment.
esEnv :: ElabState -> Map.Map AST.Ident MemIndex
esEnv = neEnv . nameEnv
{-# INLINE esEnv #-}

-- | Alias mappings.
esAliases :: ElabState -> Map.Map AST.Ident AST.Name
esAliases = neAliases . nameEnv
{-# INLINE esAliases #-}

-- | Static constants.
esStaticEnv :: ElabState -> Map.Map AST.Ident Value
esStaticEnv = neStaticEnv . nameEnv
{-# INLINE esStaticEnv #-}

-- | Formal type generics.
esTypeEnv :: ElabState -> Map.Map AST.Ident ST.VType
esTypeEnv = neTypeEnv . nameEnv
{-# INLINE esTypeEnv #-}

-- | Formal subprogram generic mappings.
esSubprogEnv :: ElabState -> Map.Map AST.Ident AST.Ident
esSubprogEnv = neSubprogEnv . nameEnv
{-# INLINE esSubprogEnv #-}

-- | Resolved subprogram definitions.
esSubprogDefs :: ElabState -> Map.Map AST.Ident [ResolvedSubprogDef]
esSubprogDefs = neSubprogDefs . nameEnv
{-# INLINE esSubprogDefs #-}

-- | Variable, signal, and constant types.
esObjTypes :: ElabState -> Map.Map AST.Ident ST.VType
esObjTypes = neObjTypes . nameEnv
{-# INLINE esObjTypes #-}

-- | Subtype to base-type mapping.
esSubtypes :: ElabState -> Map.Map AST.Ident AST.Ident
esSubtypes = neSubtypes . nameEnv
{-# INLINE esSubtypes #-}

-- | Global hierarchical namespace map.
esGlobalEnv :: ElabState -> Map.Map HierarchicalName GlobalObjInfo
esGlobalEnv = neGlobalEnv . nameEnv
{-# INLINE esGlobalEnv #-}

-- | Reverse index from global memory index to @(smallestPath, objectClass)@.
esGlobalIndex :: ElabState -> IM.IntMap (HierarchicalName, AST.ObjectClass)
esGlobalIndex = neGlobalIndex . nameEnv
{-# INLINE esGlobalIndex #-}

-- | User-defined attributes.
esAttributes :: ElabState -> Map.Map (HierarchicalName, AST.Ident) Value
esAttributes = neAttributes . nameEnv
{-# INLINE esAttributes #-}

-- | Instantiated packages.
esPkgInsts :: ElabState -> Map.Map AST.Ident PkgInstance
esPkgInsts = uePkgInsts . unitEnv
{-# INLINE esPkgInsts #-}

-- | Cached merged @\"all\"@ view of instantiated packages.
esMergedAllPkgs :: ElabState -> Maybe PkgInstance
esMergedAllPkgs = ueMergedAllPkgs . unitEnv
{-# INLINE esMergedAllPkgs #-}

-- | Declared entity units.
esEntities :: ElabState -> Map.Map AST.Ident (AST.Located RAST.RDesignUnit)
esEntities = ueEntities . unitEnv
{-# INLINE esEntities #-}

-- | Declared package units.
esPackages :: ElabState -> Map.Map AST.Ident (AST.Located RAST.RDesignUnit)
esPackages = uePackages . unitEnv
{-# INLINE esPackages #-}

-- | Package body declarations.
esPackageBodies :: ElabState -> Map.Map AST.Ident [AST.Located RAST.RDecl]
esPackageBodies = uePackageBodies . unitEnv
{-# INLINE esPackageBodies #-}

-- | Architecture bodies mapped by entity.
esArchs :: ElabState -> Map.Map AST.Ident [AST.Located RAST.RDesignUnit]
esArchs = ueArchs . unitEnv
{-# INLINE esArchs #-}

-- | Configuration declarations.
esConfigs :: ElabState -> Map.Map AST.Ident (AST.Located RAST.RDesignUnit)
esConfigs = ueConfigs . unitEnv
{-# INLINE esConfigs #-}

esContexts :: ElabState -> Map.Map AST.Ident [AST.Located AST.ContextItem]
esContexts = ueContexts . unitEnv
{-# INLINE esContexts #-}

-- | Context items preceding each entity declaration.
esEntityCtxItems :: ElabState -> Map.Map AST.Ident [AST.Located AST.ContextItem]
esEntityCtxItems = ueEntityCtxItems . unitEnv
{-# INLINE esEntityCtxItems #-}

-- | Context items preceding each @(entity, arch)@ body.
esArchCtxItems :: ElabState -> Map.Map (AST.Ident, AST.Ident) [AST.Located AST.ContextItem]
esArchCtxItems = ueArchCtxItems . unitEnv
{-# INLINE esArchCtxItems #-}

-- | Component configurations.
esCompConfigs :: ElabState -> Map.Map AST.Ident (AST.InstUnit, [RAST.RAssocElem], [RAST.RAssocElem])
esCompConfigs = ueCompConfigs . unitEnv
{-# INLINE esCompConfigs #-}

-- | Design unit source file mapping.
esUnitFilePaths :: ElabState -> Map.Map AST.SrcSpan FilePath
esUnitFilePaths = ueUnitFilePaths . unitEnv
{-# INLINE esUnitFilePaths #-}

-- | Lowercase package name to defining source file mapping.
esPkgFilePaths :: ElabState -> Map.Map AST.Ident FilePath
esPkgFilePaths = uePkgFilePaths . unitEnv
{-# INLINE esPkgFilePaths #-}

-- | Protected type bodies.
esProtectedBodies :: ElabState -> Map.Map AST.Ident [AST.Located AST.Decl]
esProtectedBodies = peProtectedBodies . protectedEnv
{-# INLINE esProtectedBodies #-}

-- | Protected subprograms.
esProtectedSubprogs :: ElabState -> Map.Map AST.Ident (Map.Map AST.Ident [ResolvedSubprogDef])
esProtectedSubprogs = peProtectedSubprogs . protectedEnv
{-# INLINE esProtectedSubprogs #-}

-- | Protected object instances.
esProtectedInstances :: ElabState -> Map.Map InstanceKey (Map.Map Text (MemIndex, ST.VType))
esProtectedInstances = peProtectedInstances . protectedEnv
{-# INLINE esProtectedInstances #-}

esProtectedEnvs :: ElabState -> Map.Map AST.Ident ProtectedLocalEnv
esProtectedEnvs = peProtectedEnvs . protectedEnv
{-# INLINE esProtectedEnvs #-}

-- | Next available global memory index.
esNextMem :: ElabState -> MemIndex
esNextMem = irNextMem . irState
{-# INLINE esNextMem #-}

-- | Next available process ID.
esNextProc :: ElabState -> ProcessID
esNextProc = irNextProc . irState
{-# INLINE esNextProc #-}

-- | Instructions generated for the current process.
esInstrs :: ElabState -> [Instr]
esInstrs = irInstrs . irState
{-# INLINE esInstrs #-}

-- | List of elaborated processes.
esProcesses :: ElabState -> [IRProcess]
esProcesses = irProcesses . irState
{-# INLINE esProcesses #-}

-- | Next available local memory index.
esNextLocalMem :: ElabState -> MemIndex
esNextLocalMem = irNextLocalMem . irState
{-# INLINE esNextLocalMem #-}

-- | Map of driver indices.
esDrivers :: ElabState -> SignalDriverMap
esDrivers = irDrivers . irState
{-# INLINE esDrivers #-}

-- | All declared quantities.
esQuantities :: ElabState -> [HierarchicalName]
esQuantities = irQuantities . irState
{-# INLINE esQuantities #-}

-- | Nature declarations.
esNatures :: ElabState -> Map.Map AST.Ident NatureDescriptor
esNatures = irNatures . irState
{-# INLINE esNatures #-}

-- | Branches.
esBranches :: ElabState -> [BranchInfo]
esBranches = irBranches . irState
{-# INLINE esBranches #-}

-- | DAE equations.
esDAEs :: ElabState -> [[Instr]]
esDAEs = irDAEs . irState
{-# INLINE esDAEs #-}

-- | Synthesized conservative KVL/KCL/LTF DAE equations.
esBranchDAEs :: ElabState -> [[Instr]]
esBranchDAEs = irBranchDAEs . irState
{-# INLINE esBranchDAEs #-}

-- | Canonical terminal node potential registers.
esNodePotentials :: ElabState -> PotentialMap
esNodePotentials = irNodePotentials . irState
{-# INLINE esNodePotentials #-}

-- | Terminal through-sum registers for 'contribution.
esNodeContribs :: ElabState -> ContributionMap
esNodeContribs = irNodeContribs . irState
{-# INLINE esNodeContribs #-}

-- | Step limit descriptors.
esLimits :: ElabState -> [StepLimitDesc]
esLimits = irLimits . irState
{-# INLINE esLimits #-}

-- | Slew descriptors.
esSlewDescs :: ElabState -> [SlewDesc]
esSlewDescs = irSlewDescs . irState
{-# INLINE esSlewDescs #-}

-- | Signal ramp descriptors.
esRampDescs :: ElabState -> [RampDesc]
esRampDescs = irRampDescs . irState
{-# INLINE esRampDescs #-}

-- | Discrete Z-transform descriptors.
esZtfDescs :: ElabState -> [ZtfDescriptor]
esZtfDescs = irZtfDescs . irState
{-# INLINE esZtfDescs #-}

-- | Small-signal AC source descriptors.
esAcSources :: ElabState -> [AcSourceDesc]
esAcSources = irAcSources . irState
{-# INLINE esAcSources #-}

-- | Canonical derivative register map.
esDotCanonical :: ElabState -> DerivativeCanonicalMap
esDotCanonical = irDotCanonical . irState
{-# INLINE esDotCanonical #-}

-- | Global register for predefined 'domain' signal.
esDomainReg :: ElabState -> MemIndex
esDomainReg = irDomainReg . irState
{-# INLINE esDomainReg #-}

-- | Global register for predefined 'frequency' function.
esFreqReg :: ElabState -> MemIndex
esFreqReg = irFreqReg . irState
{-# INLINE esFreqReg #-}

-- | Reference terminal identifiers.
esRefTerminals :: ElabState -> [AST.Ident]
esRefTerminals = irRefTerminals . irState
{-# INLINE esRefTerminals #-}

-- | Signal structure.
esSignalStructure :: ElabState -> Map.Map MemIndex SignalStructure
esSignalStructure = irSignalStructure . irState
{-# INLINE esSignalStructure #-}

-- | Projected values.
esProjectedValues :: ElabState -> Map.Map MemIndex ProjectedSignalInfo
esProjectedValues = irProjectedValues . irState
{-# INLINE esProjectedValues #-}

-- | Boolean written-flag registers allocated for projected holders in the current scope.
esProjectedFlagSlots :: ElabState -> [MemIndex]
esProjectedFlagSlots = irProjectedFlagSlots . irState
{-# INLINE esProjectedFlagSlots #-}

-- | Projected array elements.
esProjectedElements :: ElabState -> Map.Map (MemIndex, Either Int AST.Expr) MemIndex
esProjectedElements = irProjectedElements . irState
{-# INLINE esProjectedElements #-}

-- | Initial value mappings.
esInitialValues :: ElabState -> Map.Map MemIndex Value
esInitialValues = irInitialValues . irState
{-# INLINE esInitialValues #-}

-- | Declared/inferred static type tags per register.
esRegTypes :: ElabState -> RegTypeMap
esRegTypes = irRegTypes . irState
{-# INLINE esRegTypes #-}

-- | Declared/inferred static bit widths per register.
esRegWidths :: ElabState -> RegWidthMap
esRegWidths = irRegWidths . irState
{-# INLINE esRegWidths #-}

-- | Compiled subprogram IR database.
esSubprogIR :: ElabState -> Map.Map SubprogCacheKey IRSubprogram
esSubprogIR = csSubprogIR . cacheState
{-# INLINE esSubprogIR #-}

-- | Expected type context.
esExpectedType :: ElabState -> Maybe ST.VType
esExpectedType = csExpectedType . cacheState
{-# INLINE esExpectedType #-}

-- | Expression type cache lookup (for RAST 'RExpr').
esExprTypeCache :: ElabState -> Map.Map (RAST.RExpr, Maybe ST.VType) ST.VType
esExprTypeCache = csExprTypeCache . cacheState
{-# INLINE esExprTypeCache #-}

-- | Type resolutions map.
esResolutionsMap :: ElabState -> ST.ResolutionMap
esResolutionsMap = csResolutionsMap . cacheState
{-# INLINE esResolutionsMap #-}

-- | Static function flow control.
esStaticControl :: ElabState -> Maybe StaticControl
esStaticControl = csStaticControl . cacheState
{-# INLINE esStaticControl #-}

-- | Return memory index for the current function.
esReturnIdx :: ElabState -> Maybe MemIndex
esReturnIdx = csReturnIdx . cacheState
{-# INLINE esReturnIdx #-}

-- | Return type for the current function.
esReturnType :: ElabState -> Maybe ST.VType
esReturnType = csReturnType . cacheState
{-# INLINE esReturnType #-}

-- | File descriptor environments.
esFileInfos :: ElabState -> FileInfoMap
esFileInfos = csFileInfos . cacheState
{-# INLINE esFileInfos #-}

-- | Populated trace map.
esTraceMap :: ElabState -> TraceMap
esTraceMap = csTraceMap . cacheState
{-# INLINE esTraceMap #-}

-- | Deduplication set of lowercased trace paths in 'esTraceMap'.
esTracePaths :: ElabState -> Set.Set HierarchicalName
esTracePaths = csTracePaths . cacheState
{-# INLINE esTracePaths #-}

-- | Trace configuration.
esTraceCfg :: ElabState -> TraceConfig
esTraceCfg = csTraceCfg . cacheState
{-# INLINE esTraceCfg #-}

-- | Map of signal resolution function names.
esResolutions :: ElabState -> Map.Map MemIndex AST.Ident
esResolutions = csResolutions . cacheState
{-# INLINE esResolutions #-}

-- | Union-Find DSU for terminals.
esTerminals :: ElabState -> Map.Map HierarchicalName HierarchicalName
esTerminals = csTerminals . cacheState
{-# INLINE esTerminals #-}

-- | Cache for resolved subprogram definitions.
-- Prevents redundant overload resolution when the same subprogram is
-- resolved speculatively (EBinary/EUnary) and then again during elaboration (EFuncCall).
esSubprogResolveCache :: ElabState -> Map.Map SubprogResolveKey ResolvedSubprogDef
esSubprogResolveCache = csSubprogResolveCache . cacheState
{-# INLINE esSubprogResolveCache #-}

-- | Expression type inference cache (keyed by Expr alone, no expected type).
-- Used by 'inferExprType' to cache all possible types of an expression
-- without expected-type context, avoiding per-candidate cache fragmentation.
esInferTypeCache :: ElabState -> Map.Map RAST.RExpr [ST.VType]
esInferTypeCache = csInferTypeCache . cacheState
{-# INLINE esInferTypeCache #-}

-- | Next subprogram ID counter.
esNextSubprogId :: ElabState -> Int
esNextSubprogId = csNextSubprogId . cacheState
{-# INLINE esNextSubprogId #-}

-- ---------------------------------------------------------------------------
-- Sub-record modifiers — update only one domain at a time, avoiding a full
-- copy of the 5-field ElabState (and certainly the old 47-field record).
-- ---------------------------------------------------------------------------

-- | Update the 'NameEnvState' sub-record.
overNameEnv :: (NameEnvState -> NameEnvState) -> ElabState -> ElabState
overNameEnv f s = s{nameEnv = f (nameEnv s)}
{-# INLINE overNameEnv #-}

-- | Update the 'UnitEnvState' sub-record.
overUnitEnv :: (UnitEnvState -> UnitEnvState) -> ElabState -> ElabState
overUnitEnv f s = s{unitEnv = f (unitEnv s)}
{-# INLINE overUnitEnv #-}

-- | Update the 'ProtectedEnvState' sub-record.
overProtectedEnv :: (ProtectedEnvState -> ProtectedEnvState) -> ElabState -> ElabState
overProtectedEnv f s = s{protectedEnv = f (protectedEnv s)}
{-# INLINE overProtectedEnv #-}

-- | Update the 'IrState' sub-record.
overIrState :: (IrState -> IrState) -> ElabState -> ElabState
overIrState f s = s{irState = f (irState s)}
{-# INLINE overIrState #-}

-- | Update the 'CacheState' sub-record.
overCacheState :: (CacheState -> CacheState) -> ElabState -> ElabState
overCacheState f s = s{cacheState = f (cacheState s)}
{-# INLINE overCacheState #-}

-- | Insert an entry into 'neGlobalEnv' and keep 'neGlobalIndex' synchronized.
insertGlobalObj :: HierarchicalName -> GlobalObjInfo -> NameEnvState -> NameEnvState
insertGlobalObj path info@(idx, _, cls) ne =
    ne
        { neGlobalEnv = Map.insert path info (neGlobalEnv ne)
        , neGlobalIndex =
            if idx >= 0
                then IM.insertWith pickSmaller idx (path, cls) (neGlobalIndex ne)
                else neGlobalIndex ne
        }
    where
        pickSmaller new@(p1, _) old@(p2, _)
            | p1 <= p2 = new
            | otherwise = old
{-# INLINE insertGlobalObj #-}

-- | Run an action with a scoped expected type in 'ElabState', restoring it afterward.
withExpectedType :: MonadState ElabState m => Maybe ST.VType -> m a -> m a
withExpectedType mty action = do
    oldExpected <- gets esExpectedType
    modify' (setEsExpectedType mty)
    res <- action
    modify' (setEsExpectedType oldExpected)
    return res
{-# INLINE withExpectedType #-}

-- | Run an action with a modified 'NameEnvState', restoring lexical bindings while preserving global state afterward.
withScopedNameEnv :: MonadState ElabState m => (NameEnvState -> NameEnvState) -> m a -> m a
withScopedNameEnv f action = do
    oldNe <- gets nameEnv
    modify' (overNameEnv f)
    res <- action
    modify' $
        overNameEnv $ \ne ->
            ne
                { neEnv = neEnv oldNe
                , neStaticEnv = neStaticEnv oldNe
                , neTypeEnv = neTypeEnv oldNe
                , neSubprogEnv = neSubprogEnv oldNe
                , neSubprogDefs = neSubprogDefs oldNe
                , neObjTypes = neObjTypes oldNe
                }
    return res
{-# INLINE withScopedNameEnv #-}

-- ---------------------------------------------------------------------------
-- Individual field setters — single-field updates without lambda overhead.
-- ---------------------------------------------------------------------------

-- | Set 'esEnv' in the 'NameEnvState' sub-record.
setEsEnv :: Map.Map AST.Ident MemIndex -> ElabState -> ElabState
setEsEnv v s = s{nameEnv = (nameEnv s){neEnv = v}}
{-# INLINE setEsEnv #-}

-- | Set 'esAliases'.
setEsAliases :: Map.Map AST.Ident AST.Name -> ElabState -> ElabState
setEsAliases v s = s{nameEnv = (nameEnv s){neAliases = v}}
{-# INLINE setEsAliases #-}

-- | Set 'esStaticEnv'.
setEsStaticEnv :: Map.Map AST.Ident Value -> ElabState -> ElabState
setEsStaticEnv v s = s{nameEnv = (nameEnv s){neStaticEnv = v}}
{-# INLINE setEsStaticEnv #-}

-- | Set 'esTypeEnv'.
setEsTypeEnv :: Map.Map AST.Ident ST.VType -> ElabState -> ElabState
setEsTypeEnv v s = s{nameEnv = (nameEnv s){neTypeEnv = v}}
{-# INLINE setEsTypeEnv #-}

-- | Set 'esSubprogEnv'.
setEsSubprogEnv :: Map.Map AST.Ident AST.Ident -> ElabState -> ElabState
setEsSubprogEnv v s = s{nameEnv = (nameEnv s){neSubprogEnv = v}}
{-# INLINE setEsSubprogEnv #-}

-- | Set 'esSubprogDefs'.
setEsSubprogDefs :: Map.Map AST.Ident [ResolvedSubprogDef] -> ElabState -> ElabState
setEsSubprogDefs v s = s{nameEnv = (nameEnv s){neSubprogDefs = v}}
{-# INLINE setEsSubprogDefs #-}

-- | Set 'esObjTypes'.
setEsObjTypes :: Map.Map AST.Ident ST.VType -> ElabState -> ElabState
setEsObjTypes v s = s{nameEnv = (nameEnv s){neObjTypes = v}}
{-# INLINE setEsObjTypes #-}

-- | Set 'esSubtypes'.
setEsSubtypes :: Map.Map AST.Ident AST.Ident -> ElabState -> ElabState
setEsSubtypes v s = s{nameEnv = (nameEnv s){neSubtypes = v}}
{-# INLINE setEsSubtypes #-}

-- | Set 'esGlobalEnv' and rebuild 'neGlobalIndex'.
setEsGlobalEnv :: Map.Map HierarchicalName GlobalObjInfo -> ElabState -> ElabState
setEsGlobalEnv v s =
    s
        { nameEnv =
            (nameEnv s)
                { neGlobalEnv = v
                , neGlobalIndex =
                    Map.foldlWithKey'
                        ( \acc path (idx, _, cls) ->
                            if idx >= 0
                                then
                                    IM.insertWith
                                        (\new@(p1, _) old@(p2, _) -> if p1 <= p2 then new else old)
                                        idx
                                        (path, cls)
                                        acc
                                else acc
                        )
                        IM.empty
                        v
                }
        }
{-# INLINE setEsGlobalEnv #-}

-- | Set 'esAttributes'.
setEsAttributes :: Map.Map (HierarchicalName, AST.Ident) Value -> ElabState -> ElabState
setEsAttributes v s = s{nameEnv = (nameEnv s){neAttributes = v}}
{-# INLINE setEsAttributes #-}

-- | Set 'esPkgInsts' and invalidate the cached merged package view.
setEsPkgInsts :: Map.Map AST.Ident PkgInstance -> ElabState -> ElabState
setEsPkgInsts v s = s{unitEnv = (unitEnv s){uePkgInsts = v, ueMergedAllPkgs = Nothing}}
{-# INLINE setEsPkgInsts #-}

-- | Set 'esMergedAllPkgs'.
setEsMergedAllPkgs :: Maybe PkgInstance -> ElabState -> ElabState
setEsMergedAllPkgs v s = s{unitEnv = (unitEnv s){ueMergedAllPkgs = v}}
{-# INLINE setEsMergedAllPkgs #-}

-- | Set 'esEntities'.
setEsEntities :: Map.Map AST.Ident (AST.Located RAST.RDesignUnit) -> ElabState -> ElabState
setEsEntities v s = s{unitEnv = (unitEnv s){ueEntities = v}}
{-# INLINE setEsEntities #-}

-- | Set 'esPackages'.
setEsPackages :: Map.Map AST.Ident (AST.Located RAST.RDesignUnit) -> ElabState -> ElabState
setEsPackages v s = s{unitEnv = (unitEnv s){uePackages = v}}
{-# INLINE setEsPackages #-}

-- | Set 'esPackageBodies'.
setEsPackageBodies :: Map.Map AST.Ident [AST.Located RAST.RDecl] -> ElabState -> ElabState
setEsPackageBodies v s = s{unitEnv = (unitEnv s){uePackageBodies = v}}
{-# INLINE setEsPackageBodies #-}

-- | Set 'esArchs'.
setEsArchs :: Map.Map AST.Ident [AST.Located RAST.RDesignUnit] -> ElabState -> ElabState
setEsArchs v s = s{unitEnv = (unitEnv s){ueArchs = v}}
{-# INLINE setEsArchs #-}

-- | Set 'esConfigs'.
setEsConfigs :: Map.Map AST.Ident (AST.Located RAST.RDesignUnit) -> ElabState -> ElabState
setEsConfigs v s = s{unitEnv = (unitEnv s){ueConfigs = v}}
{-# INLINE setEsConfigs #-}

-- | Set 'esContexts'.
setEsContexts :: Map.Map AST.Ident [AST.Located AST.ContextItem] -> ElabState -> ElabState
setEsContexts v s = s{unitEnv = (unitEnv s){ueContexts = v}}
{-# INLINE setEsContexts #-}

-- | Set 'esCompConfigs'.
setEsCompConfigs
    :: Map.Map AST.Ident (AST.InstUnit, [RAST.RAssocElem], [RAST.RAssocElem])
    -> ElabState
    -> ElabState
setEsCompConfigs v s = s{unitEnv = (unitEnv s){ueCompConfigs = v}}
{-# INLINE setEsCompConfigs #-}

-- | Set 'esUnitFilePaths'.
setEsUnitFilePaths :: Map.Map AST.SrcSpan FilePath -> ElabState -> ElabState
setEsUnitFilePaths v s = s{unitEnv = (unitEnv s){ueUnitFilePaths = v}}
{-# INLINE setEsUnitFilePaths #-}

-- | Set 'esProtectedBodies'.
setEsProtectedBodies :: Map.Map AST.Ident [AST.Located AST.Decl] -> ElabState -> ElabState
setEsProtectedBodies v s = s{protectedEnv = (protectedEnv s){peProtectedBodies = v}}
{-# INLINE setEsProtectedBodies #-}

-- | Set 'esProtectedSubprogs'.
setEsProtectedSubprogs
    :: Map.Map AST.Ident (Map.Map AST.Ident [ResolvedSubprogDef]) -> ElabState -> ElabState
setEsProtectedSubprogs v s = s{protectedEnv = (protectedEnv s){peProtectedSubprogs = v}}
{-# INLINE setEsProtectedSubprogs #-}

-- | Set 'esProtectedInstances'.
setEsProtectedInstances
    :: Map.Map InstanceKey (Map.Map Text (MemIndex, ST.VType)) -> ElabState -> ElabState
setEsProtectedInstances v s = s{protectedEnv = (protectedEnv s){peProtectedInstances = v}}
{-# INLINE setEsProtectedInstances #-}

-- | Set 'esProtectedEnvs'.
setEsProtectedEnvs :: Map.Map AST.Ident ProtectedLocalEnv -> ElabState -> ElabState
setEsProtectedEnvs v s = s{protectedEnv = (protectedEnv s){peProtectedEnvs = v}}
{-# INLINE setEsProtectedEnvs #-}

-- | Set 'esNextMem'.
setEsNextMem :: MemIndex -> ElabState -> ElabState
setEsNextMem v s = s{irState = (irState s){irNextMem = v}}
{-# INLINE setEsNextMem #-}

-- | Set 'esNextProc'.
setEsNextProc :: ProcessID -> ElabState -> ElabState
setEsNextProc v s = s{irState = (irState s){irNextProc = v}}
{-# INLINE setEsNextProc #-}

-- | Set 'esInstrs'.
setEsInstrs :: [Instr] -> ElabState -> ElabState
setEsInstrs v s = s{irState = (irState s){irInstrs = v}}
{-# INLINE setEsInstrs #-}

-- | Set 'esProcesses'.
setEsProcesses :: [IRProcess] -> ElabState -> ElabState
setEsProcesses v s = s{irState = (irState s){irProcesses = v}}
{-# INLINE setEsProcesses #-}

-- | Set 'esNextLocalMem'.
setEsNextLocalMem :: MemIndex -> ElabState -> ElabState
setEsNextLocalMem v s = s{irState = (irState s){irNextLocalMem = v}}
{-# INLINE setEsNextLocalMem #-}

-- | Set 'esDrivers'.
setEsDrivers :: SignalDriverMap -> ElabState -> ElabState
setEsDrivers v s = s{irState = (irState s){irDrivers = v}}
{-# INLINE setEsDrivers #-}

-- | Set 'esQuantities'.
setEsQuantities :: [HierarchicalName] -> ElabState -> ElabState
setEsQuantities v s = s{irState = (irState s){irQuantities = v}}
{-# INLINE setEsQuantities #-}

-- | Set 'esNatures'.
setEsNatures :: Map.Map AST.Ident NatureDescriptor -> ElabState -> ElabState
setEsNatures v s = s{irState = (irState s){irNatures = v}}
{-# INLINE setEsNatures #-}

-- | Set 'esBranches'.
setEsBranches :: [BranchInfo] -> ElabState -> ElabState
setEsBranches v s = s{irState = (irState s){irBranches = v}}
{-# INLINE setEsBranches #-}

-- | Set 'esDAEs'.
setEsDAEs :: [[Instr]] -> ElabState -> ElabState
setEsDAEs v s = s{irState = (irState s){irDAEs = v}}
{-# INLINE setEsDAEs #-}

-- | Set 'esBranchDAEs'.
setEsBranchDAEs :: [[Instr]] -> ElabState -> ElabState
setEsBranchDAEs v s = s{irState = (irState s){irBranchDAEs = v}}
{-# INLINE setEsBranchDAEs #-}

-- | Set 'esNodePotentials'.
setEsNodePotentials :: PotentialMap -> ElabState -> ElabState
setEsNodePotentials v s = s{irState = (irState s){irNodePotentials = v}}
{-# INLINE setEsNodePotentials #-}

-- | Set 'esNodeContribs'.
setEsNodeContribs :: ContributionMap -> ElabState -> ElabState
setEsNodeContribs v s = s{irState = (irState s){irNodeContribs = v}}
{-# INLINE setEsNodeContribs #-}

-- | Set 'esLimits'.
setEsLimits :: [StepLimitDesc] -> ElabState -> ElabState
setEsLimits v s = s{irState = (irState s){irLimits = v}}
{-# INLINE setEsLimits #-}

-- | Set 'esSlewDescs'.
setEsSlewDescs :: [SlewDesc] -> ElabState -> ElabState
setEsSlewDescs v s = s{irState = (irState s){irSlewDescs = v}}
{-# INLINE setEsSlewDescs #-}

-- | Set 'esRampDescs'.
setEsRampDescs :: [RampDesc] -> ElabState -> ElabState
setEsRampDescs v s = s{irState = (irState s){irRampDescs = v}}
{-# INLINE setEsRampDescs #-}

-- | Set 'esZtfDescs'.
setEsZtfDescs :: [ZtfDescriptor] -> ElabState -> ElabState
setEsZtfDescs v s = s{irState = (irState s){irZtfDescs = v}}
{-# INLINE setEsZtfDescs #-}

-- | Set 'esAcSources'.
setEsAcSources :: [AcSourceDesc] -> ElabState -> ElabState
setEsAcSources v s = s{irState = (irState s){irAcSources = v}}
{-# INLINE setEsAcSources #-}

-- | Set 'esDotCanonical'.
setEsDotCanonical :: DerivativeCanonicalMap -> ElabState -> ElabState
setEsDotCanonical v s = s{irState = (irState s){irDotCanonical = v}}
{-# INLINE setEsDotCanonical #-}

-- | Set 'esDomainReg'.
setEsDomainReg :: MemIndex -> ElabState -> ElabState
setEsDomainReg v s = s{irState = (irState s){irDomainReg = v}}
{-# INLINE setEsDomainReg #-}

-- | Set 'esFreqReg'.
setEsFreqReg :: MemIndex -> ElabState -> ElabState
setEsFreqReg v s = s{irState = (irState s){irFreqReg = v}}
{-# INLINE setEsFreqReg #-}

-- | Set 'esRefTerminals'.
setEsRefTerminals :: [AST.Ident] -> ElabState -> ElabState
setEsRefTerminals v s = s{irState = (irState s){irRefTerminals = v}}
{-# INLINE setEsRefTerminals #-}

-- | Set 'esSignalStructure'.
setEsSignalStructure :: Map.Map MemIndex SignalStructure -> ElabState -> ElabState
setEsSignalStructure v s = s{irState = (irState s){irSignalStructure = v}}
{-# INLINE setEsSignalStructure #-}

-- | Set 'esProjectedValues'.
setEsProjectedValues :: Map.Map MemIndex ProjectedSignalInfo -> ElabState -> ElabState
setEsProjectedValues v s = s{irState = (irState s){irProjectedValues = v}}
{-# INLINE setEsProjectedValues #-}

-- | Set 'esProjectedFlagSlots'.
setEsProjectedFlagSlots :: [MemIndex] -> ElabState -> ElabState
setEsProjectedFlagSlots v s = s{irState = (irState s){irProjectedFlagSlots = v}}
{-# INLINE setEsProjectedFlagSlots #-}

-- | Set 'esProjectedElements'.
setEsProjectedElements :: Map.Map (MemIndex, Either Int AST.Expr) MemIndex -> ElabState -> ElabState
setEsProjectedElements v s = s{irState = (irState s){irProjectedElements = v}}
{-# INLINE setEsProjectedElements #-}

-- | Set 'esInitialValues'.
setEsInitialValues :: Map.Map MemIndex Value -> ElabState -> ElabState
setEsInitialValues v s = s{irState = (irState s){irInitialValues = v}}
{-# INLINE setEsInitialValues #-}

-- | Set 'esSubprogIR'.
setEsSubprogIR :: Map.Map SubprogCacheKey IRSubprogram -> ElabState -> ElabState
setEsSubprogIR v s = s{cacheState = (cacheState s){csSubprogIR = v}}
{-# INLINE setEsSubprogIR #-}

-- | Set 'esExpectedType'.
setEsExpectedType :: Maybe ST.VType -> ElabState -> ElabState
setEsExpectedType v s = s{cacheState = (cacheState s){csExpectedType = v}}
{-# INLINE setEsExpectedType #-}

-- | Set 'esExprTypeCache'.
setEsExprTypeCache :: Map.Map (RAST.RExpr, Maybe ST.VType) ST.VType -> ElabState -> ElabState
setEsExprTypeCache v s = s{cacheState = (cacheState s){csExprTypeCache = v}}
{-# INLINE setEsExprTypeCache #-}

-- | Set 'esResolutionsMap'.
setEsResolutionsMap :: ST.ResolutionMap -> ElabState -> ElabState
setEsResolutionsMap v s = s{cacheState = (cacheState s){csResolutionsMap = v}}
{-# INLINE setEsResolutionsMap #-}

-- | Set 'esStaticControl'.
setEsStaticControl :: Maybe StaticControl -> ElabState -> ElabState
setEsStaticControl v s = s{cacheState = (cacheState s){csStaticControl = v}}
{-# INLINE setEsStaticControl #-}

-- | Set 'esReturnIdx'.
setEsReturnIdx :: Maybe MemIndex -> ElabState -> ElabState
setEsReturnIdx v s = s{cacheState = (cacheState s){csReturnIdx = v}}
{-# INLINE setEsReturnIdx #-}

-- | Set 'esReturnType'.
setEsReturnType :: Maybe ST.VType -> ElabState -> ElabState
setEsReturnType v s = s{cacheState = (cacheState s){csReturnType = v}}
{-# INLINE setEsReturnType #-}

-- | Set 'esFileInfos'.
setEsFileInfos :: FileInfoMap -> ElabState -> ElabState
setEsFileInfos v s = s{cacheState = (cacheState s){csFileInfos = v}}
{-# INLINE setEsFileInfos #-}

-- | Set 'esTraceMap'.
setEsTraceMap :: TraceMap -> ElabState -> ElabState
setEsTraceMap v s = s{cacheState = (cacheState s){csTraceMap = v}}
{-# INLINE setEsTraceMap #-}

-- | Set 'esTracePaths'.
setEsTracePaths :: Set.Set HierarchicalName -> ElabState -> ElabState
setEsTracePaths v s = s{cacheState = (cacheState s){csTracePaths = v}}
{-# INLINE setEsTracePaths #-}

-- | Set 'esTraceCfg'.
setEsTraceCfg :: TraceConfig -> ElabState -> ElabState
setEsTraceCfg v s = s{cacheState = (cacheState s){csTraceCfg = v}}
{-# INLINE setEsTraceCfg #-}

-- | Set 'esResolutions'.
setEsResolutions :: Map.Map MemIndex AST.Ident -> ElabState -> ElabState
setEsResolutions v s = s{cacheState = (cacheState s){csResolutions = v}}
{-# INLINE setEsResolutions #-}

-- | Set 'esTerminals'.
setEsTerminals :: Map.Map HierarchicalName HierarchicalName -> ElabState -> ElabState
setEsTerminals v s = s{cacheState = (cacheState s){csTerminals = v}}
{-# INLINE setEsTerminals #-}

-- | Set 'esSubprogResolveCache'.
setEsSubprogResolveCache :: Map.Map SubprogResolveKey ResolvedSubprogDef -> ElabState -> ElabState
setEsSubprogResolveCache v s = s{cacheState = (cacheState s){csSubprogResolveCache = v}}
{-# INLINE setEsSubprogResolveCache #-}

-- | Set 'esInferTypeCache'.
setEsInferTypeCache :: Map.Map RAST.RExpr [ST.VType] -> ElabState -> ElabState
setEsInferTypeCache v s = s{cacheState = (cacheState s){csInferTypeCache = v}}
{-# INLINE setEsInferTypeCache #-}

-- | Set 'esNextSubprogId'.
setEsNextSubprogId :: Int -> ElabState -> ElabState
setEsNextSubprogId v s = s{cacheState = (cacheState s){csNextSubprogId = v}}
{-# INLINE setEsNextSubprogId #-}

-- | Monad representing the context of elaboration (single flattened strict Reader\/State\/Either layer).
newtype ElabM a = ElabM{unElabM :: ElabEnv -> ElabState -> (Either String a, ElabState)}

instance Functor ElabM where
    {-# INLINE fmap #-}
    fmap f (ElabM g) = ElabM $ \env !st ->
        case g env st of
            (Right a, !st') -> (Right (f a), st')
            (Left e, !st') -> (Left e, st')

instance Applicative ElabM where
    {-# INLINE pure #-}
    pure a = ElabM $ \_ !st -> (Right a, st)
    {-# INLINE (<*>) #-}
    ElabM mf <*> ElabM mx = ElabM $ \env !st ->
        case mf env st of
            (Left e, !st') -> (Left e, st')
            (Right f, !st') ->
                case mx env st' of
                    (Left e, !st'') -> (Left e, st'')
                    (Right x, !st'') -> (Right (f x), st'')
    {-# INLINE (*>) #-}
    ElabM m *> ElabM n = ElabM $ \env !st ->
        case m env st of
            (Left e, !st') -> (Left e, st')
            (Right _, !st') -> n env st'

instance Monad ElabM where
    {-# INLINE return #-}
    return = pure
    {-# INLINE (>>=) #-}
    ElabM m >>= k = ElabM $ \env !st ->
        case m env st of
            (Left e, !st') -> (Left e, st')
            (Right a, !st') -> unElabM (k a) env st'
    {-# INLINE (>>) #-}
    (>>) = (*>)

instance MonadState ElabState ElabM where
    {-# INLINE get #-}
    get = ElabM $ \_ !st -> (Right st, st)
    {-# INLINE put #-}
    put !st = ElabM $ \_ _ -> (Right (), st)
    {-# INLINE state #-}
    state f = ElabM $ \_ !st ->
        case f st of
            (a, !st') -> (Right a, st')

instance MonadReader ElabEnv ElabM where
    {-# INLINE ask #-}
    ask = ElabM $ \env !st -> (Right env, st)
    {-# INLINE local #-}
    local f (ElabM m) = ElabM $ \env !st -> m (f env) st
    {-# INLINE reader #-}
    reader f = ElabM $ \env !st -> (Right (f env), st)

instance MonadError String ElabM where
    {-# INLINE throwError #-}
    throwError e = ElabM $ \_ !st -> (Left e, st)
    {-# INLINE catchError #-}
    catchError (ElabM m) handler = ElabM $ \env !st ->
        case m env st of
            (Left e, !st') -> unElabM (handler e) env st'
            ok -> ok

-- | Monad typeclass representing operations allowed during RAST-only elaboration.
class (MonadState ElabState m, MonadReader ElabEnv m, MonadError String m) => MonadElaborate m where
    elabRExpr :: RAST.RExpr -> m MemIndex
    -- ^ Elaborates a typed resolved expression to a memory index.

    elabRSeqStmt :: AST.Located RAST.RSeqStmt -> m ()
    -- ^ Elaborates a typed resolved sequential statement.

    elabRConcurrentStmt :: AST.Located RAST.RConcStmt -> m ()
    -- ^ Elaborates a resolved concurrent statement.

    elabRDecl :: AST.Located RAST.RDecl -> m ()
    -- ^ Elaborates a resolved declaration.

    elabSubtypeInd :: AST.SubtypeInd -> m ST.VType
    -- ^ Elaborates a subtype indication.

    evalStaticRExpr :: RAST.RExpr -> m Value
    -- ^ Evaluates a resolved expression statically.

    evalStaticRBool :: RAST.RExpr -> m Bool
    -- ^ Evaluates a resolved expression to a static boolean.

    evalStaticRInt :: RAST.RExpr -> m Integer
    -- ^ Evaluates a resolved expression to a static integer.

    evalStaticRSeqStmt :: AST.Located RAST.RSeqStmt -> m ()
    -- ^ Statically processes a resolved sequential statement.

    resolveExprType :: RAST.RExpr -> m ST.VType
    -- ^ Resolves the type of a resolved expression.

    inferExprType :: RAST.RExpr -> m [ST.VType]
    -- ^ Infers all possible types of a resolved expression without expected-type
    -- context.

    resolvePrefixType :: AST.Name -> m ST.VType
    -- ^ Resolves the type of a prefix name.

    resolveNameInfo :: AST.Name -> m GlobalObjInfo
    -- ^ Resolves name information.

    extractSignalsR :: RAST.RExpr -> m [MemIndex]
    -- ^ Extracts signal dependencies from a resolved expression.

    resolveSubprog
        :: AST.Name
        -> [RAST.RAssocElem]
        -> Maybe (Maybe ST.VType)
        -> m ResolvedSubprogDef
    -- ^ Resolves a subprogram.

    resolveSubprogWithBinding
        :: ST.ResolvedBinding
        -> AST.Name
        -> [RAST.RAssocElem]
        -> Maybe (Maybe ST.VType)
        -> m ResolvedSubprogDef
    -- ^ Resolves a subprogram using pre-computed semantic binding information.

    elabDiscreteRange :: AST.DiscreteRange -> m ST.VRange
    -- ^ Elaborates a discrete range.

    declareSignal :: AST.Ident -> ST.VType -> AST.ObjectClass -> m MemIndex
    -- ^ Declares a signal or variable.

    evalStaticRExpr' :: Maybe ST.VType -> RAST.RExpr -> m Value
    -- ^ Statically evaluates a resolved expression with expected type.

    resolveHierarchicalName :: AST.Name -> m HierarchicalName
    -- ^ Resolves a hierarchical name.

    resolveHierarchicalInstanceName :: AST.Name -> m HierarchicalName
    -- ^ Resolves a hierarchical instance name.

    elabDefaultValue :: ST.VType -> m Value
    -- ^ Returns default value for a type.

    compileSubprogram
        :: AST.SubprogSpec
        -> Map.Map AST.Ident Value
        -> [ST.VType]
        -> Maybe ST.VType
        -> [AST.Located RAST.RDecl]
        -> [AST.Located RAST.RSeqStmt]
        -> m IRSubprogram
    -- ^ Compiles a subprogram block.

    elabPkgInstance :: AST.Ident -> [RAST.RAssocElem] -> m PkgInstance
    -- ^ Elaborates a package instance.

    elabEntity
        :: AST.Ident
        -> Maybe AST.Ident
        -> [RAST.RAssocElem]
        -> [RAST.RAssocElem]
        -> Maybe AST.Ident
        -> m ()
    -- ^ Elaborates an entity.

    elabConfig
        :: AST.Ident
        -> Maybe AST.Ident
        -> [RAST.RAssocElem]
        -> [RAST.RAssocElem]
        -> m ()
    -- ^ Elaborates a configuration.

    coalesceAssignments :: m ()
    -- ^ Coalesces assignments.

    createProxyR
        :: Maybe AST.Ident
        -> AST.Ident
        -> ST.VType
        -> Maybe AST.Mode
        -> RAST.RExpr
        -> m PortProxyResult
    -- ^ Creates proxy interfaces natively using RAST.

    elabRUnit :: AST.Located RAST.RDesignUnit -> m ()
    -- ^ Elaborates a resolved design unit.

-- | Run the elaboration monad starting from an initial environment and state.
runElabM :: ElabM a -> ElabEnv -> ElabState -> (Either String a, ElabState)
runElabM (ElabM m) = m
{-# INLINE runElabM #-}

-- | Allocate a new memory index in either the local or global memory pool.
allocMem :: (MonadState ElabState m, MonadReader ElabEnv m) => m MemIndex
allocMem = do
    env <- ask
    if eeInSubprog env
        then state $ \st ->
            let !idx = esNextLocalMem st
             in (idx, setEsNextLocalMem (idx - 1) st)
        else state $ \st ->
            let !idx = esNextMem st
             in (idx, setEsNextMem (idx + 1) st)
{-# INLINE allocMem #-}
{-# SPECIALIZE allocMem :: ElabM MemIndex #-}

-- | Allocate N contiguous memory indices in either the local or global memory pool.
-- Returns the base index such that base, base + 1, ..., base + n - 1 are all allocated.
allocMemN :: (MonadState ElabState m, MonadReader ElabEnv m) => Int -> m MemIndex
allocMemN n
    | n <= 1 = allocMem
    | otherwise = do
        env <- ask
        if eeInSubprog env
            then state $ \st ->
                let !idx = esNextLocalMem st
                 in (idx, setEsNextLocalMem (idx - n) st)
            else state $ \st ->
                let !idx = esNextMem st
                 in (idx, setEsNextMem (idx + n) st)
{-# INLINE allocMemN #-}
{-# SPECIALIZE allocMemN :: Int -> ElabM MemIndex #-}

-- | Record static 'TypeTag' and optional bit width for an elaborated register.
recordRegMeta :: MonadState ElabState m => MemIndex -> ST.VType -> m ()
recordRegMeta !idx vt = do
    let !tag = vtypeToTypeTag vt
        !mWidth = vtypeStaticWidth vt
    modify' $ overIrState $ \ir ->
        ir
            { irRegTypes = IM.insert idx tag (irRegTypes ir)
            , irRegWidths = maybe (irRegWidths ir) (\w -> IM.insert idx w (irRegWidths ir)) mWidth
            }
{-# INLINE recordRegMeta #-}
{-# SPECIALIZE recordRegMeta :: MemIndex -> ST.VType -> ElabM () #-}

-- | Compute the slot index for a given field offset from a base memory index.
-- In global scope (base >= 0), slots advance positively: base + off.
-- In local scope (base < 0), physical offsets advance with increasing absolute value: base - off.
slotOffset :: MemIndex -> Int -> MemIndex
slotOffset base off
    | base >= 0 = base + off
    | otherwise = base - off
{-# INLINE slotOffset #-}

-- | Emit a generated instruction into the current elaboration context.
emit :: MonadState ElabState m => Instr -> m ()
emit i = modify' $ \s -> setEsInstrs (i : esInstrs s) s
{-# INLINE emit #-}
{-# SPECIALIZE emit :: Instr -> ElabM () #-}

-- | Gather emitted instructions during a scoped elaboration action.
gatherInstrs :: MonadState ElabState m => m a -> m (a, [Instr])
gatherInstrs action = do
    oldInstrs <- gets esInstrs
    modify' (setEsInstrs [])
    res <- action
    instrs <- gets (reverse . esInstrs)
    modify' (setEsInstrs oldInstrs)
    return (res, instrs)
{-# INLINE gatherInstrs #-}

-- | Allocate a memory index and emit a 'LoadConst' instruction into the current context.
emitConst :: (MonadState ElabState m, MonadReader ElabEnv m) => Value -> m MemIndex
emitConst val = do
    idx <- allocMem
    emit (LoadConst val idx)
    return idx
{-# INLINE emitConst #-}
{-# SPECIALIZE emitConst :: Value -> ElabM MemIndex #-}

-- | Construct an empty, default elaboration environment.
emptyEnv :: ElabEnv
emptyEnv =
    ElabEnv [] [] False (AST.SrcSpan (AST.SrcLoc 0 0) (AST.SrcLoc 0 0)) "" False Nothing Nothing

-- | Construct an empty, default elaboration state.
emptyState :: ElabState
emptyState =
    ElabState
        { nameEnv =
            NameEnvState
                { neEnv = Map.empty
                , neAliases = Map.empty
                , neStaticEnv = Map.empty
                , neTypeEnv = Map.empty
                , neSubprogEnv = Map.empty
                , neSubprogDefs = Map.empty
                , neObjTypes = Map.empty
                , neSubtypes = Map.empty
                , neGlobalEnv = Map.empty
                , neGlobalIndex = IM.empty
                , neAttributes = Map.empty
                }
        , unitEnv =
            UnitEnvState
                { uePkgInsts = Map.empty
                , ueMergedAllPkgs = Nothing
                , ueEntities = Map.empty
                , uePackages = Map.empty
                , uePackageBodies = Map.empty
                , ueArchs = Map.empty
                , ueConfigs = Map.empty
                , ueContexts = Map.empty
                , ueEntityCtxItems = Map.empty
                , ueArchCtxItems = Map.empty
                , ueCompConfigs = Map.empty
                , ueUnitFilePaths = Map.empty
                , uePkgFilePaths = Map.empty
                }
        , protectedEnv =
            ProtectedEnvState
                { peProtectedBodies = Map.empty
                , peProtectedSubprogs = Map.empty
                , peProtectedInstances = Map.empty
                , peProtectedEnvs = Map.empty
                }
        , irState =
            IrState
                { irNextMem = 0
                , irNextProc = 0
                , irInstrs = []
                , irProcesses = []
                , irNextLocalMem = -1
                , irDrivers = IM.empty
                , irQuantities = []
                , irNatures = Map.empty
                , irBranches = []
                , irDAEs = []
                , irBranchDAEs = []
                , irNodePotentials = Map.empty
                , irNodeContribs = Map.empty
                , irLimits = []
                , irSlewDescs = []
                , irRampDescs = []
                , irZtfDescs = []
                , irAcSources = []
                , irDotCanonical = IM.empty
                , irDomainReg = -1
                , irFreqReg = -1
                , irRefTerminals =
                    [ "ground"
                    , "electrical_ref"
                    , "energy_ref"
                    , "thermal_ref"
                    , "translational_ref"
                    , "translational_v_ref"
                    , "rotational_ref"
                    , "rotational_v_ref"
                    , "magnetic_ref"
                    , "fluidic_ref"
                    , "radiant_ref"
                    ]
                , irSignalStructure = Map.empty
                , irProjectedValues = Map.empty
                , irProjectedFlagSlots = []
                , irProjectedElements = Map.empty
                , irInitialValues = Map.empty
                , irRegTypes = IM.empty
                , irRegWidths = IM.empty
                }
        , cacheState =
            CacheState
                { csSubprogIR = Map.empty
                , csNextSubprogId = 0
                , csExpectedType = Nothing
                , csExprTypeCache = Map.empty
                , csResolutionsMap = Map.empty
                , csStaticControl = Nothing
                , csReturnIdx = Nothing
                , csReturnType = Nothing
                , csFileInfos = IM.empty
                , csTraceMap = []
                , csTracePaths = Set.empty
                , csTraceCfg = TraceNone
                , csResolutions = Map.empty
                , csTerminals = Map.empty
                , csSubprogResolveCache = Map.empty
                , csInferTypeCache = Map.empty
                }
        }
