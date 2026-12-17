{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Zeno.Library
-- Description : External VHDL library discovery, ordering, and loading
-- Copyright   : (c) Tom Dixon, 2026
-- License     : Apache-2.0
-- Maintainer  : tomgdixon@gmail.com
--
-- Resolves external pure-VHDL libraries along configurable search paths
-- (@-L@ \/ @--lib-path@, @./.zeno/libs@, @ZENO_LIB_PATH@, user data dirs, and
-- system share dirs), orders compilation units within discovered libraries, and
-- loads transitive library dependencies before semantic analysis.
module Zeno.Library
    ( -- * Types
      LibSearchEntry (..)
    , LibraryLoadError (..)

      -- * Search Path Configuration
    , parseLibPathArg
    , splitSearchPath
    , getDefaultLibSearchPaths
    , resolveLibSearchPaths

      -- * Discovery, Inspection & Ordering
    , findLibraryDir
    , extractReferencedLibs
    , orderLibraryUnits
    , orderLibrarySegments

      -- * Transitive Loading
    , loadReferencedLibraries
    )
where

import Control.Monad (foldM)
import Data.Char (isAlphaNum, toLower)
import Data.List (foldl', sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
-- External libraries
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Traversable (mapM)
import System.Directory
    ( doesDirectoryExist
    , getDirectoryContents
    )
import System.Environment (lookupEnv)
import System.Info (os)
-- Standard libraries
import Prelude hiding (mapM, mapM_)

-- Zeno modules
import Zeno.Frontend
    ( DesignUnit (..)
    , FrontendError (..)
    , Ident
    , Located (..)
    , ParsedUnit (..)
    , parseSourceFile
    )
import Zeno.Frontend.AST
    ( ContextItem (..)
    , InstUnit (..)
    , Name (NAnnotated, NSelected, NSimple)
    , designUnitInstUnits
    , foldDesignUnitSelectedNames
    , nameToIdent
    )

-- | A configured entry on the VHDL library search path.
data LibSearchEntry
    = -- | Directory containing library subdirectories named after logical libraries.
      LibSearchDir !FilePath
    | -- | Explicit mapping from a logical library name to a specific directory.
      LibExplicitDir !Ident !FilePath
    deriving (Show, Eq)

-- | Errors encountered while discovering or parsing an external VHDL library.
data LibraryLoadError
    = -- | Lexical or syntax error inside a library VHDL source file.
      LibFrontendError !FrontendError
    | -- | Missing file or manifest entry while loading a library.
      LibIOError !FilePath !String
    deriving (Show)

-- | Platform search-path list separator (@\';\'@ on Windows, @\':\'@ elsewhere).
pathListSep :: Char
pathListSep
    | os == "mingw32" = ';'
    | otherwise = ':'

-- | Platform directory separator character.
pathSep :: Char
pathSep
    | os == "mingw32" = '\\'
    | otherwise = '/'

-- | Split a search-path environment variable string into non-empty entries.
splitSearchPath :: String -> [FilePath]
splitSearchPath [] = []
splitSearchPath str =
    filter (not . null) (go str)
    where
        go [] = []
        go s =
            let (seg, rest) = break (== pathListSep) s
             in seg : case rest of
                    [] -> []
                    (_ : rs) -> go rs

-- | Join a parent directory and a child relative path cleanly.
joinPath :: FilePath -> FilePath -> FilePath
joinPath "" child = child
joinPath dir "" = dir
joinPath dir child
    | isAbsPath child = child
    | otherwise = stripTrailing dir ++ [pathSep] ++ stripLeading child
    where
        isAbsPath (c : _) = c == '/' || c == '\\'
        isAbsPath [] = False
        stripTrailing p = case reverse p of
            (c : cs) | c == '/' || c == '\\' -> reverse cs
            _ -> p
        stripLeading ('.' : '/' : rest) = stripLeading rest
        stripLeading ('.' : '\\' : rest) = stripLeading rest
        stripLeading ('/' : rest) = stripLeading rest
        stripLeading ('\\' : rest) = stripLeading rest
        stripLeading s = s

-- | Parse a @-L@ \/ @--lib-path@ \/ @ZENO_LIB_PATH@ entry.
-- Accepts either @\<dir\>@ or @\<libname\>=\<dir\>@.
parseLibPathArg :: String -> LibSearchEntry
parseLibPathArg raw = case break (== '=') raw of
    (lhs, '=' : rhs)
        | isValidLibIdent lhs
        , not (null rhs) ->
            LibExplicitDir (T.toLower (T.pack lhs)) rhs
    _ -> LibSearchDir raw
    where
        isValidLibIdent [] = False
        isValidLibIdent (c : cs) =
            isIdentChar c && all isIdentChar cs
        isIdentChar ch = isAlphaNum ch || ch == '_'

-- | Compute default library search entries from the workspace, @ZENO_LIB_PATH@,
-- user XDG\/home data directories, and system share directories.
getDefaultLibSearchPaths :: IO [LibSearchEntry]
getDefaultLibSearchPaths = do
    mZenoLib <- lookupEnv "ZENO_LIB_PATH"
    mXdgData <- lookupEnv "XDG_DATA_HOME"
    mHome <- lookupEnv "HOME"
    mUserProfile <- lookupEnv "USERPROFILE"
    let envEntries = maybe [] (map parseLibPathArg . splitSearchPath) mZenoLib
        userDataDirs = case mXdgData of
            Just d | not (null d) -> [LibSearchDir (joinPath d "zeno/libs")]
            _ -> case mHome of
                Just h | not (null h) -> [LibSearchDir (joinPath h ".local/share/zeno/libs")]
                _ -> case mUserProfile of
                    Just p | not (null p) -> [LibSearchDir (joinPath p ".local/share/zeno/libs")]
                    _ -> []
        sysDirs
            | os == "mingw32" = []
            | otherwise =
                [ LibSearchDir "/usr/local/share/zeno/libs"
                , LibSearchDir "/usr/share/zeno/libs"
                ]
        localDirs = [LibSearchDir ".zeno/libs"]
    pure (dedupEntries (localDirs ++ envEntries ++ userDataDirs ++ sysDirs))

-- | Prepend explicit CLI entries before default search paths, preserving order.
resolveLibSearchPaths :: [LibSearchEntry] -> IO [LibSearchEntry]
resolveLibSearchPaths cliEntries = do
    defaults <- getDefaultLibSearchPaths
    pure (dedupEntries (cliEntries ++ defaults))

dedupEntries :: [LibSearchEntry] -> [LibSearchEntry]
dedupEntries = go Set.empty
    where
        go _ [] = []
        go seen (e : es)
            | Set.member eKey seen = go seen es
            | otherwise = e : go (Set.insert eKey seen) es
            where
                eKey = case e of
                    LibSearchDir d -> (Nothing, d)
                    LibExplicitDir nm d -> (Just nm, d)

-- | Locate the directory containing a logical library on the search path.
-- Matches directories containing at least one @.vhd@ or @.vhdl@ file.
findLibraryDir :: [LibSearchEntry] -> Ident -> IO (Maybe FilePath)
findLibraryDir entries libName = go entries
    where
        targetLower = T.toLower libName
        targetStr = T.unpack targetLower

        go [] = pure Nothing
        go (LibExplicitDir mappedLib dir : rest)
            | T.toLower mappedLib == targetLower = do
                ok <- isValidLibDir dir
                if ok then pure (Just dir) else go rest
            | otherwise = go rest
        go (LibSearchDir baseDir : rest) = do
            exists <- doesDirectoryExist baseDir
            if not exists
                then go rest
                else do
                    let exactCandidate = joinPath baseDir targetStr
                    exactOk <- isValidLibDir exactCandidate
                    if exactOk
                        then pure (Just exactCandidate)
                        else do
                            mCaseMatch <- findCaseInsensitiveSubdir baseDir targetStr
                            case mCaseMatch of
                                Just dir -> pure (Just dir)
                                Nothing -> go rest

        findCaseInsensitiveSubdir baseDir wantLower = do
            names <- sort <$> getSafeDirContents baseDir
            findMatch names
            where
                findMatch [] = pure Nothing
                findMatch (n : ns)
                    | map toLower n == wantLower = do
                        let cand = joinPath baseDir n
                        ok <- isValidLibDir cand
                        if ok then pure (Just cand) else findMatch ns
                    | otherwise = findMatch ns

        isValidLibDir dir = do
            isDir <- doesDirectoryExist dir
            if not isDir
                then pure False
                else not . null <$> collectVhdlFiles dir

getSafeDirContents :: FilePath -> IO [FilePath]
getSafeDirContents dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then pure []
        else filter (not . isSpecialOrHidden) <$> getDirectoryContents dir
    where
        isSpecialOrHidden "" = True
        isSpecialOrHidden ('.' : _) = True
        isSpecialOrHidden _ = False

collectVhdlFiles :: FilePath -> IO [FilePath]
collectVhdlFiles rootDir = do
    entries <- sort <$> getSafeDirContents rootDir
    concat <$> mapM visit entries
    where
        visit entry = do
            let full = joinPath rootDir entry
            isDir <- doesDirectoryExist full
            if isDir
                then collectVhdlFiles full
                else
                    if isVhdlExt full
                        then pure [full]
                        else pure []

        isVhdlExt p =
            let lower = map toLower p
             in hasSuffix ".vhd" lower || hasSuffix ".vhdl" lower

        hasSuffix suf xs =
            let n = length suf
                m = length xs
             in m >= n && drop (m - n) xs == suf

-- | Extract all distinct lowercased external library identifiers referenced
-- by the given parsed units (in encounter order) using context clauses,
-- package instantiations, configuration bindings, and entity instantiations.
extractReferencedLibs :: [ParsedUnit] -> [Ident]
extractReferencedLibs =
    reverse . snd . foldl' collectUnit (Set.empty, [])
    where
        collectUnit !acc pu = foldl' collectDu acc (puUnits pu)
        collectDu !acc (L _ du) = case du of
            CtxItem (L _ item) -> collectCtx acc item
            ContextDecl _ items -> foldl' (\a (L _ it) -> collectCtx a it) acc items
            PackageInst _ pkgNm _ -> addLibOfSelected acc pkgNm
            ConfigurationDecl _ entNm _ _ ->
                foldl' collectInst (addLibOfSelected acc entNm) (designUnitInstUnits du)
            _ -> foldl' collectInst acc (designUnitInstUnits du)

        collectCtx !acc (LibraryClause idents) = foldl' addRaw acc idents
        collectCtx !acc (UseClause names) = foldl' addLibOfSelected acc names
        collectCtx !acc (ContextRef names) = foldl' addLibOfSelected acc names

        collectInst !acc (InstEntity n _) = addLibOfSelected acc n
        collectInst !acc (InstConfiguration n) = addLibOfSelected acc n
        collectInst !acc _ = acc

        addRaw (!seen, !out) ident =
            let l = T.toLower ident
             in if Set.member l seen then (seen, out) else (Set.insert l seen, l : out)

        addLibOfSelected !acc rawName = case leftmostSelectedLib rawName of
            Just libId -> addRaw acc libId
            Nothing -> acc

        leftmostSelectedLib rawName = case peel rawName of
            NSelected p _ -> Just (headIdent p)
            _ -> Nothing
            where
                peel (NAnnotated _ x) = peel x
                peel x = x
                headIdent (NAnnotated _ x) = headIdent x
                headIdent (NSimple i) = i
                headIdent (NSelected p _) = headIdent p
                headIdent _ = ""

-- | Unit dependency key within a single library.
data DepKey
    = KeyPkg !Ident
    | KeyEnt !Ident
    | KeyCtx !Ident
    | KeyCfg !Ident
    deriving (Show, Eq, Ord)

-- | Split a parsed file into individual VHDL design units, keeping each run of
-- preceding context items attached to the following primary or secondary unit.
splitDesignUnitBundles :: ParsedUnit -> [ParsedUnit]
splitDesignUnitBundles pu@(ParsedUnit path src us)
    | null us = [pu]
    | otherwise = go [] us
    where
        go ctxAcc []
            | null ctxAcc = []
            | otherwise = [ParsedUnit path src (reverse ctxAcc)]
        go ctxAcc (u@(L _ (CtxItem _)) : rest) =
            go (u : ctxAcc) rest
        go ctxAcc (u : rest) =
            ParsedUnit path src (reverse ctxAcc ++ [u]) : go [] rest

-- | Extract the dot-separated identifier chain of a simple\/selected name.
nameParts :: Name -> [Ident]
nameParts (NAnnotated _ inner) = nameParts inner
nameParts (NSimple i) = [i]
nameParts (NSelected p i) = nameParts p ++ [i]
nameParts _ = []

-- | Shared Kahn topological sort with @(rank, originalIndex)@ priority
-- tie-breaking and deterministic cycle recovery.
topoSortWithRank
    :: Ord k
    => (a -> Int)
    -> (a -> [k])
    -> (a -> [k])
    -> [a]
    -> [a]
topoSortWithRank rankFn providesFn requiresFn items =
    [u | i <- kahnLoop initialReady Set.empty initialInDeg [], Just u <- [Map.lookup i itemMap]]
    where
        indexed = zip [0 :: Int ..] items
        itemMap = Map.fromList indexed
        ranks = Map.fromList [(i, rankFn x) | (i, x) <- indexed]
        rankOf i = Map.findWithDefault 1 i ranks

        providers =
            Map.fromListWith
                (++)
                [ (k, [i])
                | (i, x) <- indexed
                , k <- providesFn x
                ]

        edges =
            Map.fromListWith
                Set.union
                [ (provIdx, Set.singleton reqIdx)
                | (reqIdx, x) <- indexed
                , reqKey <- requiresFn x
                , provIdx <- Map.findWithDefault [] reqKey providers
                , provIdx /= reqIdx
                ]

        initialInDeg =
            foldl'
                ( \acc tos ->
                    foldl' (\m toIdx -> Map.insertWith (+) toIdx (1 :: Int) m) acc (Set.toList tos)
                )
                (Map.fromList [(i, 0 :: Int) | (i, _) <- indexed])
                (Map.elems edges)

        initialReady =
            Set.fromList
                [ (rankOf i, i)
                | (i, deg) <- Map.toList initialInDeg
                , deg == 0
                ]

        kahnLoop ready visited inDeg acc
            | Map.size itemMap == Set.size visited = reverse acc
            | Just ((_, uIdx), ready') <- Set.minView ready =
                stepNode uIdx ready' visited inDeg acc
            | otherwise =
                case pickRemainingCycleNode visited of
                    Nothing -> reverse acc
                    Just uIdx -> stepNode uIdx ready visited inDeg acc

        stepNode uIdx ready visited inDeg acc
            | Set.member uIdx visited = kahnLoop ready visited inDeg acc
            | otherwise =
                let visited' = Set.insert uIdx visited
                    succs = Set.toList (Map.findWithDefault Set.empty uIdx edges)
                    (inDeg', ready') = foldl' decSucc (inDeg, ready) succs
                 in kahnLoop ready' visited' inDeg' (uIdx : acc)
            where
                decSucc (degMap, rdySet) vIdx
                    | Set.member vIdx visited = (degMap, rdySet)
                    | otherwise =
                        let newDeg = max 0 (Map.findWithDefault 0 vIdx degMap - 1)
                            degMap' = Map.insert vIdx newDeg degMap
                            rdySet' =
                                if newDeg == 0
                                    then Set.insert (rankOf vIdx, vIdx) rdySet
                                    else rdySet
                         in (degMap', rdySet')

        pickRemainingCycleNode visited =
            let remaining = [(rankOf i, i) | (i, _) <- indexed, not (Set.member i visited)]
             in case sortBy (comparing fst <> comparing snd) remaining of
                    ((_, i) : _) -> Just i
                    [] -> Nothing

-- | Order parsed units within a library at design-unit granularity so packages,
-- contexts, entities, package bodies, architectures, and dependent units compile
-- in valid dependency order regardless of input file order.
orderLibraryUnits :: Ident -> [ParsedUnit] -> [ParsedUnit]
orderLibraryUnits libName units =
    topoSortWithRank unitRank unitProvides unitRequires bundles
    where
        lowerLib = T.toLower libName
        bundles = concatMap splitDesignUnitBundles units
        knownPkgs =
            Set.fromList
                [ nm
                | pu <- bundles
                , KeyPkg nm <- unitProvides pu
                ]
        hasKnownPkgs = not (Set.null knownPkgs)

        unitRank pu = case puUnits pu of
            [] -> 1
            us
                | all isDeclHeader us -> 0
                | any isArchOrCfg us -> 2
                | otherwise -> 1
            where
                isDeclHeader (L _ PackageDecl{}) = True
                isDeclHeader (L _ ContextDecl{}) = True
                isDeclHeader (L _ CtxItem{}) = True
                isDeclHeader _ = False

                isArchOrCfg (L _ ArchBody{}) = True
                isArchOrCfg (L _ ConfigurationDecl{}) = True
                isArchOrCfg _ = False

        unitProvides pu = concatMap (providesOf . unLoc) (puUnits pu)
            where
                unLoc (L _ x) = x
                providesOf (PackageDecl nm _ _) = [KeyPkg (T.toLower nm)]
                providesOf (EntityDecl nm _ _ _ _) = [KeyEnt (T.toLower nm)]
                providesOf (ContextDecl nm _) = [KeyCtx (T.toLower nm)]
                providesOf (ConfigurationDecl nm _ _ _) = [KeyCfg (T.toLower nm)]
                providesOf _ = []

        unitRequires pu =
            Set.toList (foldl' requiresOf Set.empty (puUnits pu))
            where
                unLoc (L _ x) = x
                requiresOf !acc (L _ du) =
                    let !a1 = structuralReqs acc du
                        !a2 = foldl' reqInstUnit a1 (designUnitInstUnits du)
                     in if hasKnownPkgs
                            then foldDesignUnitSelectedNames addBodyPkg a2 du
                            else a2

                structuralReqs !acc (PackageBody nm _) = Set.insert (KeyPkg (T.toLower nm)) acc
                structuralReqs !acc (ArchBody _ entNm _ _) =
                    Set.insert (KeyEnt (T.toLower entNm)) acc
                structuralReqs !acc (ConfigurationDecl _ entNm _ _) =
                    Set.insert (KeyEnt (T.toLower (nameToIdent entNm))) acc
                structuralReqs !acc (PackageInst _ pkgNm _) = addPkgFromName acc pkgNm
                structuralReqs !acc (CtxItem (L _ item)) = reqCtxItem acc item
                structuralReqs !acc (ContextDecl _ items) =
                    foldl' (\a (L _ it) -> reqCtxItem a it) acc items
                structuralReqs !acc _ = acc

                reqCtxItem !acc (UseClause names) = foldl' addPkgFromUse acc names
                reqCtxItem !acc (ContextRef names) = foldl' addCtxFromRef acc names
                reqCtxItem !acc _ = acc

                peel (NAnnotated _ x) = peel x
                peel x = x

                addKnownPkg !acc pid =
                    let lp = T.toLower pid
                     in if Set.member lp knownPkgs
                            then Set.insert (KeyPkg lp) acc
                            else acc

                addPkgFromUse !acc rawName = case peel rawName of
                    NSelected p1 s1 -> case peel p1 of
                        NSimple libId
                            | isSelfLib libId -> Set.insert (KeyPkg (T.toLower s1)) acc
                            | T.toLower libId `notElem` ["std", "ieee"] ->
                                Set.insert (KeyPkg (T.toLower libId)) acc
                        NSelected p2 pkgId -> case peel p2 of
                            NSimple libId
                                | isSelfLib libId -> Set.insert (KeyPkg (T.toLower pkgId)) acc
                            _ -> acc
                        _ -> case nameParts rawName of
                            (libId : pkgId : _ : _)
                                | isSelfLib libId -> Set.insert (KeyPkg (T.toLower pkgId)) acc
                            (pkgId : _ : _)
                                | T.toLower pkgId `notElem` ["std", "ieee"] ->
                                    Set.insert (KeyPkg (T.toLower pkgId)) acc
                            _ -> acc
                    _ -> acc

                addPkgFromName !acc rawName = case peel rawName of
                    NSimple pkgId -> Set.insert (KeyPkg (T.toLower pkgId)) acc
                    NSelected p pkgId -> case peel p of
                        NSimple libId | isSelfLib libId -> Set.insert (KeyPkg (T.toLower pkgId)) acc
                        _ -> acc
                    _ -> acc

                addBodyPkg !acc rawName = case peel rawName of
                    NSelected p1 _ -> case peel p1 of
                        NSimple pkgId -> addKnownPkg acc pkgId
                        NSelected p2 pkgId -> case peel p2 of
                            NSimple libId | isSelfLib libId -> addKnownPkg acc pkgId
                            _ -> acc
                        _ -> acc
                    _ -> acc

                addCtxFromRef !acc rawName = case peel rawName of
                    NSimple ctxId -> Set.insert (KeyCtx (T.toLower ctxId)) acc
                    NSelected p ctxId -> case peel p of
                        NSimple libId | isSelfLib libId -> Set.insert (KeyCtx (T.toLower ctxId)) acc
                        _ -> acc
                    _ -> acc

                reqInstUnit !acc (InstEntity n _) = addEntFromName acc n
                reqInstUnit !acc (InstConfiguration n) = addCfgFromName acc n
                reqInstUnit !acc _ = acc

                addEntFromName !acc rawName = case peel rawName of
                    NSimple entId -> Set.insert (KeyEnt (T.toLower entId)) acc
                    NSelected p entId -> case peel p of
                        NSimple libId | isSelfLib libId -> Set.insert (KeyEnt (T.toLower entId)) acc
                        _ -> acc
                    _ -> acc

                addCfgFromName !acc rawName = case peel rawName of
                    NSimple cfgId -> Set.insert (KeyCfg (T.toLower cfgId)) acc
                    NSelected p cfgId -> case peel p of
                        NSimple libId | isSelfLib libId -> Set.insert (KeyCfg (T.toLower cfgId)) acc
                        _ -> acc
                    _ -> acc

                isSelfLib libId =
                    let l = T.toLower libId
                     in l == "work" || l == lowerLib

-- | Coalesce CLI @(library, units)@ segments by library name, sort units within
-- each library, and topologically order the libraries by cross-library dependencies.
orderLibrarySegments :: [(Ident, [ParsedUnit])] -> [(Ident, [ParsedUnit])]
orderLibrarySegments rawSegments = case orderedCoalesced of
    [single] -> [single]
    multi -> topoSortWithRank libRank (\(nm, _) -> [nm]) (\(_, us) -> libDeps us) multi
    where
        normalize nm
            | T.null lowerNm || lowerNm == "work" = "work"
            | otherwise = lowerNm
            where
                lowerNm = T.toLower nm

        coalescedMap =
            foldl'
                ( \(idx, acc) (nm, pus) ->
                    let k = normalize nm
                     in case Map.lookup k acc of
                            Just (firstIdx, existing) ->
                                (idx, Map.insert k (firstIdx, existing ++ pus) acc)
                            Nothing -> (idx + 1, Map.insert k (idx, pus) acc)
                )
                (0 :: Int, Map.empty)
                rawSegments

        coalesced =
            map (\(_, nm, pus) -> (nm, pus)) $
                sortBy
                    (comparing (\(i, _, _) -> i))
                    [(i, nm, pus) | (nm, (i, pus)) <- Map.toList (snd coalescedMap)]

        orderedCoalesced =
            [(nm, orderLibraryUnits nm pus) | (nm, pus) <- coalesced]

        libRank ("work", _) = 1
        libRank _ = 0

        libDeps us = filter (/= "work") (extractReferencedLibs us)

-- | Discover and parse all external VHDL libraries referenced transitively by the
-- initial working units along @searchPaths@. Library names listed in
-- @providedLibs@ (e.g. CLI @--work@ targets) are excluded from disk lookup.
-- Returns libraries in dependency order (dependencies before dependents).
-- Libraries not present on the search path are ignored so inline CLI
-- multi-file workflows continue falling back to @work@.
loadReferencedLibraries
    :: [LibSearchEntry]
    -> [Ident]
    -> [ParsedUnit]
    -> IO (Either LibraryLoadError [(Ident, [ParsedUnit])])
loadReferencedLibraries searchPaths providedLibs initialUnits = do
    let builtinLibs = Set.fromList ("std" : "ieee" : "work" : map T.toLower providedLibs)
        initRefs = filter (not . (`Set.member` builtinLibs)) (extractReferencedLibs initialUnits)
    res <- foldM (visitLib builtinLibs) (Right (Set.empty, Set.empty, [])) initRefs
    pure $ fmap (\(_, _, loaded) -> reverse loaded) res
    where
        visitLib
            :: Set.Set Ident
            -> Either LibraryLoadError (Set.Set Ident, Set.Set Ident, [(Ident, [ParsedUnit])])
            -> Ident
            -> IO (Either LibraryLoadError (Set.Set Ident, Set.Set Ident, [(Ident, [ParsedUnit])]))
        visitLib _ (Left err) _ = pure (Left err)
        visitLib builtins (Right state@(visiting, done, loaded)) rawLib
            | Set.member libNm builtins || Set.member libNm visiting || Set.member libNm done =
                pure (Right state)
            | otherwise = do
                mDir <- findLibraryDir searchPaths libNm
                case mDir of
                    Nothing ->
                        pure (Right (visiting, Set.insert libNm done, loaded))
                    Just libDir -> do
                        eUnits <- loadSingleLibraryDir libNm libDir
                        case eUnits of
                            Left err -> pure (Left err)
                            Right units -> do
                                let visiting' = Set.insert libNm visiting
                                    subRefs =
                                        filter
                                            (not . (`Set.member` builtins))
                                            (extractReferencedLibs units)
                                subRes <-
                                    foldM
                                        (visitLib builtins)
                                        (Right (visiting', done, loaded))
                                        subRefs
                                case subRes of
                                    Left err -> pure (Left err)
                                    Right (vis2, done2, loaded2) ->
                                        let visOut = Set.delete libNm vis2
                                            doneOut = Set.insert libNm done2
                                         in pure (Right (visOut, doneOut, (libNm, units) : loaded2))
            where
                libNm = T.toLower rawLib

loadSingleLibraryDir :: Ident -> FilePath -> IO (Either LibraryLoadError [ParsedUnit])
loadSingleLibraryDir libNm libDir = do
    files <- collectVhdlFiles libDir
    eParsed <- parseFiles files
    pure (fmap (orderLibraryUnits libNm) eParsed)
    where
        parseFiles [] = pure (Right [])
        parseFiles (f : fs) = do
            content <- TIO.readFile f
            case parseSourceFile f content of
                Left fe -> pure (Left (LibFrontendError fe))
                Right pu -> do
                    rest <- parseFiles fs
                    pure (fmap (pu :) rest)
