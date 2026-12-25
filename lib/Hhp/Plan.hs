-- | Dependencies resolved by "cabal build".
module Hhp.Plan (
    PlanDeps (..),
    getPlanDeps,
    getPlanDeps',
) where

import Control.Exception (IOException, evaluate, try)
import Control.Monad (filterM)
import Data.List (nub)
import Data.Maybe (catMaybes, mapMaybe)
import System.Directory (
    XdgDirectory (XdgState),
    doesDirectoryExist,
    doesFileExist,
    getAppUserDataDirectory,
    getXdgDirectory,
 )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hGetContents, hSetEncoding, utf8, withFile)

import Hhp.Json
import Hhp.Types

data PlanDeps = PlanDeps
    { planPackageDbs :: [FilePath]
    , planUnitIds :: [PackageId]
    }
    deriving (Eq, Show)

-- | Reading dependencies from "plan.json" in "dist-newstyle".
--   'Nothing' is returned if the plan cannot be used for the component.
getPlanDeps
    :: FilePath
    -- ^ The path to "dist-newstyle"
    -> String
    -- ^ The compiler (e.g. \"ghc-9.12.5\")
    -> PackageBaseName
    -> String
    -- ^ The target component (e.g. \"exe:foo\")
    -> [String]
    -- ^ Components to be loaded
    -> IO (Maybe PlanDeps)
getPlanDeps dist ghc pkg target comps = do
    stores <- storeDirs
    getPlanDeps' stores dist ghc pkg target comps

-- | 'getPlanDeps' with store directories.
getPlanDeps'
    :: [FilePath]
    -> FilePath
    -> String
    -> PackageBaseName
    -> String
    -> [String]
    -> IO (Maybe PlanDeps)
getPlanDeps' stores dist ghc pkg target comps = do
    ejson <- try $ readUtf8 $ dist </> "cache" </> "plan.json"
    case ejson :: Either IOException String of
        Right str
            | Just plan <- parseJSON str
            , stringField "compiler-id" plan == Just ghc
            , deps <- componentDeps plan pkg
            , Just _ <- lookup target deps ->
                Just <$> resolve plan (nub $ concat $ mapMaybe (`lookup` deps) comps)
        _ -> return Nothing
  where
    resolve plan ids = do
        let abi = maybe [] (\a -> [ghc ++ "-" ++ a]) $ stringField "compiler-abi" plan
            names = abi ++ [ghc]
        dbs <-
            filterM doesDirectoryExist $
                [s </> n </> "package.db" | s <- stores, n <- names]
                    ++ [dist </> "packagedb" </> n | n <- names]
        found <- catMaybes <$> mapM (findUnit dbs $ preExisting plan) ids
        return $ PlanDeps dbs found
    -- GHC refuses to start if a unit is not registered yet.
    findUnit dbs globals uid
        | uid `elem` globals = return $ Just uid
        | otherwise = do
            files <- filterM doesFileExist [db </> (uid ++ ".conf") | db <- dbs]
            return $ if null files then Nothing else Just uid

units :: JSON -> [JSON]
units plan = case field "install-plan" plan of
    Just (JArray us) -> us
    _ -> []

preExisting :: JSON -> [PackageId]
preExisting plan =
    [ uid
    | u <- units plan
    , stringField "type" u == Just "pre-existing"
    , Just uid <- [stringField "id" u]
    ]

-- | Components of the local package and their dependencies.
--   The package itself is excluded since it is loaded from sources.
componentDeps :: JSON -> PackageBaseName -> [(String, [PackageId])]
componentDeps plan pkg =
    [(name, filter (`notElem` selfIds) ids) | u <- selfs, (name, ids) <- deps u]
  where
    selfs =
        [ u
        | u <- units plan
        , stringField "pkg-name" u == Just pkg
        , stringField "style" u == Just "local"
        ]
    selfIds = mapMaybe (stringField "id") selfs
    deps u = case (stringField "component-name" u, field "components" u) of
        (Just name, _) -> [(name, stringsField "depends" u)]
        (_, Just (JObject cs)) -> [(name, stringsField "depends" c) | (name, c) <- cs]
        _ -> []

-- | Default directories of the cabal store.
storeDirs :: IO [FilePath]
storeDirs = do
    env <- maybe [] (\d -> [d </> "store"]) <$> lookupEnv "CABAL_DIR"
    dot <- getAppUserDataDirectory "cabal"
    xdg <- getXdgDirectory XdgState "cabal"
    return $ env ++ [dot </> "store", xdg </> "store"]

readUtf8 :: FilePath -> IO String
readUtf8 file = withFile file ReadMode $ \h -> do
    hSetEncoding h utf8
    str <- hGetContents h
    _ <- evaluate $ length str
    return str
