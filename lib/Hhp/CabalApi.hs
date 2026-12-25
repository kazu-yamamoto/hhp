{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Hhp.CabalApi (
    getCompilerOptions,
    parseCabalFile,
    cabalAllBuildInfo,
    cabalAllBuildInfo',
    cabalDependPackages,
    cabalSourceDirs,
    cabalAllTargets,
    getHsSourceDir,
) where

import Distribution.Compiler (AbiTag (NoAbiTag), unknownCompilerInfo)
import Distribution.ModuleName (ModuleName, toFilePath)
import Distribution.Package (Dependency (Dependency))
import qualified Distribution.Package as C
import Distribution.PackageDescription (
    BuildInfo,
    Executable (..),
    PackageDescription,
    TestSuite,
    TestSuiteInterface (..),
 )
import qualified Distribution.PackageDescription as P
import Distribution.PackageDescription.Configuration (finalizePD)
import Distribution.Simple.Compiler (CompilerFlavor (..), CompilerId (..))
import Distribution.Simple.Program (ghcProgram)
import Distribution.Simple.Program.Types (programFindVersion, programName)
import Distribution.System (buildPlatform)
import Distribution.Text (display)
import Distribution.Verbosity (silent)
import Distribution.Version (Version)
#if MIN_VERSION_Cabal(3,8,0)
import Distribution.Simple.PackageDescription (readGenericPackageDescription)
#else
import Distribution.PackageDescription.Parsec (readGenericPackageDescription)
#endif
import Distribution.Types.ComponentRequestedSpec (defaultComponentRequestedSpec)
import Distribution.Types.Flag (mkFlagAssignment, mkFlagName)
import Distribution.Types.LibraryName (libraryNameString)
import Distribution.Types.PackageName (unPackageName)
#if MIN_VERSION_Cabal(3,6,0)
import Distribution.Utils.Path (getSymbolicPath, SymbolicPath)
#endif
#if MIN_VERSION_Cabal(3,14,0)
import qualified Distribution.Utils.Path as Path
#endif

import GHC.Utils.Monad (liftIO)

import Control.Exception (throwIO)
import Control.Monad (filterM, when)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe, maybeToList)
import Data.Set (fromList, toList)
import System.Directory (doesDirectoryExist, doesFileExist, getModificationTime)
import System.Environment (lookupEnv)
import System.FilePath (
    dropExtension,
    dropTrailingPathSeparator,
    makeRelative,
    normalise,
    splitDirectories,
    takeDirectory,
    takeFileName,
    (</>),
 )

import Hhp.GhcPkg
import Hhp.Plan
import Hhp.Types

----------------------------------------------------------------

-- | Getting necessary 'CompilerOptions' from three information sources.
getCompilerOptions
    :: [GHCOption]
    -> Cradle
    -> PackageDescription
    -> Maybe FilePath
    -> IO CompilerOptions
getCompilerOptions ghcopts cradle pkgDesc hsFile = do
    -- IOException lets callers go without the cabal file.
    when (null components) $ throwIO $ userError $ cfile ++ " has no components"
    dist <- findDistDir rdir pkgDesc $ map fst components
    -- Libraries are also loaded from their sources.
    genDirs <- concat <$> mapM (generatedDirs dist . fst) components
    let (comp, binfo) =
            maybe (unsafeHead "getCompilerOptions" components) snd $
                findComponent cradle pkgDesc hsFile
    macroDirs <- generatedDirs dist comp
    mplan <- planDeps dist pkgDesc comp $ map fst components
    let idirs = includeDirectories rdir wdir $ cabalSourceDirs buildInfos ++ genDirs
    case mplan of
        Just (PlanDeps dbs uids) -> do
            gopts <- getGHCOptions ghcopts (GlobalDb : map PackageDb dbs) macroDirs binfo
            return $ CompilerOptions gopts idirs [] uids
        Nothing -> do
            gopts <- getGHCOptions ghcopts (cradlePkgDbStack cradle) macroDirs binfo
            dbPkgs <- ghcPkgListEx (cradlePkgDbStack cradle)
            return $ CompilerOptions gopts idirs (depPkgs dbPkgs) []
  where
    wdir = cradleCurrentDir cradle
    rdir = cradleRootDir cradle
    cfile = fromMaybe "error getCompilerOptions" $ cradleCabalFile cradle
    thisPkg = dropExtension $ takeFileName cfile
    components = componentsFor cradle pkgDesc hsFile
    buildInfos = map snd components
    depPkgs ps =
        attachPackageIds ps $
            removeThem (problematicPackages ++ [thisPkg]) $
                cabalDependPackages buildInfos

----------------------------------------------------------------
-- Dependent packages

removeThem :: [PackageBaseName] -> [PackageBaseName] -> [PackageBaseName]
removeThem badpkgs = filter (`notElem` badpkgs)

problematicPackages :: [PackageBaseName]
problematicPackages =
    [ "base-compat" -- providing "Prelude"
    ]

attachPackageIds :: [Package] -> [PackageBaseName] -> [Package]
attachPackageIds pkgs = mapMaybe (`lookup3` pkgs)

lookup3 :: Eq a => a -> [(a, b, c)] -> Maybe (a, b, c)
lookup3 _ [] = Nothing
lookup3 k (t@(a, _, _) : ls)
    | k == a = Just t
    | otherwise = lookup3 k ls

----------------------------------------------------------------
-- Include directories for modules

includeDirectories :: FilePath -> FilePath -> [FilePath] -> [FilePath]
includeDirectories cdir wdir dirs = uniqueAndSort (extdirs ++ [cdir, wdir])
  where
    extdirs = map expand dirs
    expand "." = cdir
    expand subdir = cdir </> subdir

-- | Where files are generated.
data DistDir
    = -- | "dist" of "cabal v1-build" and Setup.hs
      DistV1 FilePath
    | -- | The package directory in "dist-newstyle" of "cabal build"
      DistV2 FilePath

-- | Finding the directory for generated files.
--   If both "dist" and "dist-newstyle" exist, the one configured later is used.
findDistDir :: FilePath -> PackageDescription -> [ComponentName] -> IO DistDir
findDistDir rdir pd cnames = do
    mv2 <- findDistV2 rdir pd
    case mv2 of
        Nothing -> return $ DistV1 v1
        Just v2 -> do
            t1 <- configuredTime [v1]
            t2 <-
                configuredTime
                    [d </> opt | c <- cnames, let d = v2 </> componentDir c, opt <- optDirs]
            return $ if t1 > t2 then DistV1 v1 else DistV2 v2
  where
    v1 = rdir </> "dist"
    configuredTime dirs = do
        files <- filterM doesFileExist $ map (</> "setup-config") dirs
        times <- mapM getModificationTime files
        return $ if null times then Nothing else Just $ maximum times

-- | "dist-newstyle" is in a parent directory if "cabal.project" is there.
findDistV2 :: FilePath -> PackageDescription -> IO (Maybe FilePath)
findDistV2 rdir pd = do
    ver <- getGHC
    let sub =
            "dist-newstyle"
                </> "build"
                </> display buildPlatform
                </> ("ghc-" ++ display ver)
                </> display (P.package pd)
    listToMaybe <$> filterM doesDirectoryExist (map (</> sub) $ ancestors rdir)
  where
    ancestors dir
        | dir == dir' = [dir]
        | otherwise = dir : ancestors dir'
      where
        dir' = takeDirectory dir

-- | Packages in the cabal store are found only if "dist-newstyle" is used.
planDeps
    :: DistDir
    -> PackageDescription
    -> ComponentName
    -> [ComponentName]
    -> IO (Maybe PlanDeps)
planDeps (DistV1 _) _ _ _ = return Nothing
planDeps (DistV2 dir) pd target cnames = do
    ver <- getGHC
    getPlanDeps top ("ghc-" ++ display ver) pkg (planName target) $
        map planName cnames
  where
    -- dist-newstyle/build/<platform>/ghc-<version>/<package>
    top = iterate takeDirectory dir !! 4
    pkg = unPackageName $ C.pkgName $ P.package pd
    planName cname = case cname of
        MainLib -> "lib"
        SubLib n -> "lib:" ++ n
        Exe n -> "exe:" ++ n
        Test n -> "test:" ++ n
        Bench n -> "bench:" ++ n

-- | Directories which depend on the optimization level.
optDirs :: [FilePath]
optDirs = ["", "noopt", "opt"]

-- | The directory of a component in the package directory of "dist-newstyle".
componentDir :: ComponentName -> FilePath
componentDir cname = case cname of
    MainLib -> ""
    SubLib n -> "l" </> n
    Exe n -> "x" </> n
    Test n -> "t" </> n
    Bench n -> "b" </> n

componentName :: ComponentName -> String
componentName cname = case cname of
    MainLib -> ""
    SubLib n -> n
    Exe n -> n
    Test n -> n
    Bench n -> n

-- | Existing directories which contain generated files of the component.
generatedDirs :: DistDir -> ComponentName -> IO [FilePath]
generatedDirs dist cname = filterM doesDirectoryExist $ case dist of
    DistV1 dir -> dirs (dir </> "build" </> name) ++ [dir </> "build" </> "autogen"]
    DistV2 dir ->
        concat
            [ dirs (dir </> componentDir cname </> opt </> "build" </> name) | opt <- optDirs
            ]
  where
    name = componentName cname
    dirs build = [build, build </> (name ++ "-tmp"), build </> "autogen"]

----------------------------------------------------------------

-- | Parsing a cabal file and returns 'PackageDescription'.
--   'IOException' is thrown if parsing fails.
parseCabalFile :: FilePath -> IO PackageDescription
parseCabalFile file = do
    cid <- getGHCId
    let cid' = unknownCompilerInfo cid NoAbiTag
    epgd <- readPackageDescription file
    flags <- getFlags
    case toPkgDesc cid' flags epgd of
        Left deps -> throwIO $ userError $ show deps ++ " are not installed"
        Right (pd, _) ->
            if nullPkg pd
                then throwIO $ userError $ file ++ " is broken"
                else return pd
  where
    envFlags = do
        let parseF [] = []
            parseF ccs@(c : cs)
                | c == '-' = [(mkFlagName cs, False)]
                | otherwise = [(mkFlagName ccs, True)]
        maybe [] (concatMap parseF . words) `fmap` lookupEnv "HHP_CABAL_FLAGS"
    getFlags = mkFlagAssignment <$> envFlags
    nullPkg pd = unPackageName (C.pkgName (P.package pd)) == ""
    toPkgDesc cid flags =
        finalizePD flags defaultComponentRequestedSpec (const True) buildPlatform cid []

----------------------------------------------------------------

getGHCOptions
    :: [GHCOption] -> [GhcPkgDb] -> [FilePath] -> BuildInfo -> IO [GHCOption]
getGHCOptions ghcopts dbStack macroDirs binfo = do
    cabalCpp <- cabalCppOptions macroDirs
    let cpps = map ("-optP" ++) $ P.cppOptions binfo ++ cabalCpp
    return $ ghcopts ++ pkgDb ++ exts ++ [lang] ++ libs ++ libDirs ++ cpps
  where
    pkgDb = ghcDbStackOpts dbStack
    lang = maybe "-XHaskell98" (("-X" ++) . display) $ P.defaultLanguage binfo
    libDirs = map ("-L" ++) $ extLibDirs binfo
    exts = map (("-X" ++) . display) $ P.usedExtensions binfo
    libs = map ("-l" ++) $ P.extraLibs binfo

cabalCppOptions :: [FilePath] -> IO [String]
cabalCppOptions dirs = do
    macros <- filterM doesFileExist $ map (</> "cabal_macros.h") dirs
    return $ case macros of
        [] -> []
        macro : _ -> ["-include", macro]

----------------------------------------------------------------

data ComponentName
    = MainLib
    | SubLib String
    | Exe String
    | Test String
    | Bench String

type Component = (ComponentName, BuildInfo)

-- | Extracting all 'BuildInfo' for libraries, executables, tests and benchmarks.
cabalAllBuildInfo
    :: Cradle -> PackageDescription -> Maybe FilePath -> [BuildInfo]
cabalAllBuildInfo cradle pd mHsFile = map snd $ componentsFor cradle pd mHsFile

-- | Extracting all 'BuildInfo' regardless of files.
cabalAllBuildInfo'
    :: PackageDescription -> [BuildInfo]
cabalAllBuildInfo' = map snd . allComponents

-- | Libraries and the components containing the file.
componentsFor :: Cradle -> PackageDescription -> Maybe FilePath -> [Component]
componentsFor _ pd Nothing = allComponents pd
componentsFor cradle pd (Just hsFile) =
    libComponents pd
        ++ filter (any (`contains` dir) . sourceDirs . snd) (extraComponents pd)
  where
    dir = takeRelativePath cradle hsFile

allComponents :: PackageDescription -> [Component]
allComponents pd = libComponents pd ++ extraComponents pd

libComponents :: PackageDescription -> [Component]
libComponents pd =
    [(MainLib, P.libBuildInfo l) | l <- maybeToList $ P.library pd]
        ++ [(SubLib $ libName l, P.libBuildInfo l) | l <- P.subLibraries pd]
  where
    libName = maybe "" display . libraryNameString . P.libName

extraComponents :: PackageDescription -> [Component]
extraComponents pd = exes ++ tests ++ benches
  where
    exes = [(Exe $ display $ P.exeName e, P.buildInfo e) | e <- P.executables pd]
    tests = [(Test $ display $ P.testName t, P.testBuildInfo t) | t <- P.testSuites pd]
    benches =
        [ (Bench $ display $ P.benchmarkName b, P.benchmarkBuildInfo b)
        | b <- P.benchmarks pd
        ]

-- | The source directory which contains the file.
--   Files with the same result are compiled with the same options.
getHsSourceDir
    :: Cradle -> PackageDescription -> Maybe FilePath -> Maybe FilePath
getHsSourceDir cradle pd mHsFile = fst <$> findComponent cradle pd mHsFile

-- | Finding the component whose source directory is the closest to the file.
--   Libraries are preferred if two or more components share the directory.
findComponent
    :: Cradle
    -> PackageDescription
    -> Maybe FilePath
    -> Maybe (FilePath, Component)
findComponent _ _ Nothing = Nothing
findComponent cradle pd (Just hsFile) = case candidates of
    [] -> Nothing
    c : cs -> Just $ snd $ foldl closer c cs
  where
    dir = takeRelativePath cradle hsFile
    candidates =
        [ (length $ splitDir d, (d, c))
        | c <- allComponents pd
        , d <- sourceDirs $ snd c
        , d `contains` dir
        ]
    closer x y
        | fst y > fst x = y
        | otherwise = x

-- | Cabal uses the package root if hs-source-dirs is not specified.
sourceDirs :: BuildInfo -> [FilePath]
sourceDirs b = case P.hsSourceDirs b of
    [] -> ["."]
    ds -> map toPath ds

-- | Comparing by path components: "src" does not contain "src-exe".
contains :: FilePath -> FilePath -> Bool
contains dir fn = splitDir dir `isPrefixOf` splitDir fn

splitDir :: FilePath -> [FilePath]
splitDir = filter (/= ".") . splitDirectories . dropTrailingPathSeparator . normalise

-- | The directory of a file, relative to the project root.
takeRelativePath :: Cradle -> FilePath -> FilePath
takeRelativePath cradle fn =
    takeDirectory $
        makeRelative (cradleRootDir cradle) $
            cradleCurrentDir cradle </> fn

----------------------------------------------------------------

-- | Extracting package names of dependency.
cabalDependPackages :: [BuildInfo] -> [PackageBaseName]
cabalDependPackages bis = uniqueAndSort pkgs
  where
    pkgs = map getDependencyPackageName $ concatMap P.targetBuildDepends bis
    getDependencyPackageName (Dependency pkg _ _) = unPackageName pkg

----------------------------------------------------------------

-- | Extracting include directories for modules.
cabalSourceDirs :: [BuildInfo] -> [IncludeDir]
cabalSourceDirs bis = uniqueAndSort $ concatMap (map toPath . P.hsSourceDirs) bis

----------------------------------------------------------------

uniqueAndSort :: [String] -> [String]
uniqueAndSort = toList . fromList

----------------------------------------------------------------

getGHCId :: IO CompilerId
getGHCId = CompilerId GHC <$> getGHC

getGHC :: IO Version
getGHC = do
    mv <- programFindVersion ghcProgram silent (programName ghcProgram)
    case mv of
        Nothing -> throwIO $ userError "ghc not found"
        Just v -> return v

----------------------------------------------------------------

-- | Extracting all 'Module' 'FilePath's for libraries, executables,
-- tests and benchmarks.
cabalAllTargets
    :: PackageDescription -> IO ([String], [String], [String], [String])
cabalAllTargets pd = do
    exeTargets <- mapM getExecutableTarget $ P.executables pd
    testTargets <- mapM getTestTarget $ P.testSuites pd
    return (libTargets, concat exeTargets, concat testTargets, benchTargets)
  where
    lib = maybe [] P.explicitLibModules $ P.library pd

    libTargets = map toModuleString lib
    benchTargets = map toModuleString $ concatMap P.benchmarkModules $ P.benchmarks pd
    toModuleString :: ModuleName -> String
    toModuleString mn = fromFilePath $ toFilePath mn

    fromFilePath :: FilePath -> String
    fromFilePath fp = map (\c -> if c == '/' then '.' else c) fp

    getTestTarget :: TestSuite -> IO [String]
    getTestTarget ts =
        case P.testInterface ts of
            (TestSuiteExeV10 _ filePath) -> do
                let maybeTests =
                        [ p <//> e
                        | p <- P.hsSourceDirs $ P.testBuildInfo ts
                        , e <- [filePath]
                        ]
                liftIO $ filterM doesFileExist maybeTests
            (TestSuiteLibV09 _ moduleName) -> return [toModuleString moduleName]
            (TestSuiteUnsupported _) -> return []

    getExecutableTarget :: Executable -> IO [String]
    getExecutableTarget exe = do
        let maybeExes =
                [ p <//> e
                | p <- P.hsSourceDirs $ P.buildInfo exe
                , e <- [P.modulePath exe]
                ]
        liftIO $ filterM doesFileExist maybeExes

#if MIN_VERSION_Cabal(3,14,0)
(<//>) :: SymbolicPath Path.Pkg (Path.Dir Path.Source)
       -> Path.RelativePath Path.Source Path.File
       -> FilePath
dir <//> file = toPath (dir Path.</> file)
#else
(<//>) :: SymbolicPath from to -> FilePath -> FilePath
dir <//> file = toPath dir </> file
#endif

extLibDirs :: BuildInfo -> [FilePath]
#if MIN_VERSION_Cabal(3,14,0)
extLibDirs = map getSymbolicPath . P.extraLibDirs
#else
extLibDirs = P.extraLibDirs
#endif

#if MIN_VERSION_Cabal(3,6,0)
toPath :: SymbolicPath from to -> FilePath
toPath = getSymbolicPath
#else
toPath :: String -> String
toPath = id
#endif

readPackageDescription :: FilePath -> IO P.GenericPackageDescription
#if MIN_VERSION_Cabal(3,14,0)
readPackageDescription = readGenericPackageDescription silent Nothing . Path.makeSymbolicPath
#else
readPackageDescription = readGenericPackageDescription silent
#endif
