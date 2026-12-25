module Hhp.Check (
    checkSyntax,
    checkSyntaxStatus,
    check,
    expandTemplate,
    expand,
) where

import GHC (DynFlags (..), Ghc)
import GHC.Driver.Session (DumpFlag (Opt_D_dump_splices), dopt_set)
import GHC.Utils.Monad (liftIO)

import Hhp.GHCApi
import Hhp.Logger
import Hhp.Types

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe

----------------------------------------------------------------

-- | Checking syntax of a target file using GHC.
--   Warnings and errors are returned.
checkSyntax
    :: Options
    -> Cradle
    -> [FilePath]
    -- ^ The target files.
    -> IO String
checkSyntax opt cradle files = snd <$> checkSyntaxStatus opt cradle files

-- | Checking syntax of a target file using GHC.
--   'False' is returned with messages if there are errors.
checkSyntaxStatus
    :: Options
    -> Cradle
    -> [FilePath]
    -- ^ The target files.
    -> IO (Bool, String)
checkSyntaxStatus _ _ [] = return (True, "")
checkSyntaxStatus opt cradle files = withGHC sessionName $ do
    _ <- initializeFlagsWithCradle opt cradle $ listToMaybe files
    (ok, ret) <- checkStatus opt files
    return (ok, either id id ret)
  where
    sessionName = case files of
        [file] -> file
        _ -> "MultipleFiles"

----------------------------------------------------------------

-- | Checking syntax of a target file using GHC.
--   Warnings and errors are returned.
check
    :: Options
    -> [FilePath]
    -- ^ The target files.
    -> Ghc (Either String String)
check opt fileNames = snd <$> checkStatus opt fileNames

checkStatus :: Options -> [FilePath] -> Ghc (Bool, Either String String)
checkStatus opt fileNames = do
    ref <- liftIO $ newIORef False
    ret <-
        withLogger opt (setAllWarningFlags . setPartialSignatures . setDeferTypedHoles) $
            loadTargetFiles fileNames >>= liftIO . writeIORef ref
    ok <- liftIO $ readIORef ref
    return (ok, ret)

----------------------------------------------------------------

-- | Expanding Haskell Template.
expandTemplate
    :: Options
    -> Cradle
    -> [FilePath]
    -- ^ The target files.
    -> IO String
expandTemplate _ _ [] = return ""
expandTemplate opt cradle files = withGHC sessionName $ do
    _ <- initializeFlagsWithCradle opt cradle $ listToMaybe files
    either id id <$> expand opt files
  where
    sessionName = case files of
        [file] -> file
        _ -> "MultipleFiles"

----------------------------------------------------------------

-- | Expanding Haskell Template.
expand
    :: Options
    -> [FilePath]
    -- ^ The target files.
    -> Ghc (Either String String)
expand opt fileNames =
    withLogger opt (setDumpSplices . setNoWarningFlags) $
        setTargetFiles fileNames

setDumpSplices :: DynFlags -> DynFlags
setDumpSplices dflag = dopt_set dflag Opt_D_dump_splices
