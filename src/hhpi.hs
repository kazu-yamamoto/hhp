{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveDataTypeable #-}

-- Commands:
--  check <file>
--  find <symbol>
--  info <file> <expr>
--  type <file> <line> <column>
--  lint [hlint options] <file>
--     the format of hlint options is [String] because they may contain
--     spaces and also <file> may contain spaces.
--  boot
--  browse [<package>:]<module>
--  quit
--
-- Session separators:
--   OK -- success
--   NG -- failure

module Main where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, readMVar)
import Control.Exception (Exception, SomeException (..))
import qualified Control.Exception as E
import Control.Monad (filterM, void, when)
import Data.IORef
import Data.List (inits, tails)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Version (showVersion)
import System.Console.GetOpt
import System.Directory (doesFileExist, setCurrentDirectory)
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

import Hhp
import Hhp.Ghc

-- import Hhp.Internal
import Paths_hhp

----------------------------------------------------------------

type Logger = IO String

----------------------------------------------------------------

progVersion :: String
progVersion =
    "hhpi version "
        ++ showVersion version
        ++ " compiled by GHC "
        ++ cProjectVersion
        ++ "\n"

argspec :: [OptDescr (Options -> Options)]
argspec =
    [ Option
        "b"
        ["boundary"]
        (ReqArg (\s opts -> opts{lineSeparator = LineSeparator s}) "sep")
        "specify line separator (default is Nul string)"
    , Option
        "l"
        ["tolisp"]
        (NoArg (\opts -> opts{outputStyle = LispStyle}))
        "print as a list of Lisp"
    , Option
        "g"
        []
        (ReqArg (\s opts -> opts{ghcOpts = s : ghcOpts opts}) "flag")
        "specify a ghc flag"
    ]

usage :: String
usage =
    progVersion
        ++ "Usage:\n"
        ++ "\t hhpi [-l] [-b sep] [-g flag]\n"
        ++ "\t hhpi version\n"
        ++ "\t hhpi help\n"

parseArgs :: [OptDescr (Options -> Options)] -> [String] -> (Options, [String])
parseArgs spec argv =
    case getOpt Permute spec argv of
        (o, n, []) -> (foldr id defaultOptions o, n)
        (_, _, errs) -> E.throw (CmdArg errs)

----------------------------------------------------------------

newtype HhpiError = CmdArg [String] deriving (Show)

instance Exception HhpiError

----------------------------------------------------------------

-- Running two GHC monad threads disables the handling of
-- C-c since installSignalHandlers is called twice, sigh.

main :: IO ()
main =
    E.handle cmdHandler $
        go =<< parseArgs argspec <$> getArgs
  where
    cmdHandler (CmdArg _) = putStr $ usageInfo usage argspec
    go (_, "help" : _) = putStr $ usageInfo usage argspec
    go (_, "version" : _) = putStr progVersion
    go (opt, _) = E.handle someHandler $ do
        cradle0 <- findCradle
        let rootdir = cradleRootDir cradle0
            cradle = cradle0{cradleCurrentDir = rootdir}
        setCurrentDirectory rootdir
        mvar <- liftIO newEmptyMVar
        mlibdir <- getSystemLibDir
        void $ forkIO $ setupDB cradle mlibdir opt mvar
        ref <- newIORef Nothing
        run cradle mlibdir opt $ loop cradle opt S.empty mvar ref
      where
        -- this is just in case.
        -- If an error is caught here, it is a bug of Hhp library.
        someHandler (SomeException e) = do
            putStrLn $ "NG " ++ replace (show e)

replace :: String -> String
replace [] = []
replace ('\n' : xs) = ';' : replace xs
replace (x : xs) = x : replace xs

----------------------------------------------------------------

run
    :: Cradle
    -> Maybe FilePath
    -> Options
    -> ((Reset, GetHSDir) -> Ghc a)
    -> IO a
run cradle mlibdir opt body = runGhc mlibdir $ do
    x <- initializeFlagsWithCradle opt cradle Nothing
    body x

----------------------------------------------------------------

setupDB :: Cradle -> Maybe FilePath -> Options -> MVar SymMdlDb -> IO ()
setupDB cradle mlibdir opt mvar = E.handle handler $ do
    db <- run cradle mlibdir opt $ \_ -> getSymMdlDb
    putMVar mvar db
  where
    -- "find" waits for this.
    handler (SomeException _) = putMVar mvar emptySymMdlDb

----------------------------------------------------------------

loop
    :: Cradle
    -> Options
    -> Set FilePath
    -> MVar SymMdlDb
    -> IORef (Maybe (Maybe FilePath))
    -- ^ The source directory for the current flags.
    --   'Nothing' means the flags for all components.
    -> (Reset, GetHSDir)
    -> Ghc ()
loop cradle opt set mvar ref ops@(reset, getHsDir) = do
    cmdArg <- liftIO getLine
    let (cmd, arg') = break (== ' ') cmdArg
        arg = dropWhile (== ' ') arg'
    (ret, ok, set') <- case cmd of
        "check" -> do
            set0 <- switchTo arg
            checkStx opt set0 arg
        "find" -> findSym opt set arg mvar
        "lint" -> lintStx opt set arg
        "info" -> showInfo opt switchTo arg
        "type" -> showType opt switchTo arg
        "boot" -> bootIt opt set
        "browse" -> do
            set0 <- switchToAll
            browseIt opt set0 arg
        "quit" -> return ("quit", False, set)
        "" -> return ("quit", False, set)
        _ -> return ([], True, set)
    if ok
        then do
            liftIO $ putStr ret
            liftIO $ putStrLn "OK"
        else do
            liftIO $ putStrLn $ "NG " ++ replace ret
    liftIO $ hFlush stdout
    when ok $ loop cradle opt set' mvar ref ops
  where
    -- Files of another component cannot be loaded with new flags.
    switchTo file = do
        dir0 <- liftIO $ readIORef ref
        let dir1 = Just $ getHsDir $ Just file
        if dir0 == dir1
            then return set
            else do
                reset $ Just file
                liftIO $ writeIORef ref dir1
                return S.empty
    -- The front-end browses imported modules before checking a new file.
    switchToAll = do
        dir0 <- liftIO $ readIORef ref
        case dir0 of
            Nothing -> return set
            Just _ -> do
                reset Nothing
                liftIO $ writeIORef ref Nothing
                return S.empty

----------------------------------------------------------------

checkStx
    :: Options
    -> Set FilePath
    -> FilePath
    -> Ghc (String, Bool, Set FilePath)
checkStx opt set file = do
    set' <- newFileSet set file
    let files = S.toList set'
    eret <- check opt files
    case eret of
        Right ret -> return (ret, True, set')
        Left ret -> return (ret, True, set) -- fixme: set

newFileSet :: Set FilePath -> FilePath -> Ghc (Set FilePath)
newFileSet set file = do
    -- Files checked before may have been removed or renamed.
    others <- liftIO $ filterM doesFileExist $ S.toList set
    let set1 = S.insert file $ S.fromList others
    mf <- getMainFileToBeDeleted file
    return $ case mf of
        Nothing -> set1
        Just mainfile -> S.delete mainfile set1

----------------------------------------------------------------

findSym
    :: Options
    -> Set FilePath
    -> String
    -> MVar SymMdlDb
    -> Ghc (String, Bool, Set FilePath)
findSym opt set sym mvar = do
    db <- liftIO $ readMVar mvar
    let ret = lookupSym opt sym db
    return (ret, True, set)

lintStx
    :: Options
    -> Set FilePath
    -> FilePath
    -> Ghc (String, Bool, Set FilePath)
lintStx opt set optFile = liftIO $ do
    ret <- lintSyntax opt' file
    return (ret, True, set)
  where
    (opts, file) = parseLintOptions optFile
    hopts = if opts == "" then [] else read opts
    opt' = opt{hlintOpts = hopts}

-- |
-- >>> parseLintOptions "[\"--ignore=Use camelCase\", \"--ignore=Eta reduce\"] file name"
-- ("[\"--ignore=Use camelCase\", \"--ignore=Eta reduce\"]","file name")
-- >>> parseLintOptions "file name"
-- ("","file name")
parseLintOptions :: String -> (String, String)
parseLintOptions optFile = case brk (== ']') (dropWhile (/= '[') optFile) of
    ("", "") -> ([], optFile)
    (opt', file') -> (opt', dropWhile (== ' ') file')
  where
    brk _ [] = ([], [])
    brk p (x : xs')
        | p x = ([x], xs')
        | otherwise = let (ys, zs) = brk p xs' in (x : ys, zs)

----------------------------------------------------------------

-- | Both a file name and an expression may contain spaces.
--   The shortest existing file is chosen.
splitFileArg :: String -> IO (FilePath, String)
splitFileArg arg = fromMaybe (break (== ' ') arg) <$> findM (doesFileExist . fst) cands
  where
    cands = [(f, dropWhile (== ' ') e) | (f, e@(' ' : _)) <- zip (inits arg) (tails arg)]
    findM _ [] = return Nothing
    findM p (x : xs) = do
        ok <- p x
        if ok then return (Just x) else findM p xs

-- | "<file> <line> <column>" where a file name may contain spaces.
--   No types are found in line 0.
parseTypeArg :: String -> (FilePath, Int, Int)
parseTypeArg arg = fromMaybe (arg, 0, 0) $ do
    (arg', column) <- splitLast arg
    (file, line) <- splitLast arg'
    return (file, line, column)
  where
    splitLast str = case break (== ' ') $ dropSpaces $ reverse str of
        (n, ' ' : rest) -> (,) (reverse $ dropSpaces rest) <$> readMaybe (reverse n)
        _ -> Nothing
    dropSpaces = dropWhile (== ' ')

showInfo
    :: Options
    -> (FilePath -> Ghc (Set FilePath))
    -> FilePath
    -> Ghc (String, Bool, Set FilePath)
showInfo opt switchTo fileArg = do
    (file, expr) <- liftIO $ splitFileArg fileArg
    set <- switchTo file
    set' <- newFileSet set file
    ret <- info opt file expr
    return (ret, True, set')

showType
    :: Options
    -> (FilePath -> Ghc (Set FilePath))
    -> FilePath
    -> Ghc (String, Bool, Set FilePath)
showType opt switchTo fileArg = do
    let (file, line, column) = parseTypeArg fileArg
    set <- switchTo file
    set' <- newFileSet set file
    ret <- types opt file line column
    return (ret, True, set')

----------------------------------------------------------------

bootIt
    :: Options
    -> Set FilePath
    -> Ghc (String, Bool, Set FilePath)
bootIt opt set = do
    ret <- boot opt
    return (ret, True, set)

browseIt
    :: Options
    -> Set FilePath
    -> ModuleString
    -> Ghc (String, Bool, Set FilePath)
browseIt opt set mdl = do
    ret <- browse opt mdl
    return (ret, True, set)
