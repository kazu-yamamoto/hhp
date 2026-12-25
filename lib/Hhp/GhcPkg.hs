{-# LANGUAGE TupleSections #-}

module Hhp.GhcPkg (
    ghcPkgList,
    ghcPkgListEx,
    ghcPkgDbOpt,
    ghcPkgDbStackOpts,
    ghcDbStackOpts,
    ghcDbOpt,
) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (intercalate)
import Data.Maybe (listToMaybe, maybeToList)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Text.ParserCombinators.ReadP (
    ReadP,
    between,
    char,
    choice,
    eof,
    many1,
    sepBy1,
    string,
 )
import qualified Text.ParserCombinators.ReadP as P

import Hhp.Types

-- | List packages in one or more ghc package store
ghcPkgList :: [GhcPkgDb] -> IO [PackageBaseName]
ghcPkgList dbs = map fst3 <$> ghcPkgListEx dbs
  where
    fst3 (x, _, _) = x

ghcPkgListEx :: [GhcPkgDb] -> IO [Package]
ghcPkgListEx dbs = do
    (rv, output, err) <- readProcessWithExitCode "ghc-pkg" opts ""
    case rv of
        ExitFailure val -> do
            hPutStrLn stderr err
            fail $ "ghc-pkg " ++ unwords opts ++ " (exit " ++ show val ++ ")"
        ExitSuccess -> return ()

    return $ parseGhcPkgOutput $ lines output
  where
    opts = ["list", "-v"] ++ ghcPkgDbStackOpts dbs

parseGhcPkgOutput :: [String] -> [Package]
parseGhcPkgOutput [] = []
parseGhcPkgOutput (l : ls) =
    parseGhcPkgOutput ls ++ case l of
        [] -> []
        h : _
            | isSpace h -> maybeToList $ packageLine l
            | otherwise -> []

packageLine :: String -> Maybe Package
packageLine l =
    case listToMaybe $ P.readP_to_S packageLineP l of
        Just ((Normal, p), _) -> Just p
        Just ((Hidden, p), _) -> Just p
        _ -> Nothing

data PackageState = Normal | Hidden | Broken deriving (Eq, Show)

packageLineP :: ReadP (PackageState, Package)
packageLineP = do
    P.skipSpaces
    p <-
        choice
            [ (Hidden,) <$> between (char '(') (char ')') packageP
            , (Broken,) <$> between (char '{') (char '}') packageP
            , (Normal,) <$> packageP
            ]
    eof
    return p

packageP :: ReadP (PackageBaseName, PackageVersion, PackageId)
packageP = do
    pkgSpec@(name, ver) <- packageSpecP
    P.skipSpaces
    i <- between (char '(') (char ')') $ packageIdSpecP pkgSpec
    return (name, ver, i)

packageSpecP :: ReadP (PackageBaseName, PackageVersion)
packageSpecP = do
    fs <- many1 packageCompCharP `sepBy1` char '-'
    return (intercalate "-" (init fs), last fs)

packageIdSpecP :: (PackageBaseName, PackageVersion) -> ReadP PackageId
packageIdSpecP (name, ver) = do
    _ <- string name >> char '-' >> string ver
    choice
        [ char '-' >> many1 (P.satisfy isAlphaNum)
        , return ""
        ]

packageCompCharP :: ReadP Char
packageCompCharP =
    P.satisfy $ \c -> isAlphaNum c || c `elem` "_-."

-- | Get options needed to add a list of package dbs to ghc-pkg's db stack
ghcPkgDbStackOpts
    :: [GhcPkgDb]
    -- ^ Package db stack
    -> [String]
ghcPkgDbStackOpts dbs = ghcPkgDbOpt `concatMap` dbs

-- | Get options needed to add a list of package dbs to ghc's db stack
ghcDbStackOpts
    :: [GhcPkgDb]
    -- ^ Package db stack
    -> [String]
ghcDbStackOpts dbs = ghcDbOpt `concatMap` dbs

ghcPkgDbOpt :: GhcPkgDb -> [String]
ghcPkgDbOpt GlobalDb = ["--global"]
ghcPkgDbOpt UserDb = ["--user"]
ghcPkgDbOpt (PackageDb pkgDb) = ["--no-user-package-db", "--package-db=" ++ pkgDb]

ghcDbOpt :: GhcPkgDb -> [String]
ghcDbOpt GlobalDb = ["-global-package-db"]
ghcDbOpt UserDb = ["-user-package-db"]
ghcDbOpt (PackageDb pkgDb) = ["-no-user-package-db", "-package-db", pkgDb]
