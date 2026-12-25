module GhcPkgSpec where

import Test.Hspec

import Hhp.GhcPkg
import Hhp.Types

spec :: Spec
spec = do
    describe "ghcPkgListEx" $ do
        it "lists packages in the global package db" $ do
            pkgs <- ghcPkgList [GlobalDb]
            pkgs `shouldContain` ["base"]

    describe "ghcDbStackOpts" $ do
        it "converts a package db stack to options" $ do
            ghcDbStackOpts [GlobalDb, PackageDb "db"]
                `shouldBe` ["-global-package-db", "-no-user-package-db", "-package-db", "db"]
