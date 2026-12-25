module CheckSpec where

import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import System.FilePath
import Test.Hspec

import Hhp
import Hhp.Check (check)
import Hhp.Cradle
import Hhp.GHCApi (initializeFlagsWithCradle, withGHC')

import Dir

spec :: Spec
spec = do
    describe "checkSyntax" $ do
        it "can check even if an executable depends on its library" $ do
            withDirectory_ "test/data/hhp-check" $ do
                cradle <- findCradleWithoutSandbox
                res <- checkSyntax defaultOptions cradle ["main.hs"]
                res
                    `shouldBe` "main.hs:5:1:Warning: Top-level binding with no type signature: main :: IO ()\n"

        it
            "can check even if a test module imports another test module located at different directory"
            $ do
                withDirectory_ "test/data/check-test-subdir" $ do
                    cradle <- findCradleWithoutSandbox
                    res <- checkSyntax defaultOptions cradle ["test/Bar/Baz.hs"]
                    res
                        `shouldSatisfy` ( ( "test"
                                                </> "Foo.hs:3:1:Warning: Top-level binding with no type signature: foo :: String\n"
                                          )
                                            `isSuffixOf`
                                        )

        it "can detect mutually imported modules" $ do
            withDirectory_ "test/data" $ do
                cradle <- findCradleWithoutSandbox
                res <- checkSyntax defaultOptions cradle ["Mutual1.hs"]
                res `shouldSatisfy` ("a cycle" `isInfixOf`)

        it "can check a module using QuasiQuotes" $ do
            withDirectory_ "test/data" $ do
                cradle <- findCradleWithoutSandbox
                res <- checkSyntax defaultOptions cradle ["Baz.hs"]
                res `shouldSatisfy` ("Baz.hs:7:1:Warning:" `isPrefixOf`)

        it "uses the options of the component containing the file" $ do
            withDirectory_ "test/data/check-component" $ do
                cradle <- findCradleWithoutSandbox
                checkSyntax defaultOptions cradle ["src-exe/Main.hs"]
                    `shouldReturn` ""
        it "finds the component from a sub directory" $ do
            withDirectory_ "test/data/check-component/src-exe" $ do
                cradle <- findCradleWithoutSandbox
                checkSyntax defaultOptions cradle ["Main.hs"] `shouldReturn` ""
        it "does not keep the options of another component" $ do
            withDirectory_ "test/data/check-component" $ do
                cradle <- findCradleWithoutSandbox
                res <- withGHC' $ do
                    (reset, _) <- initializeFlagsWithCradle defaultOptions cradle Nothing
                    reset $ Just "src-exe/Main.hs"
                    r1 <- check defaultOptions ["src-exe/Main.hs"]
                    reset $ Just "src/Lib.hs"
                    r2 <- check defaultOptions ["src/Lib.hs"]
                    return (either id id r1, either id id r2)
                fst res `shouldBe` ""
                snd res `shouldSatisfy` ("hidden package" `isInfixOf`)

        context "without errors" $ do
            it "doesn't output empty line" $ do
                withDirectory_ "test/data/hhp-check/Data" $ do
                    cradle <- findCradleWithoutSandbox
                    res <- checkSyntax defaultOptions cradle ["Foo.hs"]
                    res `shouldBe` ""
