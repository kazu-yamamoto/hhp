module PlanSpec where

import Control.Exception (bracket_)
import System.Directory
import System.FilePath
import Test.Hspec

import Hhp.Json
import Hhp.Plan

spec :: Spec
spec = do
    describe "parseJSON" $ do
        it "parses nested values and escapes" $ do
            parseJSON "{ \"a\\u0041\" : [ \"\\\"\\n\" , -1.5 , true , {} , [] ] }\n"
                `shouldBe` Just
                    ( JObject
                        [
                            ( "aA"
                            , JArray
                                [JString "\"\n", JOther "-1.5", JOther "true", JObject [], JArray []]
                            )
                        ]
                    )
        it "rejects broken input" $ do
            map parseJSON ["", "{", "[1,", "{\"a\" 1}", "\"a", "{} x"]
                `shouldBe` replicate 6 Nothing

    describe "getPlanDeps" $ do
        it "returns registered units of components" $ do
            withPlan $ \store dist -> do
                deps <- getPlanDeps' [store] dist "ghc-9.0.0" "foo" "exe:foo" ["lib", "exe:foo"]
                deps
                    `shouldBe` Just
                        PlanDeps
                            { planPackageDbs =
                                [ store </> "ghc-9.0.0-abcd" </> "package.db"
                                , dist </> "packagedb" </> "ghc-9.0.0"
                                ]
                            , planUnitIds = ["base-4", "txt-2-1234", "bar-1-inplace"]
                            }
        it "ignores a plan of another compiler or without the component" $ do
            withPlan $ \store dist -> do
                getPlanDeps' [store] dist "ghc-9.0.1" "foo" "lib" ["lib"] `shouldReturn` Nothing
                getPlanDeps' [store] dist "ghc-9.0.0" "foo" "test:t" ["lib"]
                    `shouldReturn` Nothing
                getPlanDeps' [store] (dist </> "none") "ghc-9.0.0" "foo" "lib" ["lib"]
                    `shouldReturn` Nothing

withPlan :: (FilePath -> FilePath -> IO a) -> IO a
withPlan action = do
    tmp <- getTemporaryDirectory
    let top = tmp </> "hhp-plan"
        store = top </> "store"
        dist = top </> "dist-newstyle"
        storeDb = store </> "ghc-9.0.0-abcd" </> "package.db"
        localDb = dist </> "packagedb" </> "ghc-9.0.0"
        setup = do
            mapM_ (createDirectoryIfMissing True) [storeDb, localDb, dist </> "cache"]
            writeFile (storeDb </> "txt-2-1234.conf") ""
            writeFile (localDb </> "bar-1-inplace.conf") ""
            writeFile (dist </> "cache" </> "plan.json") $
                concat
                    [ "{\"compiler-id\":\"ghc-9.0.0\",\"compiler-abi\":\"abcd\",\"install-plan\":["
                    , "{\"type\":\"pre-existing\",\"id\":\"base-4\",\"pkg-name\":\"base\"},"
                    , unit "foo-1-inplace" "lib" ["base-4", "txt-2-1234", "gone-1-5678"]
                    , ","
                    , unit "foo-1-inplace-foo" "exe:foo" ["base-4", "foo-1-inplace", "bar-1-inplace"]
                    , "]}"
                    ]
    bracket_ setup (removeDirectoryRecursive top) $ action store dist
  where
    unit uid comp deps =
        "{\"type\":\"configured\",\"style\":\"local\",\"pkg-name\":\"foo\",\"id\":"
            ++ show uid
            ++ ",\"component-name\":"
            ++ show comp
            ++ ",\"depends\":"
            ++ show deps
            ++ "}"
