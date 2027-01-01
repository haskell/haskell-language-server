module SessionCacheDirTests (tests) where

import           Control.Monad
import           Data.List                   (isPrefixOf)
import           Development.IDE.Session.Ghc
import           GHC.ResponseFile
import           System.Directory
import           System.FilePath
import           System.IO.Extra
import           Test.Tasty
import           Test.Tasty.HUnit

type Unit = (String, [String])

unitA, unitB :: Unit
unitA = ("unit-a", ["-this-unit-id", "unit-a"])
unitB = ("unit-b", ["-this-unit-id", "unit-b"])

withOpt :: String -> Unit -> Unit
withOpt opt (name, opts) = (name, opts ++ [opt])

-- | Write example response files, mocking cabal multi-repl's command line.
multiReplOptions :: FilePath -> [Unit] -> IO [String]
multiReplOptions dir units = do
  createDirectoryIfMissing True dir
  fmap concat . forM units $ \(name, opts) -> do
    writeFile (dir </> name) (escapeArgs opts)
    pure ["-unit", "@" ++ (dir </> name)]

-- | The interface cache folder a session with these options would land in.
cacheKey :: [String] -> IO (Maybe FilePath)
cacheKey opts =
  hiCacheDir . getCacheDirsIn "/cache" "/project" "unit-a" Nothing
    <$> cacheDirOptions mempty "/" opts

-- | Compare the keys of two potential sessions containing differing units.
twoSessions :: TestName -> (Maybe FilePath -> Maybe FilePath -> Assertion) -> [Unit] -> [Unit] -> TestTree
twoSessions name compare' first second = testCase name $ withTempDir $ \tmp -> do
  a <- cacheKey =<< multiReplOptions (tmp </> "out-1") first
  b <- cacheKey =<< multiReplOptions (tmp </> "out-2") second
  compare' a b

keepsKey, movesKey :: Maybe FilePath -> Maybe FilePath -> Assertion
keepsKey = assertEqual "cache key moved"
movesKey a b = assertBool "cache key kept" (a /= b)

tests :: TestTree
tests =
  testGroup
    "SessionCacheDir"
    [ twoSessions "a new response file directory does not invalidate" keepsKey
        [unitA, unitB]
        [unitA, unitB],
      twoSessions "reordering the units does not invalidate" keepsKey
        [unitA, unitB]
        [unitB, unitA],
      twoSessions "changed options inside a response file invalidates" movesKey
        [unitA, unitB]
        [withOpt "-O2" unitA, unitB],
      twoSessions "swapping options between units invalidates" movesKey
        [withOpt "-O0" unitA, withOpt "-O2" unitB]
        [withOpt "-O2" unitA, withOpt "-O0" unitB],
      twoSessions "reordering options inside a unit invalidates" movesKey
        [withOpt "-XNoImplicitPrelude" (withOpt "-XImplicitPrelude" unitA), unitB]
        [withOpt "-XImplicitPrelude" (withOpt "-XNoImplicitPrelude" unitA), unitB],
      testCase "changed options outside a response file invalidates" $
        withTempDir $ \tmp -> do
          opts <- multiReplOptions (tmp </> "out-1") [unitA, unitB]
          a <- cacheKey opts
          b <- cacheKey (opts ++ ["-O2"])
          movesKey a b,
      testCase "units of one session get different folders" $
        movesKey
          (hiCacheDir (getCacheDirsIn "/cache" "/project" "unit-a" Nothing []))
          (hiCacheDir (getCacheDirsIn "/cache" "/project" "unit-b" Nothing [])),
      testCase "interface files live in the project cache folder" $
        assertEqual "parent folder"
          (Just (projectCacheDirIn "/cache" "/work/my-project"))
          (takeDirectory <$> hiCacheDir (getCacheDirsIn "/cache" "/work/my-project" "unit-a" Nothing [])),
      testCase "the project cache folder is the dir name and a short hash" $ do
        let name = projectCacheDirName "/work/my-project"
            prefix = "my-project-" :: String
        assertBool ("unexpected name " ++ name) (prefix `isPrefixOf` name)
        assertEqual "length" (length prefix + 9) (length name),
      testCase "projects with the same dir name get different folders" $
        movesKey'
          (projectCacheDirName "/work/a/my-project")
          (projectCacheDirName "/work/b/my-project")
    ]
  where
    movesKey' a b = assertBool "same project folder" (a /= b)
