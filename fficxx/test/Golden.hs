-- | Compare a generated directory tree with saved files.
module Golden
  ( acceptGolden,
    listFilesRecursive,
    shouldMatchGolden,
  )
where

import Control.Monad (forM, unless)
import Data.List (sort)
import Data.Maybe (isJust)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
  )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (..), hGetContents, hPutStr, hSetEncoding, utf8, withFile)
import Test.Hspec (Expectation, expectationFailure)

-- | Golden files are overwritten if FFICXX_ACCEPT_GOLDEN is set.
acceptGolden :: IO Bool
acceptGolden = isJust <$> lookupEnv "FFICXX_ACCEPT_GOLDEN"

-- | Paths relative to the given directory.
listFilesRecursive :: FilePath -> IO [FilePath]
listFilesRecursive root = sort <$> go ""
  where
    go rel = do
      entries <- listDirectory (root </> rel)
      fmap concat . forM entries $ \entry -> do
        let path = if null rel then entry else rel </> entry
        isDir <- doesDirectoryExist (root </> path)
        if isDir then go path else pure [path]

shouldMatchGolden :: FilePath -> FilePath -> Expectation
shouldMatchGolden actualFile goldenFile = do
  actual <- readUtf8 actualFile
  accept <- acceptGolden
  if accept
    then do
      createDirectoryIfMissing True (takeDirectory goldenFile)
      withFile goldenFile WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h actual
    else do
      exists <- doesFileExist goldenFile
      if not exists
        then expectationFailure ("no golden file: " <> goldenFile <> hint)
        else do
          golden <- readUtf8 goldenFile
          unless (actual == golden) $
            expectationFailure (firstDifference golden actual <> hint)
  where
    hint = "\nIf this is intended, run the test with FFICXX_ACCEPT_GOLDEN=1."

readUtf8 :: FilePath -> IO String
readUtf8 path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  txt <- hGetContents h
  length txt `seq` pure txt

firstDifference :: String -> String -> String
firstDifference golden actual = go (1 :: Int) (lines golden) (lines actual)
  where
    go n (x : xs) (y : ys)
      | x == y = go (n + 1) xs ys
      | otherwise = report n (show x) (show y)
    go n (x : _) [] = report n (show x) "end of file"
    go n [] (y : _) = report n "end of file" (show y)
    go n [] [] = report n "(same lines)" "different end of file"
    report n expected got =
      "first difference at line "
        <> show n
        <> "\n  expected: "
        <> expected
        <> "\n   but got: "
        <> got
