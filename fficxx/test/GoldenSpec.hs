module GoldenSpec (spec) where

import Control.Monad (unless)
import Data.List (isSuffixOf, (\\))
import FFICXX.Generate.Builder (simpleBuilder)
import FFICXX.Generate.Config (FFICXXConfig (..))
import Golden (acceptGolden, listFilesRecursive, shouldMatchGolden)
import ParseHaskell (shouldParse)
import SamplePackage (sampleConfig)
import System.Directory (doesDirectoryExist)
import System.FilePath (dropExtension, (<.>), (</>))
import System.IO.Silently (silence)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | Golden files have the suffix .golden, so that tools such as formatters do
-- not take them for source files.
goldenDir :: FilePath
goldenDir = "test" </> "golden" </> "sample"

generate :: (FilePath -> IO a) -> IO a
generate act =
  withSystemTempDirectory "fficxx-golden" $ \tmp -> do
    let installDir = tmp </> "sample"
    silence . flip simpleBuilder sampleConfig $
      FFICXXConfig
        { fficxxconfig_workingDir = tmp </> "working",
          fficxxconfig_installBaseDir = installDir,
          fficxxconfig_staticFileDir = tmp
        }
    act installDir

spec :: Spec
spec = aroundAll generate $ do
  it "generates exactly the expected set of files" $ \dir -> do
    accept <- acceptGolden
    actual <- listFilesRecursive dir
    exists <- doesDirectoryExist goldenDir
    golden <- if exists then fmap dropExtension <$> listFilesRecursive goldenDir else pure []
    -- stale files are reported even when accepting; they must be removed by hand
    (golden \\ actual) `shouldBe` []
    unless accept $ (actual \\ golden) `shouldBe` []
  it "generates the same contents as the golden files" $ \dir -> do
    files <- listFilesRecursive dir
    mapM_ (\f -> shouldMatchGolden (dir </> f) (goldenDir </> f <.> "golden")) files
  it "generates Haskell modules that GHC can parse" $ \dir -> do
    files <- filter isHaskell <$> listFilesRecursive dir
    files `shouldNotBe` []
    mapM_ (\f -> readFile (dir </> f) >>= shouldParse) files
  where
    isHaskell f = any (`isSuffixOf` f) [".hs", ".hsc", ".hs-boot"]
