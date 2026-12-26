{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.HashMap.Strict as HM
import FFICXX.Generate.Builder (simpleBuilder)
import FFICXX.Generate.Code.Primitive (int, int_)
import FFICXX.Generate.Config
  ( FFICXXConfig (..),
    SimpleBuilderConfig (..),
  )
import FFICXX.Generate.Type.Cabal
  ( AddCInc (..),
    AddCSrc (..),
    BuildType (..),
    Cabal (..),
    CabalName (..),
  )
import FFICXX.Generate.Type.Class
  ( EnumType (..),
    TLOrdinary (..),
    TopLevel (..),
  )
import FFICXX.Generate.Type.Config
  ( ModuleUnit (..),
    ModuleUnitImports (..),
    ModuleUnitMap (..),
  )
import FFICXX.Runtime.Types (FFISafety (..))
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>))

mkCabal :: String -> String -> Cabal
mkCabal header source =
  Cabal
    { cabal_pkgname = CabalName "enum-test",
      cabal_version = "0.0",
      cabal_cheaderprefix = "EnumTest",
      cabal_moduleprefix = "EnumTest",
      cabal_additional_c_incs = [AddCInc "enumtest.h" header],
      cabal_additional_c_srcs = [AddCSrc "enumtest.cpp" source],
      cabal_additional_pkgdeps = [],
      cabal_license = Just "BSD-3-Clause",
      cabal_licensefile = Just "LICENSE",
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = [],
      cabal_buildType = Simple
    }

enums :: [EnumType]
enums =
  [ EnumType "Color" ["Red", "Green", "Blue"] "enumtest.h",
    EnumType "Level" ["Low", "High"] "enumtest.h"
  ]

toplevels :: [TopLevel]
toplevels =
  [TLOrdinary (TopLevelFunction FFIUnsafe int_ "color_code" [int "c"] Nothing)]

main :: IO ()
main = do
  args <- getArgs
  let tmpldir = case args of
        [dir] -> dir
        _ -> "./template"
  cwd <- getCurrentDirectory
  cabal <-
    mkCabal
      <$> readFile (tmpldir </> "enumtest.h")
      <*> readFile (tmpldir </> "enumtest.cpp")
  simpleBuilder
    FFICXXConfig
      { fficxxconfig_workingDir = cwd </> "tmp" </> "working",
        fficxxconfig_installBaseDir = cwd </> "enum-test",
        fficxxconfig_staticFileDir = tmpldir
      }
    SimpleBuilderConfig
      { sbcTopModule = "EnumTest",
        sbcModUnitMap =
          ModuleUnitMap $
            HM.singleton
              MU_TopLevel
              ModuleUnitImports
                { muimports_namespaces = [],
                  muimports_headers = ["enumtest.h"]
                },
        sbcCabal = cabal,
        sbcClasses = [],
        sbcEnums = enums,
        sbcTopLevels = toplevels,
        sbcTemplates = [],
        sbcExtraLibs = [],
        sbcCxxOpts = ["-std=c++17"],
        sbcExtraDeps = [],
        sbcStaticFiles = []
      }
