{-# LANGUAGE OverloadedStrings #-}

-- | A small package definition covering the main features of the generator.
module SamplePackage (sampleConfig) where

import qualified Data.HashMap.Strict as HM
import FFICXX.Generate.Code.Primitive
  ( bool_,
    cppclass,
    cppclass_,
    cstring,
    cstring_,
    double,
    double_,
    int,
    int_,
    void_,
  )
import FFICXX.Generate.Config (SimpleBuilderConfig (..))
import FFICXX.Generate.Type.Cabal
  ( AddCInc (..),
    AddCSrc (..),
    BuildType (..),
    Cabal (..),
    CabalName (..),
  )
import FFICXX.Generate.Type.Class
  ( Arg (..),
    Class (..),
    ClassAlias (..),
    EnumType (..),
    Form (..),
    Function (..),
    OpExp (..),
    TLOrdinary (..),
    TLTemplate (..),
    TemplateAppInfo (..),
    TemplateArgType (..),
    TemplateClass (..),
    TemplateFunction (..),
    TemplateMemberFunction (..),
    TopLevel (..),
    Types (..),
    Variable (..),
  )
import FFICXX.Generate.Type.Config
  ( ModuleUnit (..),
    ModuleUnitImports (..),
    ModuleUnitMap (..),
    modImports,
  )
import FFICXX.Generate.Type.Module (TemplateClassImportHeader (..))
import FFICXX.Runtime.CodeGen.Cxx (Namespace (..))
import FFICXX.Runtime.Types (FFISafety (..))

cabal :: Cabal
cabal =
  Cabal
    { cabal_pkgname = CabalName "sample",
      cabal_version = "0.1.0.0",
      cabal_cheaderprefix = "Sample",
      cabal_moduleprefix = "Sample",
      cabal_additional_c_incs = [AddCInc "extra.h" "int extra();\n"],
      cabal_additional_c_srcs = [AddCSrc "extra.cpp" "int extra() { return 1; }\n"],
      cabal_additional_pkgdeps = [],
      cabal_license = Just "BSD-2-Clause",
      cabal_licensefile = Just "LICENSE",
      cabal_extraincludedirs = [],
      cabal_extralibdirs = [],
      cabal_extrafiles = [],
      cabal_pkg_config_depends = [],
      cabal_buildType = Simple
    }

deletable :: Class
deletable =
  AbstractClass
    { class_cabal = cabal,
      class_name = "Deletable",
      class_parents = [],
      class_protected = mempty,
      class_alias = Nothing,
      class_funcs = [Destructor Nothing],
      class_vars = [],
      class_tmpl_funcs = []
    }

-- | Its interface and that of 'canvas' refer to each other: needs hs-boot files.
shape :: Class
shape =
  Class
    { class_cabal = cabal,
      class_name = "Shape",
      class_parents = [deletable],
      class_protected = mempty,
      class_alias = Nothing,
      class_funcs =
        [ Constructor [cstring "name"] Nothing,
          Virtual FFIUnsafe double_ "area" [] Nothing,
          Virtual FFISafe void_ "draw" [cppclass canvas "c", bool "filled"] Nothing,
          NonVirtual FFIUnsafe cstring_ "name" [] (Just "shapeName"),
          Static FFIUnsafe int_ "count" [] Nothing
        ],
      class_vars = [],
      class_tmpl_funcs = [],
      class_has_proxy = True
    }
  where
    bool n = Arg bool_ n

-- | Inherits, and has member variables.
circle :: Class
circle =
  Class
    { class_cabal = cabal,
      class_name = "Circle",
      class_parents = [shape],
      class_protected = mempty,
      class_alias = Nothing,
      class_funcs = [Constructor [double "r"] Nothing],
      class_vars = [Variable (double "radius")],
      class_tmpl_funcs = [],
      class_has_proxy = False
    }

-- | Has a Haskell name different from the C++ one, and a template member.
canvas :: Class
canvas =
  Class
    { class_cabal = cabal,
      class_name = "canvas",
      class_parents = [deletable],
      class_protected = mempty,
      class_alias = Just ClassAlias {caHaskellName = "Canvas", caFFIName = "canvas"},
      class_funcs =
        [ Constructor [int "w", int "h"] Nothing,
          Virtual FFIUnsafe void_ "add" [cppclass shape "s"] Nothing,
          NonVirtual FFIUnsafe (cppclass_ shape) "first" [] Nothing
        ],
      class_vars = [],
      class_tmpl_funcs =
        [ TemplateMemberFunction
            { tmf_safety = FFIUnsafe,
              tmf_params = ["tp1"],
              tmf_ret = void_,
              tmf_name = "attach",
              tmf_args = [Arg (TemplateParamPointer "tp1") "x"],
              tmf_alias = Nothing
            }
        ],
      class_has_proxy = False
    }

color :: EnumType
color =
  EnumType
    { enum_name = "Color",
      enum_cases = ["Red", "Green", "Blue"],
      enum_header = "sample.h"
    }

box :: TemplateClass
box =
  TmplCls
    { tclass_cabal = cabal,
      tclass_name = "Box",
      tclass_cxxform = FormSimple "geo::Box",
      tclass_params = ["tp1"],
      tclass_funcs =
        [ TFunNew [] Nothing,
          TFunNew [Arg (TemplateParam "tp1") "x"] (Just "newBox1"),
          TFun FFIUnsafe (TemplateParam "tp1") "get" "get" [],
          TFun FFIUnsafe void_ "put" "put" [Arg (TemplateParam "tp1") "x"],
          TFunOp FFIUnsafe (TemplateParam "tp1") "deRef" OpStar,
          TFunDelete
        ],
      tclass_vars = [Variable (int "size")]
    }

toplevels :: [TopLevel]
toplevels =
  [ TLOrdinary (TopLevelFunction FFIUnsafe double_ "scale" [double "x"] Nothing),
    TLOrdinary (TopLevelFunction FFISafe (cppclass_ shape) "make_shape" [] (Just "makeShape")),
    TLOrdinary (TopLevelVariable int_ "verbosity" Nothing),
    TLTemplate
      TopLevelTemplateFunction
        { topleveltfunc_safety = FFIUnsafe,
          topleveltfunc_params = ["t1"],
          topleveltfunc_ret =
            TemplateAppMove (TemplateAppInfo box [TArg_TypeParam "t1"] "geo::Box<t1>"),
          topleveltfunc_name = "make_box",
          topleveltfunc_oname = "make_box",
          topleveltfunc_args = [int "n"]
        }
  ]

sampleConfig :: SimpleBuilderConfig
sampleConfig =
  SimpleBuilderConfig
    { sbcTopModule = "Sample",
      sbcModUnitMap =
        ModuleUnitMap . HM.fromList $
          ( MU_TopLevel,
            ModuleUnitImports
              { muimports_namespaces = [NS "geo"],
                muimports_headers = ["sample.h"]
              }
          )
            : fmap
              (\name -> modImports name ["geo"] ["sample.h"])
              ["Deletable", "Shape", "Circle", "canvas"],
      sbcCabal = cabal,
      sbcClasses = [deletable, shape, circle, canvas],
      sbcEnums = [color],
      sbcTopLevels = toplevels,
      sbcTemplates = [TCIH box ["sample.h"]],
      sbcExtraLibs = [],
      sbcCxxOpts = ["-std=c++17"],
      sbcExtraDeps = [],
      sbcStaticFiles = []
    }
