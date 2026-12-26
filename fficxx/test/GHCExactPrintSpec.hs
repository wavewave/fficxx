{-# LANGUAGE OverloadedStrings #-}

module GHCExactPrintSpec (spec) where

import qualified Data.List.NonEmpty as NE
import FFICXX.Generate.Util.GHCExactPrint
import GHC.Hs (GhcPs, HsDecl (..), HsExpr, HsLocalBindsLR (EmptyLocalBinds), IEWildcard (NoIEWildcard), noExtField)
import GHC.Types.ForeignCall (Safety (..))
import ParseHaskell (shouldParse)
import Test.Hspec

-- | Print declarations in a module, check that GHC can parse the module, and
-- compare the lines after the module header.
shouldPrintAs :: [HsDecl GhcPs] -> [String] -> Expectation
shouldPrintAs decls = groupsShouldPrintAs [DeclGroup decls]

groupsShouldPrintAs :: [DeclGroup] -> [String] -> Expectation
groupsShouldPrintAs groups expected = do
  let src = exactPrint (mkModule "M" [] [] groups)
      body = drop 1 (dropWhile (/= "module M where") (lines src))
  shouldParse src
  dropWhile null body `shouldBe` expected

-- | Print an expression as the body of a function.
exprShouldPrintAs :: HsExpr GhcPs -> [String] -> Expectation
exprShouldPrintAs expr expected =
  mkFun_ "f" (tycon "T") [] expr `shouldPrintAs` ("f :: T" : expected)

spec :: Spec
spec = do
  describe "module header" $ do
    it "prints pragmas, exports and imports" $ do
      let src =
            exactPrint $
              mkModuleE
                "A.B"
                ["CPP", "TypeFamilies"]
                (Just [evar "f", eabs "T", ethingall "U", ethingwith NoIEWildcard "V" ["V1"], emodule "C"])
                [mkImport "C", mkImportSrc "D.E"]
                [DeclGroup (mkFun_ "f" (tycon "T") [] (mkVar "x"))]
      shouldParse src
      dropWhile null (lines src)
        `shouldBe` [ "{-# LANGUAGE CPP #-}",
                     "{-# LANGUAGE TypeFamilies #-}",
                     "",
                     "module A.B ( f, T, U(..), V(V1), module C) where",
                     "",
                     "import C",
                     "import {-# SOURCE #-} D.E",
                     "",
                     "f :: T",
                     "f = x"
                   ]

  describe "comment" $ do
    it "is printed before the following declaration" $
      [comment "-- one", comment "-- two", DeclGroup (sig "f")]
        `groupsShouldPrintAs` ["-- one", "", "-- two", "", "f :: T", "f = x"]

  describe "foreign import" $ do
    it "prints the safety and the entity string" $
      [ forD (mkForImpCcall PlayRisky "a.h f" "c_f" (tyfun (tycon "CInt") (tyapp (tycon "IO") unit_tycon))),
        forD (mkForImpCcall PlaySafe "a.h g" "c_g" (tycon "CInt")),
        forD (mkForImpCcall PlayInterruptible "a.h h" "c_h" (tycon "CInt"))
      ]
        `shouldPrintAs` [ "foreign import ccall unsafe \"a.h f\"",
                          "  c_f :: CInt -> IO ()",
                          "foreign import ccall safe \"a.h g\"",
                          "  c_g :: CInt",
                          "foreign import ccall interruptible \"a.h h\"",
                          "  c_h :: CInt"
                        ]

  describe "type" $ do
    it "prints forall, context, list and tuple" $
      mkFun_
        "f"
        ( tyForall
            (NE.fromList [mkTBind "a", mkTBind "b"])
            ( qualTy
                (cxTuple [classA "C" [mkTVar "a"]])
                (tyfun (tylist (mkTVar "a")) (tyTupleBoxed [mkTVar "a", mkTVar "b"]))
            )
        )
        []
        (mkVar "x")
        `shouldPrintAs` ["f :: forall a b. (C (a)) => [a] -> ( a, b)", "f = x"]

  describe "data declaration" $ do
    it "prints constructors and deriving" $
      [ TyClD noExtField $
          mkData "T" [mkTBind "a"] [conDecl "A" [mkTVar "a"], conDecl "B" []] (mkDeriving [tycon "Eq", tycon "Show"])
      ]
        `shouldPrintAs` ["data T a = A (a)", "  | B deriving ( Eq, Show)"]
    it "prints a newtype" $
      [TyClD noExtField (mkNewtype "N" [] (conDecl "N" [tyapp tyPtr (tycon "T")]) [])]
        `shouldPrintAs` ["newtype N = N (Ptr T)"]

  describe "class and instance" $ do
    it "indents every member of a class" $
      [TyClD noExtField (mkClass cxEmpty "C" [mkTBind "a"] [mkFunSig "f" (mkTVar "a"), mkFunSig "g" (mkTVar "a"), mkFunSig "h" (mkTVar "a")])]
        `shouldPrintAs` ["class  C a where", "  f :: a", "  g :: a", "  h :: a"]
    it "indents type families and methods with several clauses" $
      [ instD $
          mkInstance
            (cxTuple [classA "D" [mkTVar "a"]])
            "C"
            [tyapp (tycon "T") (mkTVar "a")]
            [mkTypeFamInst "Raw" [tyParen (tyapp (tycon "T") (mkTVar "a"))] (tycon "R")]
            [ mkBind "f" [([parP (pApp "A" [mkPVar "x"])], mkVar "x", noBinds), ([wildcard], mkVar "y", noBinds)],
              mkBind1_ "g" [parP (mkPVar "x")] (mkVar "x")
            ]
      ]
        `shouldPrintAs` [ "instance (D (a)) => C (T a) where",
                          "  type Raw (T a) = R",
                          "  f (A x) = x",
                          "  f _ = y",
                          "  g (x) = x"
                        ]

  describe "expression" $ do
    it "prints application, operators, literals and lists" $
      (mkVar "g" `app` strE "a\"b\n" `app` par (inapp (mkVar "x") (op "+") (mkVar "y")) `app` listE [mkVar "x", mkVar "y"] `app` listE [])
        `exprShouldPrintAs` ["f = g \"a\\\"b\\n\" (x+y) [ x, y] []"]
    it "prints a lambda" $
      lamE [mkPVar "x", pTuple [mkPVar "y", wildcard]] (mkVar "x")
        `exprShouldPrintAs` ["f = (\\ x ( y, _) -> x)"]
    it "prints a case expression" $
      caseE (mkVar "x") [(mkPVar "A", mkVar "y"), (wildcard, tupleE [mkVar "y", mkVar "z"])]
        `exprShouldPrintAs` ["f = case x of{  A -> y;  _ -> ( y, z)}"]
    it "prints let as the body of a function" $
      letTopE
        (toLocalBinds False (valBinds [pbind_ (mkPVar "a") (mkVar "x"), pbind_ (mkPVarSig "b" (tycon "T")) (mkVar "a")]))
        (mkVar "b")
        `exprShouldPrintAs` ["f = ", "  let", "      a = x", "      b :: T = a", "  in b"]
    it "prints do statements" $
      doE
        [ mkBindStmt (mkPVar "a") (mkVar "x"),
          mkLetStmt [pbind_ (mkPVar "b") (mkVar "a"), pbind_ (mkPVar "c") (mkVar "b")],
          mkBodyStmt (mkVar "pure" `app` mkVar "c")
        ]
        `exprShouldPrintAs` ["f =  do", "  a <- x", "  let", "      b = a", "      c = b", "  pure c"]
    it "prints type quotes and splices" $
      bracketExp (typeBracket (tyfun (tySplice (parenSplice (mkVar "t"))) (tycon "T")))
        `exprShouldPrintAs` ["f = [t|$t -> T|]"]
    it "prints where bindings" $
      mkFun "f" (tycon "T") [mkPVar "x"] (mkVar "y") (toLocalBinds True (valBinds [mkBind1_ "y" [] (mkVar "x"), mkBind1_ "z" [] (mkVar "x")]))
        `shouldPrintAs` ["f :: T", "f x = y", "  where  y = x", "         z = x"]
  where
    noBinds = EmptyLocalBinds noExtField
    sig name = mkFun_ name (tycon "T") [] (mkVar "x")
