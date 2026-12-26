{-# LANGUAGE CPP #-}

-- | Check that generated code is accepted by the GHC parser.
module ParseHaskell (shouldParse) where

import Data.List (isPrefixOf)
import GHC.Data.EnumSet (EnumSet, fromList)
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Session (Language (Haskell2010), languageExtensions)
import qualified GHC.LanguageExtensions.Type as X
import GHC.Parser (parseModule)
import GHC.Parser.Lexer
  ( ParseResult (..),
    ParserOpts,
    getPsErrorMessages,
    initParserState,
    mkParserOpts,
    unP,
  )
import GHC.Types.Error (getMessages)
import GHC.Types.SrcLoc (mkRealSrcLoc)
import GHC.Utils.Error (emptyDiagOpts, pprMsgEnvelopeBagWithLocDefault)
import GHC.Utils.Outputable (showSDocUnsafe, vcat)
import Test.Hspec (Expectation, expectationFailure)

-- | hsc2hs directives are replaced first: lines starting with # are blanked
-- out, and #{..} becomes a number.
shouldParse :: String -> Expectation
shouldParse src =
  case unP parseModule (initParserState parserOpts buffer loc) of
    POk _ _ -> pure ()
    PFailed st ->
      expectationFailure $
        showSDocUnsafe (vcat (pprMsgEnvelopeBagWithLocDefault (getMessages (getPsErrorMessages st))))
          <> "\nin:\n"
          <> src
  where
    buffer = stringToStringBuffer (replaceInline (unlines (fmap blankDirective (lines src))))
    loc = mkRealSrcLoc (fsLit "generated") 1 1
    blankDirective l = if "#" `isPrefixOf` l then "" else l
    replaceInline ('#' : '{' : cs) = '0' : replaceInline (drop 1 (dropWhile (/= '}') cs))
    replaceInline (c : cs) = c : replaceInline cs
    replaceInline [] = []

parserOpts :: ParserOpts
#if __GLASGOW_HASKELL__ >= 914
parserOpts = mkParserOpts extensions emptyDiagOpts False True True True
#else
parserOpts = mkParserOpts extensions emptyDiagOpts [] False True True True
#endif

-- | Extensions used by the generated modules.
extensions :: EnumSet X.Extension
extensions =
  fromList $
    languageExtensions (Just Haskell2010)
      <> [ X.CApiFFI,
           X.FlexibleContexts,
           X.FlexibleInstances,
           X.InterruptibleFFI,
           X.MultiParamTypeClasses,
           X.ScopedTypeVariables,
           X.TemplateHaskell,
           X.TemplateHaskellQuotes,
           X.TypeFamilies
         ]
