{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | GHC version dependent part of "FFICXX.Generate.Util.GHCExactPrint".
-- This is for GHC >= 9.12, where keywords are typed tokens ('EpToken').
module FFICXX.Generate.Util.GHCExactPrint.Compat
  ( -- * relative positions
    relLoc,
    tok,
    uniTok,
    indentedLine,
    nextMemberDelta,

    -- * separators
    commaAnn,
    semiAnn,
    vbarAnn,

    -- * modules
    moduleAnn,
    exportListAnn,
    ieAbs,
    ieAll,
    ieWith,
    ieModule,
    importDecl,
    importSourceAnn,
    foreignImport,

    -- * types
    contextAnn,
    forallTele,
    funTy,
    listTyAnn,
    parTyAnn,
    tupleTyAnn,
    tyVarBndr,
    setBndrFlag,

    -- * declarations
    dataDecl,
    conFields,
    derivingAnn,
    sigAnn,
    classAnn,
    instanceAnn,
    tyFamInst,
    toLHsBinds,

    -- * patterns
    sigPatAnn,
    conPat,
    patBind,
    tuplePat,

    -- * matches and expressions
    match,
    funRhs,
    grhsEqualAnn,
    grhsArrowAnn,
    matchesAnn,
    bracedMatchesAnn,
    stmtsAnn,
    caseAnn,
    lamAnn,
    doAnn,
    listAnn,
    tupleExpr,
    opApp,
    localBindsAnn,
    bindStmtAnn,
    letStmtAnn,

    -- * template haskell
    typeQuote,
    untypedBracket,
    untypedSplice,
  )
where

import qualified GHC.Data.Strict as Strict
import GHC.Hs
import GHC.Types.Basic (Boxity (Boxed))
import GHC.Types.Fixity (LexicalFixity (Prefix))
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc
  ( GenLocated (L),
    SrcSpan (..),
    mkRealSrcLoc,
    realSrcLocSpan,
  )
import GHC.Types.Var (Specificity)

-- | location relative to the previous token
relLoc :: DeltaPos -> a -> EpaLocation' a
relLoc = EpaDelta (RealSrcSpan (realSrcLocSpan (mkRealSrcLoc "fficxx" 1 1)) Strict.Nothing)

loc :: DeltaPos -> EpaLocation
loc delta = relLoc delta []

-- | keyword or punctuation token
tok :: DeltaPos -> EpToken s
tok = EpTok . loc

-- | token that also has a unicode variant
uniTok :: DeltaPos -> EpUniToken s u
uniTok delta = EpUniTok (loc delta) NormalSyntax

-- | token right after the previous one
tok0 :: EpToken s
tok0 = tok (SameLine 0)

-- | token after one space
tok1 :: EpToken s
tok1 = tok (SameLine 1)

-- | New line with two-space indentation from a top-level declaration.
indentedLine :: DeltaPos
indentedLine = DifferentLine 1 2

-- | Position of a class or instance member relative to the previous one.
-- From ghc-exactprint 1.14.1 (GHC 9.14), a class or instance body is a layout
-- block, so that columns are relative to its first member.
nextMemberDelta :: DeltaPos
#if __GLASGOW_HASKELL__ >= 914
nextMemberDelta = DifferentLine 1 0
#else
nextMemberDelta = indentedLine
#endif

commaAnn, semiAnn, vbarAnn :: DeltaPos -> TrailingAnn
commaAnn = AddCommaAnn . tok
semiAnn = AddSemiAnn . tok
vbarAnn = AddVbarAnn . tok

--
-- modules
--

moduleAnn ::
  -- | location of the module keyword
  EpaLocation ->
  AnnsModule
moduleAnn l = noAnn {am_mod = EpTok l, am_where = tok1}

mkAnnList :: (NoAnn a) => AnnListBrackets -> AnnList a
mkAnnList brackets = AnnList Nothing brackets [] noAnn []

exportListAnn :: AnnList (EpToken "hiding", [EpToken ","])
exportListAnn = mkAnnList (ListParens tok1 tok0)

ieAbs :: LIEWrappedName GhcPs -> IE GhcPs
ieAbs name = IEThingAbs Nothing name Nothing

ieAll :: LIEWrappedName GhcPs -> IE GhcPs
ieAll name = IEThingAll (Nothing, (tok0, tok0, tok0)) name Nothing

ieWith :: IEWildcard -> LIEWrappedName GhcPs -> [LIEWrappedName GhcPs] -> IE GhcPs
ieWith wild name subs =
  IEThingWith (Nothing, (tok0, tok0, NoEpTok, tok0)) name wild subs Nothing

ieModule :: LocatedA ModuleName -> IE GhcPs
ieModule = IEModuleContents (Nothing, tok0)

importAnn, importSourceAnn :: EpAnnImportDecl
importAnn = noAnn {importDeclAnnImport = tok0}
importSourceAnn = importAnn {importDeclAnnPragma = Just (loc (SameLine 1), tok1)}

importDecl :: LocatedA ModuleName -> ImportDecl GhcPs
#if __GLASGOW_HASKELL__ >= 914
importDecl name =
  ImportDecl
    { ideclExt =
        XImportDeclPass
          (EpAnn (loc (SameLine 0)) importAnn emptyComments)
          NoSourceText
          False,
      ideclName = name,
      ideclPkgQual = NoRawPkgQual,
      ideclSource = NotBoot,
      ideclSafe = False,
      ideclLevelSpec = NotLevelled,
      ideclQualified = NotQualified,
      ideclAs = Nothing,
      ideclImportList = Nothing
    }
#else
importDecl name =
  ImportDecl
    { ideclExt =
        XImportDeclPass
          (EpAnn (loc (SameLine 0)) importAnn emptyComments)
          NoSourceText
          False,
      ideclName = name,
      ideclPkgQual = NoRawPkgQual,
      ideclSource = NotBoot,
      ideclSafe = False,
      ideclQualified = NotQualified,
      ideclAs = Nothing,
      ideclImportList = Nothing
    }
#endif

foreignImport :: LIdP GhcPs -> LHsSigType GhcPs -> ForeignImport GhcPs -> ForeignDecl GhcPs
foreignImport = ForeignImport (tok0, tok1, uniTok (SameLine 1))

--
-- types
--

-- | parenthesized context
contextAnn ::
  -- | followed by a double arrow
  Bool ->
  -- | position of the open parenthesis
  DeltaPos ->
  AnnContext
contextAnn hasArrow delta =
  AnnContext
    { ac_darrow = if hasArrow then Just (uniTok (SameLine 1)) else Nothing,
      ac_open = [tok delta],
      ac_close = [tok0]
    }

forallTele :: [LHsTyVarBndr Specificity GhcPs] -> HsForAllTelescope GhcPs
forallTele = HsForAllInvis (EpAnn (loc (SameLine 0)) (uniTok (SameLine 0), tok0) emptyComments)

funTy :: LHsType GhcPs -> LHsType GhcPs -> HsType GhcPs
#if __GLASGOW_HASKELL__ >= 914
funTy = HsFunTy noExtField (HsUnannotated (EpArrow (uniTok (SameLine 1))))
#else
funTy = HsFunTy noExtField (HsUnrestrictedArrow (uniTok (SameLine 1)))
#endif

listTyAnn, tupleTyAnn :: AnnParen
listTyAnn = AnnParensSquare tok0 tok0
tupleTyAnn = AnnParens tok0 tok0

parTyAnn :: (EpToken "(", EpToken ")")
parTyAnn = (tok0, tok0)

tyVarBndr :: LIdP GhcPs -> HsTyVarBndr () GhcPs
tyVarBndr name =
  HsTvb
    { tvb_ext = noAnn,
      tvb_flag = (),
      tvb_var = HsBndrVar noExtField name,
      tvb_kind = HsBndrNoKind noExtField
    }

setBndrFlag :: flag -> HsTyVarBndr () GhcPs -> HsTyVarBndr flag GhcPs
setBndrFlag flag bndr = bndr {tvb_flag = flag}

--
-- declarations
--

dataDecl ::
  LIdP GhcPs ->
  LHsQTyVars GhcPs ->
  DataDefnCons (LConDecl GhcPs) ->
  HsDeriving GhcPs ->
  TyClDecl GhcPs
dataDecl name tyvars cons deriv =
  DataDecl noExtField name tyvars Prefix (HsDataDefn ann Nothing Nothing Nothing cons deriv)
  where
    ann = case cons of
      NewTypeCon _ -> noAnn {andd_newtype = tok0, andd_equal = tok1}
      DataTypeCons _ [] -> noAnn {andd_data = tok0}
      DataTypeCons _ _ -> noAnn {andd_data = tok0, andd_equal = tok1}

conFields :: [LHsType GhcPs] -> HsConDeclH98Details GhcPs
#if __GLASGOW_HASKELL__ >= 914
conFields = PrefixCon . fmap hsPlainTypeField
#else
conFields = PrefixCon noTypeArgs . fmap (HsScaled (HsUnrestrictedArrow noAnn))
#endif

derivingAnn :: EpToken "deriving"
derivingAnn = tok0

sigAnn :: AnnSig
sigAnn = AnnSig (uniTok (SameLine 1)) Nothing Nothing

classAnn :: AnnClassDecl
classAnn = noAnn {acd_class = tok0, acd_where = tok1}

instanceAnn :: AnnClsInstDecl
instanceAnn = noAnn {acid_instance = tok0, acid_where = tok1}

tyFamInst :: LIdP GhcPs -> [LHsType GhcPs] -> LHsType GhcPs -> TyFamInstDecl GhcPs
tyFamInst name args rhs =
  TyFamInstDecl (tok0, NoEpTok) $
    FamEqn
      { feqn_ext = ([], [], tok1),
        feqn_tycon = name,
        feqn_bndrs = HsOuterImplicit noExtField,
        feqn_pats = fmap (HsValArg noExtField) args,
        feqn_fixity = Prefix,
        feqn_rhs = rhs
      }

toLHsBinds :: [LHsBind GhcPs] -> LHsBinds GhcPs
toLHsBinds = id

--
-- patterns
--

sigPatAnn :: TokDcolon
sigPatAnn = uniTok (SameLine 1)

conPat :: LIdP GhcPs -> [LPat GhcPs] -> Pat GhcPs
#if __GLASGOW_HASKELL__ >= 914
conPat name = ConPat (Nothing, Nothing) name . PrefixCon
#else
conPat name = ConPat (Nothing, Nothing) name . PrefixCon []
#endif

patBind :: LPat GhcPs -> GRHSs GhcPs (LHsExpr GhcPs) -> HsBind GhcPs
#if __GLASGOW_HASKELL__ >= 914
patBind pat = PatBind noExtField pat (HsUnannotated EpPatBind)
#else
patBind pat = PatBind noExtField pat (HsNoMultAnn noExtField)
#endif

tuplePat :: [LPat GhcPs] -> Pat GhcPs
tuplePat pats = TuplePat (loc (SameLine 0), loc (SameLine 0)) pats Boxed

--
-- matches and expressions
--

match ::
  HsMatchContext (LIdP GhcPs) ->
  [LPat GhcPs] ->
  GRHSs GhcPs (LHsExpr GhcPs) ->
  Match GhcPs (LHsExpr GhcPs)
match ctxt pats = Match noExtField ctxt (L (loc (SameLine 0)) pats)

funRhs :: LIdP GhcPs -> HsMatchContext (LIdP GhcPs)
funRhs name = FunRhs name Prefix NoSrcStrict noAnn

grhsEqualAnn, grhsArrowAnn :: GrhsAnn
grhsEqualAnn = GrhsAnn Nothing (Left tok1)
grhsArrowAnn = GrhsAnn Nothing (Right (uniTok (SameLine 1)))

matchesAnn, bracedMatchesAnn, stmtsAnn :: AnnList (EpToken "where")
matchesAnn = mkAnnList ListNone
bracedMatchesAnn = mkAnnList (ListBraces tok0 tok0)
stmtsAnn = mkAnnList ListNone

caseAnn :: EpAnnHsCase
caseAnn = EpAnnHsCase tok0 tok1

lamAnn :: EpAnnLam
lamAnn = EpAnnLam tok0 Nothing

doAnn :: AnnList EpaLocation
doAnn = AnnList Nothing ListNone [] (loc (SameLine 1)) []

listAnn :: AnnList ()
listAnn = mkAnnList (ListSquare tok0 tok0)

tupleExpr :: [LHsExpr GhcPs] -> HsExpr GhcPs
tupleExpr exprs =
  ExplicitTuple (loc (SameLine 0), loc (SameLine 0)) (fmap (Present noExtField) exprs) Boxed

opApp :: LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs -> HsExpr GhcPs
opApp = OpApp noExtField

localBindsAnn ::
  -- | with the where keyword
  Bool ->
  AnnList (EpToken "where")
localBindsAnn withWhere =
  AnnList Nothing ListNone [] (if withWhere then tok0 else NoEpTok) []

bindStmtAnn :: EpUniToken "<-" "\8592"
bindStmtAnn = uniTok (SameLine 1)

letStmtAnn :: EpToken "let"
letStmtAnn = tok0

--
-- template haskell
--

typeQuote :: LHsType GhcPs -> HsQuote GhcPs
typeQuote = TypBr (tok0, uniTok (SameLine 0))

untypedBracket :: HsQuote GhcPs -> HsExpr GhcPs
untypedBracket = HsUntypedBracket noExtField

untypedSplice :: LHsExpr GhcPs -> HsUntypedSplice GhcPs
untypedSplice = HsUntypedSpliceExpr tok0
