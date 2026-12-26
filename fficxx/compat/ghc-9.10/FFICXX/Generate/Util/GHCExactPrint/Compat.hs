-- | GHC version dependent part of "FFICXX.Generate.Util.GHCExactPrint".
-- This is for GHC 9.10, where keywords are mostly lists of 'AddEpAnn'.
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

import GHC.Data.Bag (listToBag)
import GHC.Hs
import GHC.Types.Basic (Boxity (Boxed))
import GHC.Types.Fixity (LexicalFixity (Prefix))
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.Var (Specificity)

-- | location relative to the previous token
relLoc :: DeltaPos -> a -> EpaLocation' a
relLoc = EpaDelta

loc :: DeltaPos -> EpaLocation
loc delta = relLoc delta []

-- | keyword or punctuation token
tok :: DeltaPos -> EpToken s
tok = EpTok . loc

-- | token that also has a unicode variant
uniTok :: DeltaPos -> EpUniToken s u
uniTok delta = EpUniTok (loc delta) NormalSyntax

-- | keyword right after the previous token
kw0 :: AnnKeywordId -> AddEpAnn
kw0 k = AddEpAnn k (loc (SameLine 0))

-- | keyword after one space
kw1 :: AnnKeywordId -> AddEpAnn
kw1 k = AddEpAnn k (loc (SameLine 1))

-- | New line with two-space indentation from a top-level declaration.
-- ghc-exactprint counts this column from 1 before 1.12.
indentedLine :: DeltaPos
indentedLine = DifferentLine 1 3

-- | Position of a class or instance member relative to the previous one.
nextMemberDelta :: DeltaPos
nextMemberDelta = indentedLine

commaAnn, semiAnn, vbarAnn :: DeltaPos -> TrailingAnn
commaAnn = AddCommaAnn . loc
semiAnn = AddSemiAnn . loc
vbarAnn = AddVbarAnn . loc

--
-- modules
--

moduleAnn ::
  -- | location of the module keyword
  EpaLocation ->
  AnnsModule
moduleAnn l = noAnn {am_main = [AddEpAnn AnnModule l, kw1 AnnWhere]}

mkAnnList :: Maybe (AddEpAnn, AddEpAnn) -> [AddEpAnn] -> AnnList
mkAnnList brackets rest = AnnList Nothing (fmap fst brackets) (fmap snd brackets) rest []

exportListAnn :: AnnList
exportListAnn = mkAnnList (Just (kw1 AnnOpenP, kw0 AnnCloseP)) []

ieAbs :: LIEWrappedName GhcPs -> IE GhcPs
ieAbs name = IEThingAbs (Nothing, []) name Nothing

ieAll :: LIEWrappedName GhcPs -> IE GhcPs
ieAll name =
  IEThingAll (Nothing, [kw0 AnnOpenP, kw0 AnnDotdot, kw0 AnnCloseP]) name Nothing

ieWith :: IEWildcard -> LIEWrappedName GhcPs -> [LIEWrappedName GhcPs] -> IE GhcPs
ieWith wild name subs =
  IEThingWith (Nothing, [kw0 AnnOpenP, kw0 AnnDotdot, kw0 AnnCloseP]) name wild subs Nothing

ieModule :: LocatedA ModuleName -> IE GhcPs
ieModule = IEModuleContents (Nothing, [kw0 AnnModule])

importAnn, importSourceAnn :: EpAnnImportDecl
importAnn = noAnn {importDeclAnnImport = loc (SameLine 0)}
importSourceAnn =
  importAnn {importDeclAnnPragma = Just (loc (SameLine 1), loc (SameLine 1))}

importDecl :: LocatedA ModuleName -> ImportDecl GhcPs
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

foreignImport :: LIdP GhcPs -> LHsSigType GhcPs -> ForeignImport GhcPs -> ForeignDecl GhcPs
foreignImport = ForeignImport [kw0 AnnForeign, kw1 AnnImport, kw1 AnnDcolon]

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
    { ac_darrow = if hasArrow then Just (NormalSyntax, loc (SameLine 1)) else Nothing,
      ac_open = [loc delta],
      ac_close = [loc (SameLine 0)]
    }

forallTele :: [LHsTyVarBndr Specificity GhcPs] -> HsForAllTelescope GhcPs
forallTele = HsForAllInvis (EpAnn (loc (SameLine 0)) (kw0 AnnForall, kw0 AnnDot) emptyComments)

funTy :: LHsType GhcPs -> LHsType GhcPs -> HsType GhcPs
funTy = HsFunTy noExtField (HsUnrestrictedArrow (uniTok (SameLine 1)))

mkAnnParen :: ParenType -> AnnParen
mkAnnParen typ = AnnParen typ (loc (SameLine 0)) (loc (SameLine 0))

listTyAnn, parTyAnn, tupleTyAnn :: AnnParen
listTyAnn = mkAnnParen AnnParensSquare
parTyAnn = mkAnnParen AnnParens
tupleTyAnn = mkAnnParen AnnParens

tyVarBndr :: LIdP GhcPs -> HsTyVarBndr () GhcPs
tyVarBndr = UserTyVar [] ()

setBndrFlag :: flag -> HsTyVarBndr () GhcPs -> HsTyVarBndr flag GhcPs
setBndrFlag flag (UserTyVar x _ name) = UserTyVar x flag name
setBndrFlag flag (KindedTyVar x _ name kind) = KindedTyVar x flag name kind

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
  DataDecl ann name tyvars Prefix (HsDataDefn noExtField Nothing Nothing Nothing cons deriv)
  where
    ann = case cons of
      NewTypeCon _ -> [kw0 AnnNewtype, kw1 AnnEqual]
      DataTypeCons _ [] -> [kw0 AnnData]
      DataTypeCons _ _ -> [kw0 AnnData, kw1 AnnEqual]

conFields :: [LHsType GhcPs] -> HsConDeclH98Details GhcPs
conFields = PrefixCon noTypeArgs . fmap (HsScaled (HsUnrestrictedArrow noAnn))

derivingAnn :: [AddEpAnn]
derivingAnn = [kw0 AnnDeriving]

sigAnn :: AnnSig
sigAnn = AnnSig (kw1 AnnDcolon) []

classAnn, instanceAnn :: [AddEpAnn]
classAnn = [kw0 AnnClass, kw1 AnnWhere]
instanceAnn = [kw0 AnnInstance, kw1 AnnWhere]

tyFamInst :: LIdP GhcPs -> [LHsType GhcPs] -> LHsType GhcPs -> TyFamInstDecl GhcPs
tyFamInst name args rhs =
  TyFamInstDecl [kw0 AnnType] $
    FamEqn
      { feqn_ext = [kw1 AnnEqual],
        feqn_tycon = name,
        feqn_bndrs = HsOuterImplicit noExtField,
        feqn_pats = fmap (HsValArg noExtField) args,
        feqn_fixity = Prefix,
        feqn_rhs = rhs
      }

toLHsBinds :: [LHsBind GhcPs] -> LHsBinds GhcPs
toLHsBinds = listToBag

--
-- patterns
--

sigPatAnn :: [AddEpAnn]
sigPatAnn = [kw1 AnnDcolon]

conPat :: LIdP GhcPs -> [LPat GhcPs] -> Pat GhcPs
conPat name = ConPat [] name . PrefixCon []

patBind :: LPat GhcPs -> GRHSs GhcPs (LHsExpr GhcPs) -> HsBind GhcPs
patBind pat = PatBind noExtField pat (HsNoMultAnn noExtField)

tuplePat :: [LPat GhcPs] -> Pat GhcPs
tuplePat pats = TuplePat [kw0 AnnOpenP, kw0 AnnCloseP] pats Boxed

--
-- matches and expressions
--

match ::
  HsMatchContext (LIdP GhcPs) ->
  [LPat GhcPs] ->
  GRHSs GhcPs (LHsExpr GhcPs) ->
  Match GhcPs (LHsExpr GhcPs)
match = Match []

funRhs :: LIdP GhcPs -> HsMatchContext (LIdP GhcPs)
funRhs name = FunRhs name Prefix NoSrcStrict

grhsEqualAnn, grhsArrowAnn :: GrhsAnn
grhsEqualAnn = GrhsAnn Nothing (kw1 AnnEqual)
grhsArrowAnn = GrhsAnn Nothing (kw1 AnnRarrow)

matchesAnn, bracedMatchesAnn, stmtsAnn :: AnnList
matchesAnn = mkAnnList Nothing []
bracedMatchesAnn = mkAnnList (Just (kw0 AnnOpenC, kw0 AnnCloseC)) []
stmtsAnn = mkAnnList Nothing []

caseAnn :: EpAnnHsCase
caseAnn = EpAnnHsCase (loc (SameLine 0)) (loc (SameLine 1)) []

lamAnn :: [AddEpAnn]
lamAnn = [kw0 AnnLam]

doAnn, listAnn :: AnnList
doAnn = mkAnnList Nothing [kw1 AnnDo]
listAnn = mkAnnList (Just (kw0 AnnOpenS, kw0 AnnCloseS)) []

tupleExpr :: [LHsExpr GhcPs] -> HsExpr GhcPs
tupleExpr exprs =
  ExplicitTuple [kw0 AnnOpenP, kw0 AnnCloseP] (fmap (Present noExtField) exprs) Boxed

opApp :: LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs -> HsExpr GhcPs
opApp = OpApp []

localBindsAnn ::
  -- | with the where keyword
  Bool ->
  AnnList
localBindsAnn withWhere = mkAnnList Nothing [kw0 AnnWhere | withWhere]

bindStmtAnn, letStmtAnn :: [AddEpAnn]
bindStmtAnn = [kw1 AnnLarrow]
letStmtAnn = [kw0 AnnLet]

--
-- template haskell
--

typeQuote :: LHsType GhcPs -> HsQuote GhcPs
typeQuote = TypBr noExtField

-- NOTE: AnnOpen is printed according to the kind of the quote.
untypedBracket :: HsQuote GhcPs -> HsExpr GhcPs
untypedBracket = HsUntypedBracket [kw0 AnnOpen, kw0 AnnCloseQ]

untypedSplice :: LHsExpr GhcPs -> HsUntypedSplice GhcPs
untypedSplice = HsUntypedSpliceExpr [kw0 AnnDollar]
