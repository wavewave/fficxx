{-# LANGUAGE OverloadedStrings #-}

module FFICXX.Generate.Util.GHCExactPrint
  ( -- * DeclGroup
    DeclGroup (..),

    -- * utilities
    exactPrint,

    -- * module
    mkModule,
    mkModuleE,

    -- * import/export and FFI
    eabs,
    ethingall,
    ethingwith,
    evar,
    emodule,
    eWildCard,
    mkImport,
    mkImportSrc,
    mkForImpCcall,
    forD,

    -- * names
    unqual,

    -- * types
    mkTVar,
    tyForall,
    qualTy,
    tyapp,
    tycon,
    tyfun,
    tylist,
    tyParen,
    tyPtr,
    tyTupleBoxed,
    unit_tycon,
    mkTBind,

    -- * data/newtype declaration
    mkData,
    mkNewtype,
    conDecl,
    mkDeriving,

    -- * function
    mkFun,
    mkFun_,
    mkFunSig,
    mkBind,
    mkBind1,
    mkBind1_,

    -- * Typeclass
    cxEmpty,
    cxTuple,
    classA,
    mkClass,
    mkInstance,
    mkTypeFamInst,
    instD,

    -- * pattern
    mkPVar,
    mkPVarSig,
    pApp,
    pTuple,
    parP,
    wildcard,

    -- * expr
    app,
    caseE,
    con,
    doE,
    inapp,
    lamE,
    letE,
    letTopE,
    listE,
    mkVar,
    mkVarWithComment,
    op,
    par,
    strE,
    tupleE,
    valBinds,
    toLocalBinds,

    -- * stmt
    mkBindStmt,
    mkBodyStmt,
    mkLetStmt,
    pbind,
    pbind_,

    -- * template haskell expr
    bracketExp,
    parenSplice,
    typeBracket,
    tySplice,

    -- * doc
    comment,
  )
where

import Data.Foldable (toList)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty)
import Data.String (IsString (fromString))
import FFICXX.Generate.Util.GHCExactPrint.Compat
import GHC.Hs hiding (comment, mkBodyStmt, mkLetStmt, mkMatch)
import GHC.Types.Basic (Origin (FromSource))
import GHC.Types.Fixity (LexicalFixity (Prefix))
import GHC.Types.ForeignCall
  ( CCallConv (..),
    CCallTarget (StaticTarget),
    Safety (..),
  )
import GHC.Types.Name.Occurrence
  ( OccName,
    mkTyVarOcc,
    mkVarOcc,
  )
import GHC.Types.Name.Reader (RdrName (Unqual))
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.SrcLoc
  ( GenLocated (L),
    RealSrcSpan,
    mkRealSrcLoc,
    realSrcLocSpan,
  )
import GHC.Types.Var (Specificity (SpecifiedSpec))
import qualified Language.Haskell.GHC.ExactPrint as Exact

--
-- DeclGroup
--

data DeclGroup
  = DeclGroup [HsDecl GhcPs]
  | Comment String

--
-- utilities
--

-- | exact print
exactPrint :: (Exact.ExactPrint ast) => ast -> String
exactPrint = Exact.exactPrint

mkDeltaPos :: Int -> DeltaPos
mkDeltaPos nLines
  | nLines < -1 = error "mkDeltaPos: cannot go backward further"
  | nLines == -1 = SameLine 0
  | nLines == 0 = SameLine 1
  | otherwise = DifferentLine nLines 0

mkEpaDelta :: Int -> EpaLocation
mkEpaDelta nLines = relLoc (mkDeltaPos nLines) []

mkComment :: Int -> EpaCommentTok -> LEpaComment
mkComment nLines c =
  L
    (relLoc (mkDeltaPos nLines) NoComments)
    (EpaComment c defRealSrcSpan)

mkRelEpAnn :: Int -> ann -> EpAnn ann
mkRelEpAnn = mkRelEpAnn' . mkDeltaPos

mkRelEpAnn' :: DeltaPos -> ann -> EpAnn ann
mkRelEpAnn' delta ann = EpAnn (relLoc delta []) ann emptyComments

-- | Dummy location. Only relative positions matter in the generated code.
defRealSrcSpan :: RealSrcSpan
defRealSrcSpan = realSrcLocSpan (mkRealSrcLoc "fficxx" 1 1)

paragraphLines :: [a] -> [LocatedA a]
paragraphLines = paragraphLines' (mkDeltaPos 2)

-- | can place the group of items with arbitrary indentation.
paragraphLines' :: DeltaPos -> [a] -> [LocatedA a]
paragraphLines' delta zs =
  case zs of
    x : xs -> mkL' delta x : fmap (mkL 1) xs
    [] -> []

-- | Place the members of a class or instance body.
memberLines :: [a] -> [LocatedA a]
memberLines [] = []
memberLines (x : xs) = mkL' indentedLine x : fmap (mkL' nextMemberDelta) xs

noAnnListItem :: AnnListItem
noAnnListItem = AnnListItem []

mkL :: Int -> a -> LocatedA a
mkL = mkL' . mkDeltaPos

mkL' :: DeltaPos -> a -> LocatedA a
mkL' delta = L (mkRelEpAnn' delta noAnnListItem)

-- | Lay out declaration groups. As ghc-exactprint does not print 'DocDecl',
-- a comment is attached to the declaration that follows it.
-- NOTE: a comment with no following declaration is dropped.
formatDeclGroups :: [DeclGroup] -> [LHsDecl GhcPs]
formatDeclGroups = go []
  where
    go _ [] = []
    go cmts (Comment str : gs) = go (cmts ++ [mkComment 2 (EpaLineComment str)]) gs
    go cmts (DeclGroup decls : gs) =
      case paragraphLines decls of
        [] -> go cmts gs
        L ann d : ds -> L ann {comments = EpaComments cmts} d : ds ++ go [] gs

--
-- Modules
--

mkModule ::
  -- | Module name
  String ->
  -- | Pragmas
  [String] ->
  -- | imports
  [ImportDecl GhcPs] ->
  -- | body of the module (separated in groups)
  [DeclGroup] ->
  -- | resultant HsModule
  HsModule GhcPs
mkModule name pragmas idecls decls = mkModuleE name pragmas Nothing idecls decls

mkModuleE ::
  -- | Module name
  String ->
  -- | Pragmas
  [String] ->
  -- | module exports
  Maybe [IE GhcPs] ->
  -- | imports
  [ImportDecl GhcPs] ->
  -- | body of the module (separated in groups)
  [DeclGroup] ->
  -- | resultant HsModule
  HsModule GhcPs
mkModuleE name pragmas mies idecls declss =
  HsModule
    { hsmodExt =
        XModulePs
          { hsmodAnn = mkRelEpAnn (-1) annModule,
            hsmodLayout = EpVirtualBraces 1,
            hsmodDeprecMessage = Nothing,
            hsmodHaddockModHeader = Nothing
          },
      hsmodName = Just (mkL 0 (mkModuleName name)),
      hsmodExports =
        fmap (L (mkRelEpAnn (-1) exportListAnn) . tupleAnn) mies,
      hsmodImports = paragraphLines idecls,
      hsmodDecls = formatDeclGroups declss
    }
  where
    pragmaComments =
      fmap (\p -> mkComment 1 (EpaLineComment ("{-# LANGUAGE " <> p <> " #-}"))) pragmas
    annModule = moduleAnn (relLoc (mkDeltaPos 2) pragmaComments)

mkWrappedName :: String -> LIEWrappedName GhcPs
mkWrappedName = mkL (-1) . IEName noExtField . mkLIdP (-1)

eabs :: String -> IE GhcPs
eabs = ieAbs . mkWrappedName

ethingall :: String -> IE GhcPs
ethingall = ieAll . mkWrappedName

ethingwith :: IEWildcard -> String -> [String] -> IE GhcPs
ethingwith wild name subs =
  ieWith wild (mkWrappedName name) (tupleAnn (fmap (IEName noExtField . mkLIdP (-1)) subs))

evar :: String -> IE GhcPs
evar name = IEVar Nothing (mkWrappedName name) Nothing

emodule :: String -> IE GhcPs
emodule = ieModule . mkL 0 . mkModuleName

eWildCard :: Int -> IEWildcard
eWildCard = IEWildcard

--
-- Imports
--

mkImport ::
  -- | Module name
  String ->
  ImportDecl GhcPs
mkImport = importDecl . mkL 0 . mkModuleName

mkImportSrc ::
  -- | Module name
  String ->
  ImportDecl GhcPs
mkImportSrc name =
  (mkImport name)
    { ideclExt =
        XImportDeclPass (mkRelEpAnn (-1) importSourceAnn) (SourceText "{-# SOURCE") False,
      ideclSource = IsBoot
    }

mkForImpCcall ::
  Safety ->
  String ->
  String ->
  HsType GhcPs ->
  ForeignDecl GhcPs
mkForImpCcall safety quote fname typ =
  foreignImport lid lsigty forImp
  where
    quote' = fromString (show quote)
    lid = L (mkRelEpAnn' indentedLine (NameAnnTrailing [])) (unqual (mkVarOcc fname))
    lsigty = mkL 0 (mkSigType typ)
    forImp =
      CImport
        (L (mkEpaDelta 0) (SourceText quote'))
        (L (mkEpaDelta 0) CCallConv)
        (L (mkEpaDelta 0) safety)
        Nothing
        ( CFunction
            (StaticTarget (SourceText quote') (fromString quote) Nothing True)
        )

forD :: ForeignDecl GhcPs -> HsDecl GhcPs
forD = ForD noExtField

--
-- names
--

unqual :: OccName -> RdrName
unqual = Unqual

mkLIdP :: Int -> String -> LIdP GhcPs
mkLIdP nLines name = L (mkRelEpAnn nLines (NameAnnTrailing [])) id'
  where
    id' = unqual (mkVarOcc name)

--
-- types
--

tyForall ::
  NonEmpty (HsTyVarBndr () GhcPs) ->
  HsType GhcPs ->
  HsType GhcPs
tyForall tbnds typ =
  HsForAllTy
    { hst_xforall = noExtField,
      hst_tele = tele,
      hst_body = mkL (-1) typ
    }
  where
    tele =
      forallTele (fmap (mkL 0 . setBndrFlag SpecifiedSpec) (toList tbnds))

qualTy ::
  HsContext GhcPs ->
  HsType GhcPs ->
  HsType GhcPs
qualTy ctxt typ =
  HsQualTy
    { hst_xqual = noExtField,
      hst_ctxt = L (mkRelEpAnn (-1) annCtxt) ctxt,
      hst_body = mkL 0 typ
    }
  where
    annCtxt
      | null ctxt = noAnn
      | otherwise = contextAnn True (mkDeltaPos 0)

tycon :: String -> HsType GhcPs
tycon name =
  HsTyVar
    noAnn
    NotPromoted
    (L (mkRelEpAnn (-1) (NameAnnTrailing [])) (unqual (mkTyVarOcc name)))

-- TODO: deprecate this later
mkTVar :: String -> HsType GhcPs
mkTVar = tycon

tyapp :: HsType GhcPs -> HsType GhcPs -> HsType GhcPs
tyapp x y =
  HsAppTy noExtField lx ly
  where
    lx = mkL (-1) x
    ly = mkL 0 y

infixl 2 `tyapp`

tyfun :: HsType GhcPs -> HsType GhcPs -> HsType GhcPs
tyfun x y =
  funTy lx ly
  where
    lx = mkL (-1) x
    ly = mkL 0 y

infixr 2 `tyfun`

tylist :: HsType GhcPs -> HsType GhcPs
tylist x =
  HsListTy listTyAnn (mkL (-1) x)

tyParen :: HsType GhcPs -> HsType GhcPs
tyParen typ =
  HsParTy parTyAnn (mkL (-1) typ)

tyPtr :: HsType GhcPs
tyPtr = tycon "Ptr"

tyTupleBoxed :: [HsType GhcPs] -> HsType GhcPs
tyTupleBoxed typs =
  HsTupleTy tupleTyAnn HsBoxedOrConstraintTuple (tupleAnn typs)

unit_tycon :: HsType GhcPs
unit_tycon = tyTupleBoxed []

mkSigType :: HsType GhcPs -> HsSigType GhcPs
mkSigType typ =
  HsSig
    { sig_ext = noExtField,
      sig_bndrs = HsOuterImplicit noExtField,
      sig_body = mkL (-1) typ
    }

mkTBind :: String -> HsTyVarBndr () GhcPs
mkTBind = tyVarBndr . mkLIdP (-1)

mkQTvs :: [HsTyVarBndr () GhcPs] -> LHsQTyVars GhcPs
mkQTvs = HsQTvs noExtField . fmap (mkL 0 . setBndrFlag (HsBndrRequired noExtField))

--
-- data/newtype declaration
--

mkData ::
  -- | data type name
  String ->
  [HsTyVarBndr () GhcPs] ->
  [ConDecl GhcPs] ->
  HsDeriving GhcPs ->
  TyClDecl GhcPs
mkData name tbinds cdecls =
  dataDecl (mkLIdP 0 name) (mkQTvs tbinds) (DataTypeCons False lcdecls)
  where
    lcdecls = listSep' indentedLine vbarAnn cdecls

mkNewtype ::
  -- | newtype name
  String ->
  [HsTyVarBndr () GhcPs] ->
  ConDecl GhcPs ->
  HsDeriving GhcPs ->
  TyClDecl GhcPs
mkNewtype name tbinds cdecl =
  dataDecl (mkLIdP 0 name) (mkQTvs tbinds) (NewTypeCon (mkL 0 cdecl))

conDecl :: String -> [HsType GhcPs] -> ConDecl GhcPs
conDecl name typs =
  ConDeclH98
    { con_ext = noAnn,
      con_name = mkLIdP (-1) name,
      con_forall = False,
      con_ex_tvs = [],
      con_mb_cxt = Nothing,
      con_args = conFields (fmap (mkL 0 . tyParen) typs),
      con_doc = Nothing
    }

mkDeriving :: [HsType GhcPs] -> HsDeriving GhcPs
mkDeriving typs = [L (mkRelEpAnn 0 NoEpAnns) clause]
  where
    clause =
      HsDerivingClause
        { deriv_clause_ext = derivingAnn,
          deriv_clause_strategy = Nothing,
          deriv_clause_tys = L (mkRelEpAnn (-1) (contextAnn False (mkDeltaPos 0))) typs'
        }
    typs' = DctMulti noExtField (tupleAnn $ fmap mkSigType typs)

--
-- Function
--

mkFun ::
  -- | function name
  String ->
  -- | function type
  HsType GhcPs ->
  -- | arg pattern
  [Pat GhcPs] ->
  -- | RHS
  HsExpr GhcPs ->
  -- | where
  HsLocalBinds GhcPs ->
  -- | decls
  [HsDecl GhcPs]
mkFun fname typ pats rhs bnds =
  [ SigD noExtField (mkFunSig fname typ),
    ValD noExtField (mkBind1 fname pats rhs bnds)
  ]

mkFun_ ::
  -- | function name
  String ->
  -- | function type
  HsType GhcPs ->
  -- | arg pattern
  [Pat GhcPs] ->
  -- | RHS
  HsExpr GhcPs ->
  -- | decls
  [HsDecl GhcPs]
mkFun_ fname typ pats rhs = mkFun fname typ pats rhs (EmptyLocalBinds noExtField)

mkFunSig ::
  -- | function name
  String ->
  HsType GhcPs ->
  Sig GhcPs
mkFunSig fname typ =
  TypeSig sigAnn [mkLIdP (-1) fname] bndr
  where
    bndr = HsWC noExtField (mkL 0 (mkSigType typ))

-- | function binding with multiple clauses, as a member of an instance body
mkBind ::
  String ->
  [([Pat GhcPs], HsExpr GhcPs, HsLocalBinds GhcPs)] ->
  HsBind GhcPs
mkBind fname clauses =
  FunBind noExtField lid (MG FromSource (L (mkRelEpAnn (-1) matchesAnn) matches))
  where
    lid = mkLIdP (-1) fname
    deltas = mkDeltaPos (-1) : repeat nextMemberDelta
    matches = zipWith mkClause deltas clauses
    mkClause delta (pats, rhs, bnds) =
      mkL' delta (mkMatch (funRhs lid) pats rhs bnds)

mkBind1 ::
  String ->
  [Pat GhcPs] ->
  HsExpr GhcPs ->
  HsLocalBinds GhcPs ->
  HsBind GhcPs
mkBind1 fname pats rhs bnds =
  mkBind fname [(pats, rhs, bnds)]

mkBind1_ ::
  String ->
  [Pat GhcPs] ->
  HsExpr GhcPs ->
  HsBind GhcPs
mkBind1_ fname pats rhs = mkBind1 fname pats rhs (EmptyLocalBinds noExtField)

listSep' ::
  -- | position of the separator
  DeltaPos ->
  -- | separator
  (DeltaPos -> TrailingAnn) ->
  [a] ->
  [LocatedA a]
listSep' _ _ [] = []
listSep' _ _ (x : []) = [mkL (-1) x]
listSep' delta sep xs =
  fmap (L (mkRelEpAnn 0 (AnnListItem [sep delta]))) (init xs) ++ [mkL 0 (last xs)]

listSep :: (DeltaPos -> TrailingAnn) -> [a] -> [LocatedA a]
listSep = listSep' (mkDeltaPos (-1))

tupleAnn :: [a] -> [LocatedA a]
tupleAnn = listSep commaAnn

--
-- Typeclass
--

cxEmpty :: HsContext GhcPs
cxEmpty = []

cxTuple :: [HsType GhcPs] -> HsContext GhcPs
cxTuple = tupleAnn

classA :: String -> [HsType GhcPs] -> HsType GhcPs
classA name typs = List.foldl' tyapp (tycon name) typs'
  where
    typs' = fmap tyParen typs

mkClass ::
  HsContext GhcPs ->
  String ->
  [HsTyVarBndr () GhcPs] ->
  [Sig GhcPs] ->
  TyClDecl GhcPs
mkClass ctxt name tbnds sigs =
  ClassDecl
    { tcdCExt = (classAnn, EpVirtualBraces 2, NoAnnSortKey),
      tcdCtxt = Just (L (mkRelEpAnn 0 annCtxt) ctxt),
      tcdLName = mkLIdP 0 name,
      tcdTyVars = mkQTvs tbnds,
      tcdFixity = Prefix,
      tcdFDs = [],
      tcdSigs = memberLines sigs,
      tcdMeths = toLHsBinds [],
      tcdATs = [],
      tcdATDefs = [],
      tcdDocs = []
    }
  where
    annCtxt
      | null ctxt = noAnn
      | otherwise = contextAnn True (mkDeltaPos (-1))

mkInstance ::
  -- | Context
  HsContext GhcPs ->
  -- | Typeclass name
  String ->
  -- | instance types
  [HsType GhcPs] ->
  -- | instance type family declarations
  [TyFamInstDecl GhcPs] ->
  -- | instance function definitions
  [HsBind GhcPs] ->
  -- | resultant declaration
  ClsInstDecl GhcPs
mkInstance ctxt name typs tyfams bnds =
  ClsInstDecl
    { cid_ext = (Nothing, instanceAnn, NoAnnSortKey),
      cid_poly_ty =
        mkL (-1) (mkSigType typcls),
      cid_binds = toLHsBinds lbnds,
      cid_sigs = [],
      cid_tyfam_insts = ltyfams,
      cid_datafam_insts = [],
      cid_overlap_mode = Nothing
    }
  where
    -- type family instances are printed before bindings
    ltyfams = memberLines tyfams
    lbnds
      | null tyfams = memberLines bnds
      | otherwise = fmap (mkL' nextMemberDelta) bnds
    typcls =
      HsQualTy
        { hst_xqual = noExtField,
          hst_ctxt = L (mkRelEpAnn 0 annCtxt) ctxt,
          hst_body = mkL 0 insttyp
        }
    annCtxt
      | null ctxt = noAnn
      | otherwise = contextAnn True (mkDeltaPos (-1))
    insttyp = List.foldl' f (tycon name) typs
      where
        f acc x = tyapp acc (tyParen x)

mkTypeFamInst :: String -> [HsType GhcPs] -> HsType GhcPs -> TyFamInstDecl GhcPs
mkTypeFamInst name args typ =
  tyFamInst (mkLIdP 0 name) (fmap (mkL 0) args) (mkL 0 typ)

instD :: ClsInstDecl GhcPs -> HsDecl GhcPs
instD = InstD noExtField . ClsInstD noExtField

--
-- Pattern
--

mkPVar :: String -> Pat GhcPs
mkPVar name = VarPat noExtField (mkLIdP (-1) name)

mkPVarSig :: String -> HsType GhcPs -> Pat GhcPs
mkPVarSig name typ =
  SigPat
    sigPatAnn
    (mkL (-1) (mkPVar name))
    (HsPS (mkRelEpAnn (-1) NoEpAnns) (mkL 0 typ))

pApp :: String -> [Pat GhcPs] -> Pat GhcPs
pApp name = conPat (mkLIdP (-1) name) . fmap (mkL 0)

pTuple :: [Pat GhcPs] -> Pat GhcPs
pTuple = tuplePat . tupleAnn

parP :: Pat GhcPs -> Pat GhcPs
parP p = ParPat (tok (SameLine 0), tok (SameLine 0)) (mkL (-1) p)

wildcard :: Pat GhcPs
wildcard = WildPat noExtField

--
-- Expr
--

app :: HsExpr GhcPs -> HsExpr GhcPs -> HsExpr GhcPs
app x y =
  HsApp noExtField lx ly
  where
    lx = mkL (-1) x
    ly = mkL 0 y

caseE :: HsExpr GhcPs -> [(Pat GhcPs, HsExpr GhcPs)] -> HsExpr GhcPs
caseE expr matches =
  HsCase caseAnn (mkL 0 expr) grp
  where
    grp = MG FromSource (L (mkRelEpAnn (-1) bracedMatchesAnn) matches')
    matches' =
      listSep semiAnn $
        fmap (\(p, e) -> mkMatch CaseAlt [p] e (EmptyLocalBinds noExtField)) matches

-- NOTE: in ghc API, no difference between constructor and variable
con :: String -> HsExpr GhcPs
con = mkVar

doE :: [StmtLR GhcPs GhcPs (LHsExpr GhcPs)] -> HsExpr GhcPs
doE stmts =
  HsDo doAnn (DoExpr Nothing) (L (mkRelEpAnn (-1) stmtsAnn) lstmts)
  where
    lstmts = paragraphLines' indentedLine stmts

inapp ::
  -- | left arg
  HsExpr GhcPs ->
  -- | operator
  HsExpr GhcPs ->
  -- | right arg
  HsExpr GhcPs ->
  HsExpr GhcPs
inapp x o y =
  opApp lx lo ly
  where
    lx = mkL (-1) x
    lo = mkL (-1) o
    ly = mkL (-1) y

mkMatch ::
  HsMatchContext (LIdP GhcPs) ->
  [Pat GhcPs] ->
  HsExpr GhcPs ->
  HsLocalBinds GhcPs ->
  Match GhcPs (LHsExpr GhcPs)
mkMatch mctxt pats rhs bnds =
  match mctxt (fmap (mkL 0) pats) (mkGRHSs sepAnn rhs bnds)
  where
    sepAnn = case mctxt of
      LamAlt _ -> grhsArrowAnn
      CaseAlt -> grhsArrowAnn
      _ -> grhsEqualAnn

mkGRHSs ::
  -- | separator, i.e. "=" or "->"
  GrhsAnn ->
  HsExpr GhcPs ->
  HsLocalBinds GhcPs ->
  GRHSs GhcPs (LHsExpr GhcPs)
mkGRHSs ann rhs bnds =
  GRHSs
    { grhssExt = emptyComments,
      grhssGRHSs = pure (L (mkRelEpAnn (-1) NoEpAnns) grhs),
      grhssLocalBinds = bnds
    }
  where
    grhs = GRHS (mkRelEpAnn (-1) ann) [] (mkL 0 rhs)

-- | lambda expression, always enclosed in parentheses
lamE :: [Pat GhcPs] -> HsExpr GhcPs -> HsExpr GhcPs
lamE pats expr =
  par (HsLam lamAnn LamSingle grp)
  where
    grp = MG FromSource (L (mkRelEpAnn (-1) matchesAnn) [mkL (-1) lmatch])
    lmatch = mkMatch (LamAlt LamSingle) pats expr (EmptyLocalBinds noExtField)

-- | let expression inside another layout block
letE :: HsLocalBinds GhcPs -> HsExpr GhcPs -> HsExpr GhcPs
letE = letE' (DifferentLine 1 2)

-- | let expression that is directly the body of a top-level function
letTopE :: HsLocalBinds GhcPs -> HsExpr GhcPs -> HsExpr GhcPs
letTopE = letE' indentedLine

letE' :: DeltaPos -> HsLocalBinds GhcPs -> HsExpr GhcPs -> HsExpr GhcPs
letE' delta bnds expr =
  HsLet (tok delta, tok (mkDeltaPos 1)) bnds (mkL 0 expr)

listE :: [HsExpr GhcPs] -> HsExpr GhcPs
listE itms =
  case itms of
    -- NOTE: More correct way is to use GHC.Builtin.Names, but for codegen, this is enough.
    [] -> mkVar "[]"
    _ : _ -> ExplicitList listAnn (tupleAnn itms)

mkVar :: String -> HsExpr GhcPs
mkVar name =
  HsVar noExtField (mkLIdP (-1) name)

mkVarWithComment :: String -> String -> HsExpr GhcPs
mkVarWithComment name str =
  HsVar noExtField (L ann (unqual (mkVarOcc name)))
  where
    ann =
      (mkRelEpAnn (-1) (NameAnnTrailing []))
        { comments = EpaComments [mkComment 0 (EpaLineComment str)]
        }

op :: String -> HsExpr GhcPs
op = mkVar

par :: HsExpr GhcPs -> HsExpr GhcPs
par expr = HsPar (tok (SameLine 0), tok (SameLine 0)) (mkL (-1) expr)

infixl 2 `par`

strE :: String -> HsExpr GhcPs
strE str =
  HsLit noExtField (HsString (SourceText (fromString (show str))) (fromString str))

tupleE :: [HsExpr GhcPs] -> HsExpr GhcPs
tupleE = tupleExpr . tupleAnn

valBinds :: [HsBind GhcPs] -> HsValBinds GhcPs
valBinds bnds =
  ValBinds NoAnnSortKey (toLHsBinds lbnds) []
  where
    lbnds = paragraphLines' (SameLine 2) bnds

toLocalBinds :: Bool -> HsValBinds GhcPs -> HsLocalBinds GhcPs
toLocalBinds withWhere =
  HsValBinds (mkRelEpAnn' delta (localBindsAnn withWhere))
  where
    -- bindings of a let expression are inside a nested layout block
    delta = if withWhere then indentedLine else DifferentLine 1 2

--
-- Statements
--

mkBindStmt :: Pat GhcPs -> HsExpr GhcPs -> StmtLR GhcPs GhcPs (LHsExpr GhcPs)
mkBindStmt pat expr =
  BindStmt bindStmtAnn (mkL (-1) pat) (mkL 0 expr)

mkBodyStmt :: HsExpr GhcPs -> StmtLR GhcPs GhcPs (LHsExpr GhcPs)
mkBodyStmt expr =
  BodyStmt noExtField body noExtField noExtField
  where
    body = mkL (-1) expr

mkLetStmt :: [HsBind GhcPs] -> StmtLR GhcPs GhcPs (LHsExpr GhcPs)
mkLetStmt bnds =
  LetStmt letStmtAnn (toLocalBinds False $ valBinds bnds)

pbind :: Pat GhcPs -> HsExpr GhcPs -> HsLocalBinds GhcPs -> HsBind GhcPs
pbind pat expr bnds =
  patBind (mkL (-1) pat) (mkGRHSs grhsEqualAnn expr bnds)

pbind_ :: Pat GhcPs -> HsExpr GhcPs -> HsBind GhcPs
pbind_ p e = pbind p e (EmptyLocalBinds noExtField)

--
-- template haskell expr
--

bracketExp :: HsQuote GhcPs -> HsExpr GhcPs
bracketExp = untypedBracket

parenSplice :: HsExpr GhcPs -> HsUntypedSplice GhcPs
parenSplice expr = untypedSplice (mkL (-1) expr)

typeBracket :: HsType GhcPs -> HsQuote GhcPs
typeBracket typ =
  typeQuote (mkL (-1) typ)

tySplice :: HsUntypedSplice GhcPs -> HsType GhcPs
tySplice sp = HsSpliceTy noExtField sp

--
-- doc
--

comment :: String -> DeclGroup
comment = Comment
