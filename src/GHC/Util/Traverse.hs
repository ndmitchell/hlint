{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Direct pattern-matching traversals over GHC's parsed syntax tree.
--
-- These implement the exact same child order and reachability as
-- "GHC.Util.Uniplate" (and @Data.Generics.Uniplate.DataOnly@) for the hot
-- AST types (@LHsExpr@, @LPat@, @LHsType@, @LHsDecl@, @HsBind@, @AnnDecl@),
-- without going through 'Data.Data.gfoldl', 'Type.Reflection.TypeRep', or
-- runtime type-graph lookups.
module GHC.Util.Traverse
  ( -- * Expression traversals
    foldExprChildren
  , foldlExprChildren
  , exprChildren
  , foldExprUniverse
  , foldlExprUniverse
  , exprUniverse
  , replaceNthExpr
  , declTopExprs
  , foldlDeclTopExprs
  , bindTopExprs
  , declAllExprs
  , foldDeclExprs
  , foldlDeclExprs
  , exprHasSplicePat
  , exprHasQuasiQuote
  , exprHasLambda
    -- * Pattern traversals
  , foldPatChildren
  , foldlPatChildren
  , foldlDeclPats
  , patChildren
  , foldPatUniverse
  , patUniverse
  , replaceNthPat
  , declTopPats
  , declAllPats
  , patHasSplicePat
  , patHasExpr
    -- * Type traversals
  , foldTypeChildren
  , foldlTypeChildren
  , typeChildren
  , foldTypeUniverse
  , typeUniverse
  , replaceNthType
  , declTopTypes
  , clsInstBodyTypes
  , declConDeclFields
  , typeHasSplicePat
    -- * Bind and declaration traversals
  , declAllBinds
  , declAllLBinds
  , declAllDecls
  , foldlDeclRdrNames
  , declAllRdrNames
  , moduleAnnDecls
  ) where

import Control.Monad.Trans.State.Strict (State, evalState, get, put)
import Data.Data (Data)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import GHC.Data.BooleanFormula (BooleanFormula(..))
import GHC.Hs
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc
import Data.Generics.Uniplate.DataOnly qualified as U

---------------------------------------------------------------------
-- FOLD HELPERS

foldList :: (a -> r -> r) -> [a] -> r -> r
foldList f = go
  where
    go [] acc = acc
    go (x : xs) acc = f x (go xs acc)
{-# INLINE foldList #-}

foldMaybe :: (a -> r -> r) -> Maybe a -> r -> r
foldMaybe _ Nothing acc = acc
foldMaybe f (Just x) acc = f x acc
{-# INLINE foldMaybe #-}

foldNE :: (a -> r -> r) -> NE.NonEmpty a -> r -> r
foldNE f (x NE.:| xs) acc = f x (foldList f xs acc)
{-# INLINE foldNE #-}

---------------------------------------------------------------------
-- EXPRESSIONS: CHILDREN & UNIVERSE

-- | Right-fold over the immediate maximal 'LHsExpr' children of an 'LHsExpr',
--   in exact pre-order (matching 'GHC.Util.Uniplate.children').
foldExprChildren :: forall r. (LHsExpr GhcPs -> r -> r) -> LHsExpr GhcPs -> r -> r
foldExprChildren f (L _ e) acc = case e of
  HsVar{} -> acc
  HsUnboundVar{} -> acc
  HsOverLabel{} -> acc
  HsIPVar{} -> acc
  HsOverLit{} -> acc
  HsLit{} -> acc
  HsLam _ _ mg -> goMG mg acc
  HsApp _ e1 e2 -> f e1 (f e2 acc)
  HsAppType _ e1 (HsWC _ ty) -> f e1 (goType ty acc)
  OpApp _ e1 e2 e3 -> f e1 (f e2 (f e3 acc))
  NegApp _ e1 _ -> f e1 acc
  HsPar _ e1 -> f e1 acc
  SectionL _ e1 e2 -> f e1 (f e2 acc)
  SectionR _ e1 e2 -> f e1 (f e2 acc)
  ExplicitTuple _ args _ -> foldList goTupArg args acc
  ExplicitSum _ _ _ e1 -> f e1 acc
  HsCase _ e1 mg -> f e1 (goMG mg acc)
  HsIf _ e1 e2 e3 -> f e1 (f e2 (f e3 acc))
  HsMultiIf _ grhss -> foldList (goGRHS f) grhss acc
  HsLet _ binds e1 -> goLocalBinds binds (f e1 acc)
  HsDo _ _ (L _ stmts) -> foldList (goStmt f) stmts acc
  ExplicitList _ es -> foldList f es acc
  RecordCon _ _ (HsRecFields _ flds _) -> foldList goRecField flds acc
  RecordUpd _ e1 flds -> f e1 (goRecUpdFields flds acc)
  HsGetField _ e1 _ -> f e1 acc
  HsProjection{} -> acc
  ExprWithTySig _ e1 (HsWC _ (L _ (HsSig _ bndrs ty))) -> f e1 (goOuterBndrs bndrs (goType ty acc))
  ArithSeq _ _ info -> goArithSeq info acc
  HsTypedBracket _ e1 -> f e1 acc
  HsUntypedBracket _ q -> goQuote q acc
  HsTypedSplice _ e1 -> f e1 acc
  HsUntypedSplice _ sp -> goSplice sp acc
  HsProc _ pat cmdTop -> goPat pat (goCmdTop cmdTop acc)
  HsStatic _ e1 -> f e1 acc
  HsPragE _ _ e1 -> f e1 acc
  HsEmbTy _ (HsWC _ ty) -> goType ty acc
  HsForAll _ tele e1 -> goTele tele (f e1 acc)
  HsQual _ (L _ ctx) e1 -> foldList f ctx (f e1 acc)
  HsFunArr _ arr e1 e2 -> goExprArrow arr (f e1 (f e2 acc))
  where
    goExprArrow (HsExplicitMult _ m) = f m
    goExprArrow _ = id

    goTupArg (Present _ e1) = f e1
    goTupArg (Missing _) = id

    goRecField (L _ (HsFieldBind _ _ e1 _)) = f e1

    goRecUpdFields (RegularRecUpdFields _ fs) = foldList (\(L _ (HsFieldBind _ _ e1 _)) -> f e1) fs
    goRecUpdFields (OverloadedRecUpdFields _ fs) = foldList (\(L _ (HsFieldBind _ _ e1 _)) -> f e1) fs

    goArithSeq (From e1) = f e1
    goArithSeq (FromThen e1 e2) = f e1 . f e2
    goArithSeq (FromTo e1 e2) = f e1 . f e2
    goArithSeq (FromThenTo e1 e2 e3) = f e1 . f e2 . f e3

    goSplice (HsUntypedSpliceExpr _ e1) = f e1
    goSplice HsQuasiQuote{} = id

    goQuote (ExpBr _ e1) = f e1
    goQuote (PatBr _ p) = goPat p
    goQuote (DecBrL _ ds) = foldList goDecl ds
    goQuote (DecBrG _ g) = goGroup g
    goQuote (TypBr _ ty) = goType ty
    goQuote VarBr{} = id

    goMG (MG _ (L _ alts)) = foldList (goMatch f) alts
    goMGCmd (MG _ (L _ alts)) = foldList (goMatch goCmd) alts

    goMatch :: (body -> r -> r) -> LMatch GhcPs body -> r -> r
    goMatch fb (L _ (Match _ _ (L _ pats) grhss)) =
      foldList goPat pats . goGRHSs fb grhss

    goGRHSs :: (body -> r -> r) -> GRHSs GhcPs body -> r -> r
    goGRHSs fb (GRHSs _ grhss binds) =
      foldList (goGRHS fb) grhss . goLocalBinds binds

    goGRHS :: (body -> r -> r) -> LGRHS GhcPs body -> r -> r
    goGRHS fb (L _ (GRHS _ stmts body)) =
      foldList (goStmt f) stmts . fb body

    goStmt :: (body -> r -> r) -> LStmtLR GhcPs GhcPs body -> r -> r
    goStmt fb (L _ s) = case s of
      LastStmt _ body _ _ -> fb body
      BindStmt _ pat body -> goPat pat . fb body
      BodyStmt _ body _ _ -> fb body
      LetStmt _ binds -> goLocalBinds binds
      ParStmt _ blocks _ _ -> foldList (\(ParStmtBlock _ stmts _ _) -> foldList (goStmt f) stmts) blocks
      TransStmt _ _ stmts _ using mby _ _ _ ->
        foldList (goStmt f) stmts . f using . foldMaybe f mby
      RecStmt _ (L _ stmts) _ _ _ _ _ -> foldList (goStmt fb) stmts

    goCmdTop (L _ (HsCmdTop _ cmd)) = goCmd cmd

    goCmd (L _ c) = case c of
      HsCmdArrApp _ e1 e2 _ _ -> f e1 . f e2
      HsCmdArrForm _ e1 _ cmds -> f e1 . foldList goCmdTop cmds
      HsCmdApp _ cmd e1 -> goCmd cmd . f e1
      HsCmdLam _ _ mg -> goMGCmd mg
      HsCmdPar _ cmd -> goCmd cmd
      HsCmdCase _ e1 mg -> f e1 . goMGCmd mg
      HsCmdIf _ _ e1 c1 c2 -> f e1 . goCmd c1 . goCmd c2
      HsCmdLet _ binds cmd -> goLocalBinds binds . goCmd cmd
      HsCmdDo _ (L _ stmts) -> foldList (goStmt goCmd) stmts

    goLocalBinds (HsValBinds _ (ValBinds _ binds sigs)) =
      foldList goBind binds . foldList goSig sigs
    goLocalBinds (HsIPBinds _ (IPBinds _ binds)) =
      foldList (\(L _ (IPBind _ _ e1)) -> f e1) binds
    goLocalBinds EmptyLocalBinds{} = id

    goBind (L _ b) = goBindUnloc b

    goBindUnloc = \case
      FunBind _ _ mg -> goMG mg
      PatBind _ pat mult grhss -> goPat pat . goMultAnn mult . goGRHSs f grhss
      VarBind _ _ e1 -> f e1
      PatSynBind _ (PSB _ _ _ pat dir) -> goPat pat . goPatSynDir dir

    goPatSynDir (ExplicitBidirectional mg) = goMG mg
    goPatSynDir _ = id

    goMultAnn (HsMultAnn _ ty) = goType ty
    goMultAnn _ = id

    goPat (L _ p) = case p of
      WildPat{} -> id
      VarPat{} -> id
      LazyPat _ p1 -> goPat p1
      AsPat _ _ p1 -> goPat p1
      ParPat _ p1 -> goPat p1
      BangPat _ p1 -> goPat p1
      ListPat _ ps -> foldList goPat ps
      TuplePat _ ps _ -> foldList goPat ps
      OrPat _ ps -> foldNE goPat ps
      SumPat _ p1 _ _ -> goPat p1
      ConPat _ _ details -> goConPatDetails details
      ViewPat _ e1 p1 -> f e1 . goPat p1
      SplicePat _ sp -> goSplice sp
      LitPat{} -> id
      NPat{} -> id
      NPlusKPat{} -> id
      SigPat _ p1 (HsPS _ ty) -> goPat p1 . goType ty
      EmbTyPat _ (HsTP _ ty) -> goType ty
      InvisPat _ (HsTP _ ty) -> goType ty

    goConPatDetails (PrefixCon tyargs args) =
      foldList (\(HsConPatTyArg _ (HsTP _ ty)) -> goType ty) tyargs . foldList goPat args
    goConPatDetails (RecCon (HsRecFields _ flds _)) =
      foldList (\(L _ (HsFieldBind _ _ p1 _)) -> goPat p1) flds
    goConPatDetails (InfixCon p1 p2) = goPat p1 . goPat p2

    goType (L _ t) = case t of
      HsForAllTy _ tele ty -> goTele tele . goType ty
      HsQualTy _ (L _ ctx) ty -> foldList goType ctx . goType ty
      HsTyVar{} -> id
      HsAppTy _ t1 t2 -> goType t1 . goType t2
      HsAppKindTy _ t1 k -> goType t1 . goType k
      HsFunTy _ arr t1 t2 -> goTyArrow arr . goType t1 . goType t2
      HsListTy _ t1 -> goType t1
      HsTupleTy _ _ ts -> foldList goType ts
      HsSumTy _ ts -> foldList goType ts
      HsOpTy _ _ t1 _ t2 -> goType t1 . goType t2
      HsParTy _ t1 -> goType t1
      HsIParamTy _ _ t1 -> goType t1
      HsStarTy{} -> id
      HsKindSig _ t1 k -> goType t1 . goType k
      HsSpliceTy _ sp -> goSplice sp
      HsDocTy _ t1 _ -> goType t1
      HsBangTy _ _ t1 -> goType t1
      HsRecTy _ flds -> foldList goConDeclField flds
      HsExplicitListTy _ _ ts -> foldList goType ts
      HsExplicitTupleTy _ _ ts -> foldList goType ts
      HsTyLit{} -> id
      HsWildCardTy{} -> id

    goTyArrow (HsExplicitMult _ t1) = goType t1
    goTyArrow _ = id

    goTele (HsForAllVis _ tvbs) = foldList goTyVarBndr tvbs
    goTele (HsForAllInvis _ tvbs) = foldList goTyVarBndr tvbs

    goOuterBndrs :: HsOuterTyVarBndrs flag GhcPs -> r -> r
    goOuterBndrs HsOuterImplicit{} = id
    goOuterBndrs (HsOuterExplicit _ tvbs) = foldList goTyVarBndr tvbs

    goTyVarBndr :: LHsTyVarBndr flag GhcPs -> r -> r
    goTyVarBndr (L _ (HsTvb _ _ _ (HsBndrKind _ k))) = goType k
    goTyVarBndr _ = id

    goSigType (L _ (HsSig _ bndrs ty)) = goOuterBndrs bndrs . goType ty

    goConDeclField (L _ (ConDeclField _ _ ty _)) = goType ty

    goSig (L _ s) = goSigUnloc s

    goSigUnloc = \case
      TypeSig _ _ (HsWC _ st) -> goSigType st
      PatSynSig _ _ st -> goSigType st
      ClassOpSig _ _ _ st -> goSigType st
      SpecSig _ _ sts _ -> foldList goSigType sts
      SpecInstSig _ st -> goSigType st
      _ -> id

    goDecl (L _ d) = case d of
      TyClD _ td -> goTyClDecl td
      InstD _ ind -> goInstDecl ind
      DerivD _ (DerivDecl _ (HsWC _ st) mstrat _) -> goSigType st . foldMaybe goDerivStrat mstrat
      ValD _ b -> goBindUnloc b
      SigD _ s -> goSigUnloc s
      KindSigD _ (StandaloneKindSig _ _ st) -> goSigType st
      DefD _ (DefaultDecl _ _ ts) -> foldList goType ts
      ForD _ fd -> case fd of
        ForeignImport _ _ st _ -> goSigType st
        ForeignExport _ _ st _ -> goSigType st
      WarningD{} -> id
      AnnD _ (HsAnnotation _ _ e1) -> f e1
      RuleD _ (HsRules _ rs) -> foldList goRule rs
      SpliceD _ (SpliceDecl _ (L _ sp) _) -> goSplice sp
      DocD{} -> id
      RoleAnnotD{} -> id

    goRule (L _ (HsRule _ _ _ mtvs tmvs lhs rhs)) =
      foldMaybe (foldList goTyVarBndr) mtvs
        . foldList goRuleBndr tmvs
        . f lhs
        . f rhs

    goRuleBndr (L _ (RuleBndrSig _ _ (HsPS _ ty))) = goType ty
    goRuleBndr _ = id

    goTyClDecl = \case
      FamDecl _ fd -> goFamilyDecl fd
      SynDecl _ _ qtvs _ rhs -> goQTyVars qtvs . goType rhs
      DataDecl _ _ qtvs _ defn -> goQTyVars qtvs . goDataDefn defn
      ClassDecl _ mctx _ qtvs _ _ sigs meths ats atdefs _ ->
        foldMaybe (foldList goType . unLoc) mctx
          . goQTyVars qtvs
          . foldList goSig sigs
          . foldList goBind meths
          . foldList (goFamilyDecl . unLoc) ats
          . foldList (goTyFamInstDecl . unLoc) atdefs

    goQTyVars (HsQTvs _ tvbs) = foldList goTyVarBndr tvbs

    goFamilyDecl (FamilyDecl _ info _ _ qtvs _ (L _ res) _) =
      goFamilyInfo info . goQTyVars qtvs . goFamResSig res

    goFamilyInfo (ClosedTypeFamily (Just eqns)) = foldList (goFamEqn goType . unLoc) eqns
    goFamilyInfo _ = id

    goFamResSig (KindSig _ k) = goType k
    goFamResSig (TyVarSig _ tvb) = goTyVarBndr tvb
    goFamResSig NoSig{} = id

    goFamEqn :: (rhs -> r -> r) -> FamEqn GhcPs rhs -> r -> r
    goFamEqn frhs (FamEqn _ _ bndrs pats _ rhs) =
      goOuterBndrs bndrs . foldList goHsArg pats . frhs rhs

    goHsArg (HsValArg _ ty) = goType ty
    goHsArg (HsTypeArg _ k) = goType k
    goHsArg HsArgPar{} = id

    goDataDefn (HsDataDefn _ mctx _ mkind cons derivs) =
      foldMaybe (foldList goType . unLoc) mctx
        . foldMaybe goType mkind
        . goDataDefnCons cons
        . foldList goDerivingClause derivs

    goDataDefnCons (NewTypeCon c) = goConDecl c
    goDataDefnCons (DataTypeCons _ cs) = foldList goConDecl cs

    goConDecl (L _ (ConDeclGADT _ _ (L _ bndrs) mctx args res _)) =
      goOuterBndrs bndrs
        . foldMaybe (foldList goType . unLoc) mctx
        . goGADTArgs args
        . goType res
    goConDecl (L _ (ConDeclH98 _ _ _ exTvs mctx args _)) =
      foldList goTyVarBndr exTvs
        . foldMaybe (foldList goType . unLoc) mctx
        . goH98Args args

    goGADTArgs (PrefixConGADT _ args) = foldList goScaledType args
    goGADTArgs (RecConGADT _ (L _ flds)) = foldList goConDeclField flds

    goH98Args (PrefixCon _ args) = foldList goScaledType args
    goH98Args (RecCon (L _ flds)) = foldList goConDeclField flds
    goH98Args (InfixCon a b) = goScaledType a . goScaledType b

    goScaledType (HsScaled arr ty) = goTyArrow arr . goType ty

    goDerivingClause (L _ (HsDerivingClause _ mstrat (L _ tys))) =
      foldMaybe goDerivStrat mstrat . goDerivTys tys

    goDerivStrat (L _ (ViaStrategy (XViaStrategyPs _ st))) = goSigType st
    goDerivStrat _ = id

    goDerivTys (DctSingle _ st) = goSigType st
    goDerivTys (DctMulti _ sts) = foldList goSigType sts

    goInstDecl = \case
      ClsInstD _ (ClsInstDecl _ polyTy binds sigs tfis dfis _) ->
        goSigType polyTy
          . foldList goBind binds
          . foldList goSig sigs
          . foldList (goTyFamInstDecl . unLoc) tfis
          . foldList (goDataFamInstDecl . unLoc) dfis
      DataFamInstD _ d -> goDataFamInstDecl d
      TyFamInstD _ t -> goTyFamInstDecl t

    goTyFamInstDecl (TyFamInstDecl _ eqn) = goFamEqn goType eqn
    goDataFamInstDecl (DataFamInstDecl eqn) = goFamEqn goDataDefn eqn

    goGroup (HsGroup _ valds splcds tyclds derivds _ defds fords _ annds ruleds _) =
      goValBinds valds
        . foldList (\(L _ (SpliceDecl _ (L _ sp) _)) -> goSplice sp) splcds
        . foldList goTyClGroup tyclds
        . foldList (\(L _ (DerivDecl _ (HsWC _ st) mstrat _)) -> goSigType st . foldMaybe goDerivStrat mstrat) derivds
        . foldList (\(L _ (DefaultDecl _ _ ts)) -> foldList goType ts) defds
        . foldList goForD fords
        . foldList (\(L _ (HsAnnotation _ _ e1)) -> f e1) annds
        . foldList (\(L _ (HsRules _ rs)) -> foldList goRule rs) ruleds

    goValBinds (ValBinds _ binds sigs) = foldList goBind binds . foldList goSig sigs

    goTyClGroup (TyClGroup _ tyclds _ kisigs instds) =
      foldList (goTyClDecl . unLoc) tyclds
        . foldList (\(L _ (StandaloneKindSig _ _ st)) -> goSigType st) kisigs
        . foldList (goInstDecl . unLoc) instds

    goForD (L _ (ForeignImport _ _ st _)) = goSigType st
    goForD (L _ (ForeignExport _ _ st _)) = goSigType st

exprChildren :: LHsExpr GhcPs -> [LHsExpr GhcPs]
exprChildren e = foldExprChildren (:) e []
{-# INLINE exprChildren #-}

foldExprUniverse :: (LHsExpr GhcPs -> r -> r) -> LHsExpr GhcPs -> r -> r
foldExprUniverse f = go
  where
    go e acc = f e (foldExprChildren go e acc)
{-# INLINE foldExprUniverse #-}

exprUniverse :: LHsExpr GhcPs -> [LHsExpr GhcPs]
exprUniverse e = foldExprUniverse (:) e []
{-# INLINE exprUniverse #-}

-- | Maximal 'LHsExpr' subtrees of an 'LHsDecl' (matches @childrenBi@).
foldDeclTopExprs :: forall r. (LHsExpr GhcPs -> r -> r) -> LHsDecl GhcPs -> r -> r
foldDeclTopExprs f d =
  foldExprChildren f (noLocA (HsUntypedBracket noExtField (DecBrL (noAnn, noAnn, (noAnn, noAnn)) [d])))
{-# INLINE foldDeclTopExprs #-}

declTopExprs :: LHsDecl GhcPs -> [LHsExpr GhcPs]
declTopExprs d = foldDeclTopExprs (:) d []
{-# INLINE declTopExprs #-}

-- | Maximal 'LHsExpr' subtrees of an 'LHsBind' (matches @childrenBi@).
bindTopExprs :: LHsBind GhcPs -> [LHsExpr GhcPs]
bindTopExprs (L loc b) = declTopExprs (L loc (ValD noExtField b))
{-# INLINE bindTopExprs #-}

foldDeclExprs :: (LHsExpr GhcPs -> r -> r) -> LHsDecl GhcPs -> r -> r
foldDeclExprs f = foldDeclTopExprs (foldExprUniverse f)
{-# INLINE foldDeclExprs #-}

declAllExprs :: LHsDecl GhcPs -> [LHsExpr GhcPs]
declAllExprs d = foldDeclExprs (:) d []
{-# INLINE declAllExprs #-}

---------------------------------------------------------------------
-- PATTERNS: CHILDREN & UNIVERSE

-- | Right-fold over the immediate maximal 'LPat' children of an 'LPat',
--   in exact pre-order (matching 'GHC.Util.Uniplate.children').
foldPatChildren :: forall r. (LPat GhcPs -> r -> r) -> LPat GhcPs -> r -> r
foldPatChildren f (L _ p) acc = case p of
  WildPat{} -> acc
  VarPat{} -> acc
  LazyPat _ p1 -> f p1 acc
  AsPat _ _ p1 -> f p1 acc
  ParPat _ p1 -> f p1 acc
  BangPat _ p1 -> f p1 acc
  ListPat _ ps -> foldList f ps acc
  TuplePat _ ps _ -> foldList f ps acc
  OrPat _ ps -> foldNE f ps acc
  SumPat _ p1 _ _ -> f p1 acc
  ConPat _ _ details -> goConPatDetails details acc
  ViewPat _ e1 p1 -> goExpr e1 (f p1 acc)
  SplicePat _ sp -> goSplice sp acc
  LitPat{} -> acc
  NPat{} -> acc
  NPlusKPat{} -> acc
  SigPat _ p1 (HsPS _ ty) -> f p1 (goType ty acc)
  EmbTyPat _ (HsTP _ ty) -> goType ty acc
  InvisPat _ (HsTP _ ty) -> goType ty acc
  where
    goConPatDetails (PrefixCon tyargs args) =
      foldList (\(HsConPatTyArg _ (HsTP _ ty)) -> goType ty) tyargs . foldList f args
    goConPatDetails (RecCon (HsRecFields _ flds _)) =
      foldList (\(L _ (HsFieldBind _ _ p1 _)) -> f p1) flds
    goConPatDetails (InfixCon p1 p2) = f p1 . f p2

    goSplice (HsUntypedSpliceExpr _ e1) = goExpr e1
    goSplice HsQuasiQuote{} = id

    goExpr (L _ e) = case e of
      HsVar{} -> id
      HsUnboundVar{} -> id
      HsOverLabel{} -> id
      HsIPVar{} -> id
      HsOverLit{} -> id
      HsLit{} -> id
      HsLam _ _ mg -> goMG mg
      HsApp _ e1 e2 -> goExpr e1 . goExpr e2
      HsAppType _ e1 (HsWC _ ty) -> goExpr e1 . goType ty
      OpApp _ e1 e2 e3 -> goExpr e1 . goExpr e2 . goExpr e3
      NegApp _ e1 _ -> goExpr e1
      HsPar _ e1 -> goExpr e1
      SectionL _ e1 e2 -> goExpr e1 . goExpr e2
      SectionR _ e1 e2 -> goExpr e1 . goExpr e2
      ExplicitTuple _ args _ -> foldList goTupArg args
      ExplicitSum _ _ _ e1 -> goExpr e1
      HsCase _ e1 mg -> goExpr e1 . goMG mg
      HsIf _ e1 e2 e3 -> goExpr e1 . goExpr e2 . goExpr e3
      HsMultiIf _ grhss -> foldList (goGRHS goExpr) grhss
      HsLet _ binds e1 -> goLocalBinds binds . goExpr e1
      HsDo _ _ (L _ stmts) -> foldList (goStmt goExpr) stmts
      ExplicitList _ es -> foldList goExpr es
      RecordCon _ _ (HsRecFields _ flds _) -> foldList (\(L _ (HsFieldBind _ _ e1 _)) -> goExpr e1) flds
      RecordUpd _ e1 flds -> goExpr e1 . goRecUpdFields flds
      HsGetField _ e1 _ -> goExpr e1
      HsProjection{} -> id
      ExprWithTySig _ e1 (HsWC _ (L _ (HsSig _ bndrs ty))) -> goExpr e1 . goOuterBndrs bndrs . goType ty
      ArithSeq _ _ info -> goArithSeq info
      HsTypedBracket _ e1 -> goExpr e1
      HsUntypedBracket _ q -> goQuote q
      HsTypedSplice _ e1 -> goExpr e1
      HsUntypedSplice _ sp -> goSplice sp
      HsProc _ pat cmdTop -> f pat . goCmdTop cmdTop
      HsStatic _ e1 -> goExpr e1
      HsPragE _ _ e1 -> goExpr e1
      HsEmbTy _ (HsWC _ ty) -> goType ty
      HsForAll _ tele e1 -> goTele tele . goExpr e1
      HsQual _ (L _ ctx) e1 -> foldList goExpr ctx . goExpr e1
      HsFunArr _ arr e1 e2 -> goExprArrow arr . goExpr e1 . goExpr e2

    goExprArrow (HsExplicitMult _ m) = goExpr m
    goExprArrow _ = id

    goTupArg (Present _ e1) = goExpr e1
    goTupArg (Missing _) = id

    goRecUpdFields (RegularRecUpdFields _ fs) = foldList (\(L _ (HsFieldBind _ _ e1 _)) -> goExpr e1) fs
    goRecUpdFields (OverloadedRecUpdFields _ fs) = foldList (\(L _ (HsFieldBind _ _ e1 _)) -> goExpr e1) fs

    goArithSeq (From e1) = goExpr e1
    goArithSeq (FromThen e1 e2) = goExpr e1 . goExpr e2
    goArithSeq (FromTo e1 e2) = goExpr e1 . goExpr e2
    goArithSeq (FromThenTo e1 e2 e3) = goExpr e1 . goExpr e2 . goExpr e3

    goQuote (ExpBr _ e1) = goExpr e1
    goQuote (PatBr _ p1) = f p1
    goQuote (DecBrL _ ds) = foldList goDecl ds
    goQuote (DecBrG _ g) = goGroup g
    goQuote (TypBr _ ty) = goType ty
    goQuote VarBr{} = id

    goMG (MG _ (L _ alts)) = foldList (goMatch goExpr) alts
    goMGCmd (MG _ (L _ alts)) = foldList (goMatch goCmd) alts

    goMatch :: (body -> r -> r) -> LMatch GhcPs body -> r -> r
    goMatch fb (L _ (Match _ _ (L _ pats) grhss)) =
      foldList f pats . goGRHSs fb grhss

    goGRHSs :: (body -> r -> r) -> GRHSs GhcPs body -> r -> r
    goGRHSs fb (GRHSs _ grhss binds) =
      foldList (goGRHS fb) grhss . goLocalBinds binds

    goGRHS :: (body -> r -> r) -> LGRHS GhcPs body -> r -> r
    goGRHS fb (L _ (GRHS _ stmts body)) =
      foldList (goStmt goExpr) stmts . fb body

    goStmt :: (body -> r -> r) -> LStmtLR GhcPs GhcPs body -> r -> r
    goStmt fb (L _ s) = case s of
      LastStmt _ body _ _ -> fb body
      BindStmt _ pat body -> f pat . fb body
      BodyStmt _ body _ _ -> fb body
      LetStmt _ binds -> goLocalBinds binds
      ParStmt _ blocks _ _ -> foldList (\(ParStmtBlock _ stmts _ _) -> foldList (goStmt goExpr) stmts) blocks
      TransStmt _ _ stmts _ using mby _ _ _ ->
        foldList (goStmt goExpr) stmts . goExpr using . foldMaybe goExpr mby
      RecStmt _ (L _ stmts) _ _ _ _ _ -> foldList (goStmt fb) stmts

    goCmdTop (L _ (HsCmdTop _ cmd)) = goCmd cmd

    goCmd (L _ c) = case c of
      HsCmdArrApp _ e1 e2 _ _ -> goExpr e1 . goExpr e2
      HsCmdArrForm _ e1 _ cmds -> goExpr e1 . foldList goCmdTop cmds
      HsCmdApp _ cmd e1 -> goCmd cmd . goExpr e1
      HsCmdLam _ _ mg -> goMGCmd mg
      HsCmdPar _ cmd -> goCmd cmd
      HsCmdCase _ e1 mg -> goExpr e1 . goMGCmd mg
      HsCmdIf _ _ e1 c1 c2 -> goExpr e1 . goCmd c1 . goCmd c2
      HsCmdLet _ binds cmd -> goLocalBinds binds . goCmd cmd
      HsCmdDo _ (L _ stmts) -> foldList (goStmt goCmd) stmts

    goLocalBinds (HsValBinds _ (ValBinds _ binds sigs)) =
      foldList goBind binds . foldList goSig sigs
    goLocalBinds (HsIPBinds _ (IPBinds _ binds)) =
      foldList (\(L _ (IPBind _ _ e1)) -> goExpr e1) binds
    goLocalBinds EmptyLocalBinds{} = id

    goBind (L _ b) = goBindUnloc b

    goBindUnloc = \case
      FunBind _ _ mg -> goMG mg
      PatBind _ pat mult grhss -> f pat . goMultAnn mult . goGRHSs goExpr grhss
      VarBind _ _ e1 -> goExpr e1
      PatSynBind _ (PSB _ _ _ pat dir) -> f pat . goPatSynDir dir

    goPatSynDir (ExplicitBidirectional mg) = goMG mg
    goPatSynDir _ = id

    goMultAnn (HsMultAnn _ ty) = goType ty
    goMultAnn _ = id

    goType (L _ t) = case t of
      HsForAllTy _ tele ty -> goTele tele . goType ty
      HsQualTy _ (L _ ctx) ty -> foldList goType ctx . goType ty
      HsTyVar{} -> id
      HsAppTy _ t1 t2 -> goType t1 . goType t2
      HsAppKindTy _ t1 k -> goType t1 . goType k
      HsFunTy _ arr t1 t2 -> goTyArrow arr . goType t1 . goType t2
      HsListTy _ t1 -> goType t1
      HsTupleTy _ _ ts -> foldList goType ts
      HsSumTy _ ts -> foldList goType ts
      HsOpTy _ _ t1 _ t2 -> goType t1 . goType t2
      HsParTy _ t1 -> goType t1
      HsIParamTy _ _ t1 -> goType t1
      HsStarTy{} -> id
      HsKindSig _ t1 k -> goType t1 . goType k
      HsSpliceTy _ sp -> goSplice sp
      HsDocTy _ t1 _ -> goType t1
      HsBangTy _ _ t1 -> goType t1
      HsRecTy _ flds -> foldList goConDeclField flds
      HsExplicitListTy _ _ ts -> foldList goType ts
      HsExplicitTupleTy _ _ ts -> foldList goType ts
      HsTyLit{} -> id
      HsWildCardTy{} -> id

    goTyArrow (HsExplicitMult _ t1) = goType t1
    goTyArrow _ = id

    goTele (HsForAllVis _ tvbs) = foldList goTyVarBndr tvbs
    goTele (HsForAllInvis _ tvbs) = foldList goTyVarBndr tvbs

    goOuterBndrs :: HsOuterTyVarBndrs flag GhcPs -> r -> r
    goOuterBndrs HsOuterImplicit{} = id
    goOuterBndrs (HsOuterExplicit _ tvbs) = foldList goTyVarBndr tvbs

    goTyVarBndr :: LHsTyVarBndr flag GhcPs -> r -> r
    goTyVarBndr (L _ (HsTvb _ _ _ (HsBndrKind _ k))) = goType k
    goTyVarBndr _ = id

    goSigType (L _ (HsSig _ bndrs ty)) = goOuterBndrs bndrs . goType ty
    goConDeclField (L _ (ConDeclField _ _ ty _)) = goType ty

    goSig (L _ s) = goSigUnloc s

    goSigUnloc = \case
      TypeSig _ _ (HsWC _ st) -> goSigType st
      PatSynSig _ _ st -> goSigType st
      ClassOpSig _ _ _ st -> goSigType st
      SpecSig _ _ sts _ -> foldList goSigType sts
      SpecInstSig _ st -> goSigType st
      _ -> id

    goDecl (L _ d) = case d of
      TyClD _ td -> goTyClDecl td
      InstD _ ind -> goInstDecl ind
      DerivD _ (DerivDecl _ (HsWC _ st) mstrat _) -> goSigType st . foldMaybe goDerivStrat mstrat
      ValD _ b -> goBindUnloc b
      SigD _ s -> goSigUnloc s
      KindSigD _ (StandaloneKindSig _ _ st) -> goSigType st
      DefD _ (DefaultDecl _ _ ts) -> foldList goType ts
      ForD _ fd -> case fd of
        ForeignImport _ _ st _ -> goSigType st
        ForeignExport _ _ st _ -> goSigType st
      WarningD{} -> id
      AnnD _ (HsAnnotation _ _ e1) -> goExpr e1
      RuleD _ (HsRules _ rs) -> foldList goRule rs
      SpliceD _ (SpliceDecl _ (L _ sp) _) -> goSplice sp
      DocD{} -> id
      RoleAnnotD{} -> id

    goRule (L _ (HsRule _ _ _ mtvs tmvs lhs rhs)) =
      foldMaybe (foldList goTyVarBndr) mtvs
        . foldList goRuleBndr tmvs
        . goExpr lhs
        . goExpr rhs

    goRuleBndr (L _ (RuleBndrSig _ _ (HsPS _ ty))) = goType ty
    goRuleBndr _ = id

    goTyClDecl = \case
      FamDecl _ fd -> goFamilyDecl fd
      SynDecl _ _ qtvs _ rhs -> goQTyVars qtvs . goType rhs
      DataDecl _ _ qtvs _ defn -> goQTyVars qtvs . goDataDefn defn
      ClassDecl _ mctx _ qtvs _ _ sigs meths ats atdefs _ ->
        foldMaybe (foldList goType . unLoc) mctx
          . goQTyVars qtvs
          . foldList goSig sigs
          . foldList goBind meths
          . foldList (goFamilyDecl . unLoc) ats
          . foldList (goTyFamInstDecl . unLoc) atdefs

    goQTyVars (HsQTvs _ tvbs) = foldList goTyVarBndr tvbs

    goFamilyDecl (FamilyDecl _ info _ _ qtvs _ (L _ res) _) =
      goFamilyInfo info . goQTyVars qtvs . goFamResSig res

    goFamilyInfo (ClosedTypeFamily (Just eqns)) = foldList (goFamEqn goType . unLoc) eqns
    goFamilyInfo _ = id

    goFamResSig (KindSig _ k) = goType k
    goFamResSig (TyVarSig _ tvb) = goTyVarBndr tvb
    goFamResSig NoSig{} = id

    goFamEqn :: (rhs -> r -> r) -> FamEqn GhcPs rhs -> r -> r
    goFamEqn frhs (FamEqn _ _ bndrs pats _ rhs) =
      goOuterBndrs bndrs . foldList goHsArg pats . frhs rhs

    goHsArg (HsValArg _ ty) = goType ty
    goHsArg (HsTypeArg _ k) = goType k
    goHsArg HsArgPar{} = id

    goDataDefn (HsDataDefn _ mctx _ mkind cons derivs) =
      foldMaybe (foldList goType . unLoc) mctx
        . foldMaybe goType mkind
        . goDataDefnCons cons
        . foldList goDerivingClause derivs

    goDataDefnCons (NewTypeCon c) = goConDecl c
    goDataDefnCons (DataTypeCons _ cs) = foldList goConDecl cs

    goConDecl (L _ (ConDeclGADT _ _ (L _ bndrs) mctx args res _)) =
      goOuterBndrs bndrs
        . foldMaybe (foldList goType . unLoc) mctx
        . goGADTArgs args
        . goType res
    goConDecl (L _ (ConDeclH98 _ _ _ exTvs mctx args _)) =
      foldList goTyVarBndr exTvs
        . foldMaybe (foldList goType . unLoc) mctx
        . goH98Args args

    goGADTArgs (PrefixConGADT _ args) = foldList goScaledType args
    goGADTArgs (RecConGADT _ (L _ flds)) = foldList goConDeclField flds

    goH98Args (PrefixCon _ args) = foldList goScaledType args
    goH98Args (RecCon (L _ flds)) = foldList goConDeclField flds
    goH98Args (InfixCon a b) = goScaledType a . goScaledType b

    goScaledType (HsScaled arr ty) = goTyArrow arr . goType ty

    goDerivingClause (L _ (HsDerivingClause _ mstrat (L _ tys))) =
      foldMaybe goDerivStrat mstrat . goDerivTys tys

    goDerivStrat (L _ (ViaStrategy (XViaStrategyPs _ st))) = goSigType st
    goDerivStrat _ = id

    goDerivTys (DctSingle _ st) = goSigType st
    goDerivTys (DctMulti _ sts) = foldList goSigType sts

    goInstDecl = \case
      ClsInstD _ (ClsInstDecl _ polyTy binds sigs tfis dfis _) ->
        goSigType polyTy
          . foldList goBind binds
          . foldList goSig sigs
          . foldList (goTyFamInstDecl . unLoc) tfis
          . foldList (goDataFamInstDecl . unLoc) dfis
      DataFamInstD _ d -> goDataFamInstDecl d
      TyFamInstD _ t -> goTyFamInstDecl t

    goTyFamInstDecl (TyFamInstDecl _ eqn) = goFamEqn goType eqn
    goDataFamInstDecl (DataFamInstDecl eqn) = goFamEqn goDataDefn eqn

    goGroup (HsGroup _ valds splcds tyclds derivds _ defds fords _ annds ruleds _) =
      goValBinds valds
        . foldList (\(L _ (SpliceDecl _ (L _ sp) _)) -> goSplice sp) splcds
        . foldList goTyClGroup tyclds
        . foldList (\(L _ (DerivDecl _ (HsWC _ st) mstrat _)) -> goSigType st . foldMaybe goDerivStrat mstrat) derivds
        . foldList (\(L _ (DefaultDecl _ _ ts)) -> foldList goType ts) defds
        . foldList goForD fords
        . foldList (\(L _ (HsAnnotation _ _ e1)) -> goExpr e1) annds
        . foldList (\(L _ (HsRules _ rs)) -> foldList goRule rs) ruleds

    goValBinds (ValBinds _ binds sigs) = foldList goBind binds . foldList goSig sigs

    goTyClGroup (TyClGroup _ tyclds _ kisigs instds) =
      foldList (goTyClDecl . unLoc) tyclds
        . foldList (\(L _ (StandaloneKindSig _ _ st)) -> goSigType st) kisigs
        . foldList (goInstDecl . unLoc) instds

    goForD (L _ (ForeignImport _ _ st _)) = goSigType st
    goForD (L _ (ForeignExport _ _ st _)) = goSigType st

patChildren :: LPat GhcPs -> [LPat GhcPs]
patChildren p = foldPatChildren (:) p []
{-# INLINE patChildren #-}

foldPatUniverse :: (LPat GhcPs -> r -> r) -> LPat GhcPs -> r -> r
foldPatUniverse f = go
  where
    go p acc = f p (foldPatChildren go p acc)
{-# INLINE foldPatUniverse #-}

patUniverse :: LPat GhcPs -> [LPat GhcPs]
patUniverse p = foldPatUniverse (:) p []
{-# INLINE patUniverse #-}

foldDeclTopPats :: forall r. (LPat GhcPs -> r -> r) -> LHsDecl GhcPs -> r -> r
foldDeclTopPats f d =
  foldPatChildren f (noLocA (SplicePat noExtField (HsUntypedSpliceExpr noAnn (noLocA (HsUntypedBracket noExtField (DecBrL (noAnn, noAnn, (noAnn, noAnn)) [d]))))))
{-# INLINE foldDeclTopPats #-}

declTopPats :: LHsDecl GhcPs -> [LPat GhcPs]
declTopPats d = foldDeclTopPats (:) d []
{-# INLINE declTopPats #-}

declAllPats :: LHsDecl GhcPs -> [LPat GhcPs]
declAllPats d = foldDeclTopPats (foldPatUniverse (:)) d []
{-# INLINE declAllPats #-}

---------------------------------------------------------------------
-- TYPES: CHILDREN & UNIVERSE

-- | Right-fold over the immediate maximal 'LHsType' children of an 'LHsType',
--   in exact pre-order (matching 'GHC.Util.Uniplate.children').
foldTypeChildren :: forall r. (LHsType GhcPs -> r -> r) -> LHsType GhcPs -> r -> r
foldTypeChildren f (L _ t) acc = case t of
  HsForAllTy _ tele ty -> goTele tele (f ty acc)
  HsQualTy _ (L _ ctx) ty -> foldList f ctx (f ty acc)
  HsTyVar{} -> acc
  HsAppTy _ t1 t2 -> f t1 (f t2 acc)
  HsAppKindTy _ t1 k -> f t1 (f k acc)
  HsFunTy _ arr t1 t2 -> goTyArrow arr (f t1 (f t2 acc))
  HsListTy _ t1 -> f t1 acc
  HsTupleTy _ _ ts -> foldList f ts acc
  HsSumTy _ ts -> foldList f ts acc
  HsOpTy _ _ t1 _ t2 -> f t1 (f t2 acc)
  HsParTy _ t1 -> f t1 acc
  HsIParamTy _ _ t1 -> f t1 acc
  HsStarTy{} -> acc
  HsKindSig _ t1 k -> f t1 (f k acc)
  HsSpliceTy _ sp -> goSplice sp acc
  HsDocTy _ t1 _ -> f t1 acc
  HsBangTy _ _ t1 -> f t1 acc
  HsRecTy _ flds -> foldList goConDeclField flds acc
  HsExplicitListTy _ _ ts -> foldList f ts acc
  HsExplicitTupleTy _ _ ts -> foldList f ts acc
  HsTyLit{} -> acc
  HsWildCardTy{} -> acc
  where
    goTyArrow (HsExplicitMult _ t1) = f t1
    goTyArrow _ = id

    goTele (HsForAllVis _ tvbs) = foldList goTyVarBndr tvbs
    goTele (HsForAllInvis _ tvbs) = foldList goTyVarBndr tvbs

    goOuterBndrs :: HsOuterTyVarBndrs flag GhcPs -> r -> r
    goOuterBndrs HsOuterImplicit{} = id
    goOuterBndrs (HsOuterExplicit _ tvbs) = foldList goTyVarBndr tvbs

    goTyVarBndr :: LHsTyVarBndr flag GhcPs -> r -> r
    goTyVarBndr (L _ (HsTvb _ _ _ (HsBndrKind _ k))) = f k
    goTyVarBndr _ = id

    goSigType (L _ (HsSig _ bndrs ty)) = goOuterBndrs bndrs . f ty
    goConDeclField (L _ (ConDeclField _ _ ty _)) = f ty

    goSplice (HsUntypedSpliceExpr _ e1) = goExpr e1
    goSplice HsQuasiQuote{} = id

    goExpr (L _ e) = case e of
      HsVar{} -> id
      HsUnboundVar{} -> id
      HsOverLabel{} -> id
      HsIPVar{} -> id
      HsOverLit{} -> id
      HsLit{} -> id
      HsLam _ _ mg -> goMG mg
      HsApp _ e1 e2 -> goExpr e1 . goExpr e2
      HsAppType _ e1 (HsWC _ ty) -> goExpr e1 . f ty
      OpApp _ e1 e2 e3 -> goExpr e1 . goExpr e2 . goExpr e3
      NegApp _ e1 _ -> goExpr e1
      HsPar _ e1 -> goExpr e1
      SectionL _ e1 e2 -> goExpr e1 . goExpr e2
      SectionR _ e1 e2 -> goExpr e1 . goExpr e2
      ExplicitTuple _ args _ -> foldList goTupArg args
      ExplicitSum _ _ _ e1 -> goExpr e1
      HsCase _ e1 mg -> goExpr e1 . goMG mg
      HsIf _ e1 e2 e3 -> goExpr e1 . goExpr e2 . goExpr e3
      HsMultiIf _ grhss -> foldList (goGRHS goExpr) grhss
      HsLet _ binds e1 -> goLocalBinds binds . goExpr e1
      HsDo _ _ (L _ stmts) -> foldList (goStmt goExpr) stmts
      ExplicitList _ es -> foldList goExpr es
      RecordCon _ _ (HsRecFields _ flds _) -> foldList (\(L _ (HsFieldBind _ _ e1 _)) -> goExpr e1) flds
      RecordUpd _ e1 flds -> goExpr e1 . goRecUpdFields flds
      HsGetField _ e1 _ -> goExpr e1
      HsProjection{} -> id
      ExprWithTySig _ e1 (HsWC _ st) -> goExpr e1 . goSigType st
      ArithSeq _ _ info -> goArithSeq info
      HsTypedBracket _ e1 -> goExpr e1
      HsUntypedBracket _ q -> goQuote q
      HsTypedSplice _ e1 -> goExpr e1
      HsUntypedSplice _ sp -> goSplice sp
      HsProc _ pat cmdTop -> goPat pat . goCmdTop cmdTop
      HsStatic _ e1 -> goExpr e1
      HsPragE _ _ e1 -> goExpr e1
      HsEmbTy _ (HsWC _ ty) -> f ty
      HsForAll _ tele e1 -> goTele tele . goExpr e1
      HsQual _ (L _ ctx) e1 -> foldList goExpr ctx . goExpr e1
      HsFunArr _ arr e1 e2 -> goExprArrow arr . goExpr e1 . goExpr e2

    goExprArrow (HsExplicitMult _ m) = goExpr m
    goExprArrow _ = id

    goTupArg (Present _ e1) = goExpr e1
    goTupArg (Missing _) = id

    goRecUpdFields (RegularRecUpdFields _ fs) = foldList (\(L _ (HsFieldBind _ _ e1 _)) -> goExpr e1) fs
    goRecUpdFields (OverloadedRecUpdFields _ fs) = foldList (\(L _ (HsFieldBind _ _ e1 _)) -> goExpr e1) fs

    goArithSeq (From e1) = goExpr e1
    goArithSeq (FromThen e1 e2) = goExpr e1 . goExpr e2
    goArithSeq (FromTo e1 e2) = goExpr e1 . goExpr e2
    goArithSeq (FromThenTo e1 e2 e3) = goExpr e1 . goExpr e2 . goExpr e3

    goQuote (ExpBr _ e1) = goExpr e1
    goQuote (PatBr _ p) = goPat p
    goQuote (DecBrL _ ds) = foldList goDecl ds
    goQuote (DecBrG _ g) = goGroup g
    goQuote (TypBr _ ty) = f ty
    goQuote VarBr{} = id

    goMG (MG _ (L _ alts)) = foldList (goMatch goExpr) alts
    goMGCmd (MG _ (L _ alts)) = foldList (goMatch goCmd) alts

    goMatch :: (body -> r -> r) -> LMatch GhcPs body -> r -> r
    goMatch fb (L _ (Match _ _ (L _ pats) grhss)) =
      foldList goPat pats . goGRHSs fb grhss

    goGRHSs :: (body -> r -> r) -> GRHSs GhcPs body -> r -> r
    goGRHSs fb (GRHSs _ grhss binds) =
      foldList (goGRHS fb) grhss . goLocalBinds binds

    goGRHS :: (body -> r -> r) -> LGRHS GhcPs body -> r -> r
    goGRHS fb (L _ (GRHS _ stmts body)) =
      foldList (goStmt goExpr) stmts . fb body

    goStmt :: (body -> r -> r) -> LStmtLR GhcPs GhcPs body -> r -> r
    goStmt fb (L _ s) = case s of
      LastStmt _ body _ _ -> fb body
      BindStmt _ pat body -> goPat pat . fb body
      BodyStmt _ body _ _ -> fb body
      LetStmt _ binds -> goLocalBinds binds
      ParStmt _ blocks _ _ -> foldList (\(ParStmtBlock _ stmts _ _) -> foldList (goStmt goExpr) stmts) blocks
      TransStmt _ _ stmts _ using mby _ _ _ ->
        foldList (goStmt goExpr) stmts . goExpr using . foldMaybe goExpr mby
      RecStmt _ (L _ stmts) _ _ _ _ _ -> foldList (goStmt fb) stmts

    goCmdTop (L _ (HsCmdTop _ cmd)) = goCmd cmd

    goCmd (L _ c) = case c of
      HsCmdArrApp _ e1 e2 _ _ -> goExpr e1 . goExpr e2
      HsCmdArrForm _ e1 _ cmds -> goExpr e1 . foldList goCmdTop cmds
      HsCmdApp _ cmd e1 -> goCmd cmd . goExpr e1
      HsCmdLam _ _ mg -> goMGCmd mg
      HsCmdPar _ cmd -> goCmd cmd
      HsCmdCase _ e1 mg -> goExpr e1 . goMGCmd mg
      HsCmdIf _ _ e1 c1 c2 -> goExpr e1 . goCmd c1 . goCmd c2
      HsCmdLet _ binds cmd -> goLocalBinds binds . goCmd cmd
      HsCmdDo _ (L _ stmts) -> foldList (goStmt goCmd) stmts

    goLocalBinds (HsValBinds _ (ValBinds _ binds sigs)) =
      foldList goBind binds . foldList goSig sigs
    goLocalBinds (HsIPBinds _ (IPBinds _ binds)) =
      foldList (\(L _ (IPBind _ _ e1)) -> goExpr e1) binds
    goLocalBinds EmptyLocalBinds{} = id

    goBind (L _ b) = goBindUnloc b

    goBindUnloc = \case
      FunBind _ _ mg -> goMG mg
      PatBind _ pat mult grhss -> goPat pat . goMultAnn mult . goGRHSs goExpr grhss
      VarBind _ _ e1 -> goExpr e1
      PatSynBind _ (PSB _ _ _ pat dir) -> goPat pat . goPatSynDir dir

    goPatSynDir (ExplicitBidirectional mg) = goMG mg
    goPatSynDir _ = id

    goMultAnn (HsMultAnn _ ty) = f ty
    goMultAnn _ = id

    goPat (L _ p) = case p of
      WildPat{} -> id
      VarPat{} -> id
      LazyPat _ p1 -> goPat p1
      AsPat _ _ p1 -> goPat p1
      ParPat _ p1 -> goPat p1
      BangPat _ p1 -> goPat p1
      ListPat _ ps -> foldList goPat ps
      TuplePat _ ps _ -> foldList goPat ps
      OrPat _ ps -> foldNE goPat ps
      SumPat _ p1 _ _ -> goPat p1
      ConPat _ _ details -> goConPatDetails details
      ViewPat _ e1 p1 -> goExpr e1 . goPat p1
      SplicePat _ sp -> goSplice sp
      LitPat{} -> id
      NPat{} -> id
      NPlusKPat{} -> id
      SigPat _ p1 (HsPS _ ty) -> goPat p1 . f ty
      EmbTyPat _ (HsTP _ ty) -> f ty
      InvisPat _ (HsTP _ ty) -> f ty

    goConPatDetails (PrefixCon tyargs args) =
      foldList (\(HsConPatTyArg _ (HsTP _ ty)) -> f ty) tyargs . foldList goPat args
    goConPatDetails (RecCon (HsRecFields _ flds _)) =
      foldList (\(L _ (HsFieldBind _ _ p1 _)) -> goPat p1) flds
    goConPatDetails (InfixCon p1 p2) = goPat p1 . goPat p2

    goSig (L _ s) = goSigUnloc s

    goSigUnloc = \case
      TypeSig _ _ (HsWC _ st) -> goSigType st
      PatSynSig _ _ st -> goSigType st
      ClassOpSig _ _ _ st -> goSigType st
      SpecSig _ _ sts _ -> foldList goSigType sts
      SpecInstSig _ st -> goSigType st
      _ -> id

    goDecl (L _ d) = case d of
      TyClD _ td -> goTyClDecl td
      InstD _ ind -> goInstDecl ind
      DerivD _ (DerivDecl _ (HsWC _ st) mstrat _) -> goSigType st . foldMaybe goDerivStrat mstrat
      ValD _ b -> goBindUnloc b
      SigD _ s -> goSigUnloc s
      KindSigD _ (StandaloneKindSig _ _ st) -> goSigType st
      DefD _ (DefaultDecl _ _ ts) -> foldList f ts
      ForD _ fd -> case fd of
        ForeignImport _ _ st _ -> goSigType st
        ForeignExport _ _ st _ -> goSigType st
      WarningD{} -> id
      AnnD _ (HsAnnotation _ _ e1) -> goExpr e1
      RuleD _ (HsRules _ rs) -> foldList goRule rs
      SpliceD _ (SpliceDecl _ (L _ sp) _) -> goSplice sp
      DocD{} -> id
      RoleAnnotD{} -> id

    goRule (L _ (HsRule _ _ _ mtvs tmvs lhs rhs)) =
      foldMaybe (foldList goTyVarBndr) mtvs
        . foldList goRuleBndr tmvs
        . goExpr lhs
        . goExpr rhs

    goRuleBndr (L _ (RuleBndrSig _ _ (HsPS _ ty))) = f ty
    goRuleBndr _ = id

    goTyClDecl = \case
      FamDecl _ fd -> goFamilyDecl fd
      SynDecl _ _ qtvs _ rhs -> goQTyVars qtvs . f rhs
      DataDecl _ _ qtvs _ defn -> goQTyVars qtvs . goDataDefn defn
      ClassDecl _ mctx _ qtvs _ _ sigs meths ats atdefs _ ->
        foldMaybe (foldList f . unLoc) mctx
          . goQTyVars qtvs
          . foldList goSig sigs
          . foldList goBind meths
          . foldList (goFamilyDecl . unLoc) ats
          . foldList (goTyFamInstDecl . unLoc) atdefs

    goQTyVars (HsQTvs _ tvbs) = foldList goTyVarBndr tvbs

    goFamilyDecl (FamilyDecl _ info _ _ qtvs _ (L _ res) _) =
      goFamilyInfo info . goQTyVars qtvs . goFamResSig res

    goFamilyInfo (ClosedTypeFamily (Just eqns)) = foldList (goFamEqn f . unLoc) eqns
    goFamilyInfo _ = id

    goFamResSig (KindSig _ k) = f k
    goFamResSig (TyVarSig _ tvb) = goTyVarBndr tvb
    goFamResSig NoSig{} = id

    goFamEqn :: (rhs -> r -> r) -> FamEqn GhcPs rhs -> r -> r
    goFamEqn frhs (FamEqn _ _ bndrs pats _ rhs) =
      goOuterBndrs bndrs . foldList goHsArg pats . frhs rhs

    goHsArg (HsValArg _ ty) = f ty
    goHsArg (HsTypeArg _ k) = f k
    goHsArg HsArgPar{} = id

    goDataDefn (HsDataDefn _ mctx _ mkind cons derivs) =
      foldMaybe (foldList f . unLoc) mctx
        . foldMaybe f mkind
        . goDataDefnCons cons
        . foldList goDerivingClause derivs

    goDataDefnCons (NewTypeCon c) = goConDecl c
    goDataDefnCons (DataTypeCons _ cs) = foldList goConDecl cs

    goConDecl (L _ (ConDeclGADT _ _ (L _ bndrs) mctx args res _)) =
      goOuterBndrs bndrs
        . foldMaybe (foldList f . unLoc) mctx
        . goGADTArgs args
        . f res
    goConDecl (L _ (ConDeclH98 _ _ _ exTvs mctx args _)) =
      foldList goTyVarBndr exTvs
        . foldMaybe (foldList f . unLoc) mctx
        . goH98Args args

    goGADTArgs (PrefixConGADT _ args) = foldList goScaledType args
    goGADTArgs (RecConGADT _ (L _ flds)) = foldList goConDeclField flds

    goH98Args (PrefixCon _ args) = foldList goScaledType args
    goH98Args (RecCon (L _ flds)) = foldList goConDeclField flds
    goH98Args (InfixCon a b) = goScaledType a . goScaledType b

    goScaledType (HsScaled arr ty) = goTyArrow arr . f ty

    goDerivingClause (L _ (HsDerivingClause _ mstrat (L _ tys))) =
      foldMaybe goDerivStrat mstrat . goDerivTys tys

    goDerivStrat (L _ (ViaStrategy (XViaStrategyPs _ st))) = goSigType st
    goDerivStrat _ = id

    goDerivTys (DctSingle _ st) = goSigType st
    goDerivTys (DctMulti _ sts) = foldList goSigType sts

    goInstDecl = \case
      ClsInstD _ (ClsInstDecl _ polyTy binds sigs tfis dfis _) ->
        goSigType polyTy
          . foldList goBind binds
          . foldList goSig sigs
          . foldList (goTyFamInstDecl . unLoc) tfis
          . foldList (goDataFamInstDecl . unLoc) dfis
      DataFamInstD _ d -> goDataFamInstDecl d
      TyFamInstD _ t -> goTyFamInstDecl t

    goTyFamInstDecl (TyFamInstDecl _ eqn) = goFamEqn f eqn
    goDataFamInstDecl (DataFamInstDecl eqn) = goFamEqn goDataDefn eqn

    goGroup (HsGroup _ valds splcds tyclds derivds _ defds fords _ annds ruleds _) =
      goValBinds valds
        . foldList (\(L _ (SpliceDecl _ (L _ sp) _)) -> goSplice sp) splcds
        . foldList goTyClGroup tyclds
        . foldList (\(L _ (DerivDecl _ (HsWC _ st) mstrat _)) -> goSigType st . foldMaybe goDerivStrat mstrat) derivds
        . foldList (\(L _ (DefaultDecl _ _ ts)) -> foldList f ts) defds
        . foldList goForD fords
        . foldList (\(L _ (HsAnnotation _ _ e1)) -> goExpr e1) annds
        . foldList (\(L _ (HsRules _ rs)) -> foldList goRule rs) ruleds

    goValBinds (ValBinds _ binds sigs) = foldList goBind binds . foldList goSig sigs

    goTyClGroup (TyClGroup _ tyclds _ kisigs instds) =
      foldList (goTyClDecl . unLoc) tyclds
        . foldList (\(L _ (StandaloneKindSig _ _ st)) -> goSigType st) kisigs
        . foldList (goInstDecl . unLoc) instds

    goForD (L _ (ForeignImport _ _ st _)) = goSigType st
    goForD (L _ (ForeignExport _ _ st _)) = goSigType st

typeChildren :: LHsType GhcPs -> [LHsType GhcPs]
typeChildren t = foldTypeChildren (:) t []
{-# INLINE typeChildren #-}

foldTypeUniverse :: (LHsType GhcPs -> r -> r) -> LHsType GhcPs -> r -> r
foldTypeUniverse f = go
  where
    go t acc = f t (foldTypeChildren go t acc)
{-# INLINE foldTypeUniverse #-}

typeUniverse :: LHsType GhcPs -> [LHsType GhcPs]
typeUniverse t = foldTypeUniverse (:) t []
{-# INLINE typeUniverse #-}

foldDeclTopTypes :: forall r. (LHsType GhcPs -> r -> r) -> LHsDecl GhcPs -> r -> r
foldDeclTopTypes f d =
  foldTypeChildren f (noLocA (HsSpliceTy noExtField (HsUntypedSpliceExpr noAnn (noLocA (HsUntypedBracket noExtField (DecBrL (noAnn, noAnn, (noAnn, noAnn)) [d]))))))
{-# INLINE foldDeclTopTypes #-}

declTopTypes :: LHsDecl GhcPs -> [LHsType GhcPs]
declTopTypes d = foldDeclTopTypes (:) d []
{-# INLINE declTopTypes #-}

---------------------------------------------------------------------
-- CONDECL FIELDS, BINDS, ANNDECLS, SPLICE PATS

-- | Maximal 'LConDeclField' subtrees of an 'LHsDecl' (matches @childrenBi@).
--   In GHC's syntax tree, 'ConDeclField' appears in data/newtype/GADT record
--   constructors and inside 'HsRecTy' in types.
declConDeclFields :: LHsDecl GhcPs -> [LConDeclField GhcPs]
declConDeclFields d = goDecl d []
  where
    goDecl (L _ (TyClD _ (DataDecl _ _ _ _ defn))) = goDataDefn defn
    goDecl (L _ (InstD _ (DataFamInstD _ (DataFamInstDecl (FamEqn _ _ _ _ _ defn))))) = goDataDefn defn
    goDecl (L _ (InstD _ (ClsInstD _ (ClsInstDecl _ _ _ _ _ dfis _)))) =
      foldList (\(L _ (DataFamInstDecl (FamEqn _ _ _ _ _ defn))) -> goDataDefn defn) dfis
    goDecl _ = id

    goDataDefn (HsDataDefn _ _ _ _ cons _) = case cons of
      NewTypeCon c -> goConDecl c
      DataTypeCons _ cs -> foldList goConDecl cs

    goConDecl (L _ (ConDeclH98 _ _ _ _ _ (RecCon (L _ flds)) _)) = foldList (:) flds
    goConDecl (L _ (ConDeclGADT _ _ _ _ (RecConGADT _ (L _ flds)) _ _)) = foldList (:) flds
    goConDecl _ = id

-- | All 'HsBind' nodes in a declaration (matches @universeBi :: LHsDecl GhcPs -> [HsBind GhcPs]@).
declAllBinds :: LHsDecl GhcPs -> [HsBind GhcPs]
declAllBinds d = goDecl d []
  where
    goDecl (L _ (ValD _ b)) = goBind b
    goDecl (L _ (TyClD _ (ClassDecl _ _ _ _ _ _ _ meths _ _ _))) = foldList (goBind . unLoc) meths
    goDecl (L _ (InstD _ (ClsInstD _ (ClsInstDecl _ _ binds _ _ _ _)))) = foldList (goBind . unLoc) binds
    goDecl (L _ (AnnD _ (HsAnnotation _ _ e))) = goExpr e
    goDecl (L _ (RuleD _ (HsRules _ rs))) = foldList (\(L _ (HsRule _ _ _ _ _ lhs rhs)) -> goExpr lhs . goExpr rhs) rs
    goDecl (L _ (SpliceD _ (SpliceDecl _ (L _ sp) _))) = goSplice sp
    goDecl _ = id

    goBind b acc = b : case b of
      FunBind _ _ mg -> goMG mg acc
      PatBind _ pat _ grhss -> goPat pat (goGRHSs goExpr grhss acc)
      VarBind _ _ e -> goExpr e acc
      PatSynBind _ (PSB _ _ _ pat dir) -> goPat pat (goPatSynDir dir acc)

    goPatSynDir (ExplicitBidirectional mg) = goMG mg
    goPatSynDir _ = id

    goLocalBinds (HsValBinds _ (ValBinds _ binds _)) = foldList (goBind . unLoc) binds
    goLocalBinds (HsIPBinds _ (IPBinds _ binds)) = foldList (\(L _ (IPBind _ _ e)) -> goExpr e) binds
    goLocalBinds EmptyLocalBinds{} = id

    goMG (MG _ (L _ alts)) = foldList (goMatch goExpr) alts
    goMGCmd (MG _ (L _ alts)) = foldList (goMatch goCmd) alts

    goMatch :: (body -> [HsBind GhcPs] -> [HsBind GhcPs]) -> LMatch GhcPs body -> [HsBind GhcPs] -> [HsBind GhcPs]
    goMatch fb (L _ (Match _ _ (L _ pats) grhss)) = foldList goPat pats . goGRHSs fb grhss
    goGRHSs :: (body -> [HsBind GhcPs] -> [HsBind GhcPs]) -> GRHSs GhcPs body -> [HsBind GhcPs] -> [HsBind GhcPs]
    goGRHSs fb (GRHSs _ grhss binds) = foldList (goGRHS fb) grhss . goLocalBinds binds
    goGRHS :: (body -> [HsBind GhcPs] -> [HsBind GhcPs]) -> LGRHS GhcPs body -> [HsBind GhcPs] -> [HsBind GhcPs]
    goGRHS fb (L _ (GRHS _ stmts body)) = foldList (goStmt goExpr) stmts . fb body

    goStmt :: (body -> [HsBind GhcPs] -> [HsBind GhcPs]) -> LStmtLR GhcPs GhcPs body -> [HsBind GhcPs] -> [HsBind GhcPs]
    goStmt fb (L _ s) = case s of
      LastStmt _ body _ _ -> fb body
      BindStmt _ pat body -> goPat pat . fb body
      BodyStmt _ body _ _ -> fb body
      LetStmt _ binds -> goLocalBinds binds
      ParStmt _ blocks _ _ -> foldList (\(ParStmtBlock _ stmts _ _) -> foldList (goStmt goExpr) stmts) blocks
      TransStmt _ _ stmts _ using mby _ _ _ -> foldList (goStmt goExpr) stmts . goExpr using . foldMaybe goExpr mby
      RecStmt _ (L _ stmts) _ _ _ _ _ -> foldList (goStmt fb) stmts

    goExpr e = case unLoc e of
      HsLet _ binds body -> goLocalBinds binds . goExpr body
      HsLam _ _ mg -> goMG mg
      HsCase _ scrut mg -> goExpr scrut . goMG mg
      HsMultiIf _ grhss -> foldList (goGRHS goExpr) grhss
      HsDo _ _ (L _ stmts) -> foldList (goStmt goExpr) stmts
      HsUntypedBracket _ (DecBrL _ ds) -> foldList goDecl ds
      HsUntypedBracket _ (DecBrG _ g) -> goGroup g
      HsProc _ pat cmdTop -> goPat pat . goCmdTop cmdTop
      _ -> foldExprChildren goExpr e

    goPat p = case unLoc p of
      ViewPat _ e p1 -> goExpr e . goPat p1
      SplicePat _ sp -> goSplice sp
      _ -> foldPatChildren goPat p

    goSplice (HsUntypedSpliceExpr _ e) = goExpr e
    goSplice HsQuasiQuote{} = id

    goCmdTop (L _ (HsCmdTop _ cmd)) = goCmd cmd
    goCmd (L _ c) = case c of
      HsCmdArrApp _ e1 e2 _ _ -> goExpr e1 . goExpr e2
      HsCmdArrForm _ e1 _ cmds -> goExpr e1 . foldList goCmdTop cmds
      HsCmdApp _ cmd e1 -> goCmd cmd . goExpr e1
      HsCmdLam _ _ mg -> goMGCmd mg
      HsCmdPar _ cmd -> goCmd cmd
      HsCmdCase _ e1 mg -> goExpr e1 . goMGCmd mg
      HsCmdIf _ _ e1 c1 c2 -> goExpr e1 . goCmd c1 . goCmd c2
      HsCmdLet _ binds cmd -> goLocalBinds binds . goCmd cmd
      HsCmdDo _ (L _ stmts) -> foldList (goStmt goCmd) stmts

    goGroup (HsGroup _ (ValBinds _ binds _) splcds tyclds _ _ _ _ _ annds ruleds _) =
      foldList (goBind . unLoc) binds
        . foldList (\(L _ (SpliceDecl _ (L _ sp) _)) -> goSplice sp) splcds
        . foldList (\(TyClGroup _ ts _ _ is) -> foldList (goDecl . noLocA . TyClD noExtField . unLoc) ts . foldList (goDecl . noLocA . InstD noExtField . unLoc) is) tyclds
        . foldList (\(L _ (HsAnnotation _ _ e)) -> goExpr e) annds
        . foldList (\(L _ (HsRules _ rs)) -> foldList (\(L _ (HsRule _ _ _ _ _ l r)) -> goExpr l . goExpr r) rs) ruleds

-- | All 'LHsBind' nodes in a declaration (matches @universeBi :: LHsDecl GhcPs -> [LHsBind GhcPs]@).
--   Note that a top-level @ValD _ b@ wraps an unlocated @HsBind@, not an @LHsBind@.
declAllLBinds :: LHsDecl GhcPs -> [LHsBind GhcPs]
declAllLBinds d = goDecl d []
  where
    goDecl (L _ (ValD _ b)) = goBindBody b
    goDecl (L _ (TyClD _ (ClassDecl _ _ _ _ _ _ _ meths _ _ _))) = foldList goLBind meths
    goDecl (L _ (InstD _ (ClsInstD _ (ClsInstDecl _ _ binds _ _ _ _)))) = foldList goLBind binds
    goDecl (L _ (AnnD _ (HsAnnotation _ _ e))) = goExpr e
    goDecl (L _ (RuleD _ (HsRules _ rs))) = foldList (\(L _ (HsRule _ _ _ _ _ lhs rhs)) -> goExpr lhs . goExpr rhs) rs
    goDecl (L _ (SpliceD _ (SpliceDecl _ (L _ sp) _))) = goSplice sp
    goDecl _ = id

    goLBind lb@(L _ b) acc = lb : goBindBody b acc

    goBindBody b acc = case b of
      FunBind _ _ mg -> goMG mg acc
      PatBind _ pat _ grhss -> goPat pat (goGRHSs goExpr grhss acc)
      VarBind _ _ e -> goExpr e acc
      PatSynBind _ (PSB _ _ _ pat dir) -> goPat pat (goPatSynDir dir acc)

    goPatSynDir (ExplicitBidirectional mg) = goMG mg
    goPatSynDir _ = id

    goLocalBinds (HsValBinds _ (ValBinds _ binds _)) = foldList goLBind binds
    goLocalBinds (HsIPBinds _ (IPBinds _ binds)) = foldList (\(L _ (IPBind _ _ e)) -> goExpr e) binds
    goLocalBinds EmptyLocalBinds{} = id

    goMG (MG _ (L _ alts)) = foldList (goMatch goExpr) alts
    goMGCmd (MG _ (L _ alts)) = foldList (goMatch goCmd) alts

    goMatch :: (body -> [LHsBind GhcPs] -> [LHsBind GhcPs]) -> LMatch GhcPs body -> [LHsBind GhcPs] -> [LHsBind GhcPs]
    goMatch fb (L _ (Match _ _ (L _ pats) grhss)) = foldList goPat pats . goGRHSs fb grhss
    goGRHSs :: (body -> [LHsBind GhcPs] -> [LHsBind GhcPs]) -> GRHSs GhcPs body -> [LHsBind GhcPs] -> [LHsBind GhcPs]
    goGRHSs fb (GRHSs _ grhss binds) = foldList (goGRHS fb) grhss . goLocalBinds binds
    goGRHS :: (body -> [LHsBind GhcPs] -> [LHsBind GhcPs]) -> LGRHS GhcPs body -> [LHsBind GhcPs] -> [LHsBind GhcPs]
    goGRHS fb (L _ (GRHS _ stmts body)) = foldList (goStmt goExpr) stmts . fb body

    goStmt :: (body -> [LHsBind GhcPs] -> [LHsBind GhcPs]) -> LStmtLR GhcPs GhcPs body -> [LHsBind GhcPs] -> [LHsBind GhcPs]
    goStmt fb (L _ s) = case s of
      LastStmt _ body _ _ -> fb body
      BindStmt _ pat body -> goPat pat . fb body
      BodyStmt _ body _ _ -> fb body
      LetStmt _ binds -> goLocalBinds binds
      ParStmt _ blocks _ _ -> foldList (\(ParStmtBlock _ stmts _ _) -> foldList (goStmt goExpr) stmts) blocks
      TransStmt _ _ stmts _ using mby _ _ _ -> foldList (goStmt goExpr) stmts . goExpr using . foldMaybe goExpr mby
      RecStmt _ (L _ stmts) _ _ _ _ _ -> foldList (goStmt fb) stmts

    goExpr e = case unLoc e of
      HsLet _ binds body -> goLocalBinds binds . goExpr body
      HsLam _ _ mg -> goMG mg
      HsCase _ scrut mg -> goExpr scrut . goMG mg
      HsMultiIf _ grhss -> foldList (goGRHS goExpr) grhss
      HsDo _ _ (L _ stmts) -> foldList (goStmt goExpr) stmts
      HsUntypedBracket _ (DecBrL _ ds) -> foldList goDecl ds
      HsUntypedBracket _ (DecBrG _ g) -> goGroup g
      HsProc _ pat cmdTop -> goPat pat . goCmdTop cmdTop
      _ -> foldExprChildren goExpr e

    goPat p = case unLoc p of
      ViewPat _ e p1 -> goExpr e . goPat p1
      SplicePat _ sp -> goSplice sp
      _ -> foldPatChildren goPat p

    goSplice (HsUntypedSpliceExpr _ e) = goExpr e
    goSplice HsQuasiQuote{} = id

    goCmdTop (L _ (HsCmdTop _ cmd)) = goCmd cmd
    goCmd (L _ c) = case c of
      HsCmdArrApp _ e1 e2 _ _ -> goExpr e1 . goExpr e2
      HsCmdArrForm _ e1 _ cmds -> goExpr e1 . foldList goCmdTop cmds
      HsCmdApp _ cmd e1 -> goCmd cmd . goExpr e1
      HsCmdLam _ _ mg -> goMGCmd mg
      HsCmdPar _ cmd -> goCmd cmd
      HsCmdCase _ e1 mg -> goExpr e1 . goMGCmd mg
      HsCmdIf _ _ e1 c1 c2 -> goExpr e1 . goCmd c1 . goCmd c2
      HsCmdLet _ binds cmd -> goLocalBinds binds . goCmd cmd
      HsCmdDo _ (L _ stmts) -> foldList (goStmt goCmd) stmts

    goGroup (HsGroup _ (ValBinds _ binds _) splcds tyclds _ _ _ _ _ annds ruleds _) =
      foldList goLBind binds
        . foldList (\(L _ (SpliceDecl _ (L _ sp) _)) -> goSplice sp) splcds
        . foldList (\(TyClGroup _ ts _ _ is) -> foldList (goDecl . noLocA . TyClD noExtField . unLoc) ts . foldList (goDecl . noLocA . InstD noExtField . unLoc) is) tyclds
        . foldList (\(L _ (HsAnnotation _ _ e)) -> goExpr e) annds
        . foldList (\(L _ (HsRules _ rs)) -> foldList (\(L _ (HsRule _ _ _ _ _ l r)) -> goExpr l . goExpr r) rs) ruleds

-- | All 'LHsDecl' nodes rooted at @d@ (matches @universe :: LHsDecl GhcPs -> [LHsDecl GhcPs]@).
--   Nested 'LHsDecl' nodes only occur inside TH declaration brackets @DecBrL@.
declAllDecls :: LHsDecl GhcPs -> [LHsDecl GhcPs]
declAllDecls d = goDecl d []
  where
    goDecl x acc = x : foldDeclExprs goExpr x acc
    goExpr (L _ (HsUntypedBracket _ (DecBrL _ ds))) acc = foldList goDecl ds acc
    goExpr _ acc = acc

-- | Whether a pattern contains any 'HsExpr' (via 'ViewPat' or 'SplicePat').
patHasExpr :: LPat GhcPs -> Bool
patHasExpr = go
  where
    go (L _ ViewPat{}) = True
    go (L _ (SplicePat _ HsUntypedSpliceExpr{})) = True
    go p = foldPatChildren (\c acc -> go c || acc) p False

-- | Top-level 'LHsType's inside the body of a class instance (binds, tyfam
--   instances, datafam instances), excluding the instance head @cid_poly_ty@.
clsInstBodyTypes :: ClsInstDecl GhcPs -> [LHsType GhcPs]
clsInstBodyTypes ClsInstDecl{cid_binds = bs, cid_tyfam_insts = tfis, cid_datafam_insts = dfis} =
  concatMap (\(L loc b) -> declTopTypes (L loc (ValD noExtField b))) bs
    ++ concatMap (\(L loc tfi) -> declTopTypes (L loc (InstD noExtField (TyFamInstD noExtField tfi)))) tfis
    ++ concatMap (\(L loc dfi) -> declTopTypes (L loc (InstD noExtField (DataFamInstD noExtField dfi)))) dfis

-- | All 'AnnDecl' nodes in a module (matches @universeBi :: Located (HsModule GhcPs) -> [AnnDecl GhcPs]@).
moduleAnnDecls :: Located (HsModule GhcPs) -> [AnnDecl GhcPs]
moduleAnnDecls (L _ m) = foldList goDecl (hsmodDecls m) []
  where
    goDecl (L _ (AnnD _ a@(HsAnnotation _ _ e))) acc = a : foldExprUniverse goExpr e acc
    goDecl d acc = foldDeclExprs goExpr d acc

    goExpr (L _ (HsUntypedBracket _ (DecBrL _ ds))) acc = foldList goDecl ds acc
    goExpr (L _ (HsUntypedBracket _ (DecBrG _ g))) acc = foldList (\(L _ a@(HsAnnotation _ _ e)) -> (a :) . foldExprUniverse goExpr e) (hs_annds g) acc
    goExpr _ acc = acc

-- | Check whether an expression, pattern, or type contains any 'SplicePat'.
exprHasSplicePat :: LHsExpr GhcPs -> Bool
exprHasSplicePat e = any isSplice (foldPatChildren (foldPatUniverse (:)) (noLocA (ViewPat noAnn e (noLocA (WildPat noExtField)))) [])
  where
    isSplice (L _ SplicePat{}) = True
    isSplice _ = False

patHasSplicePat :: LPat GhcPs -> Bool
patHasSplicePat = go
  where
    go (L _ SplicePat{}) = True
    go p = foldPatChildren (\c acc -> go c || acc) p False

typeHasSplicePat :: LHsType GhcPs -> Bool
typeHasSplicePat t = any isSplice (foldPatChildren (foldPatUniverse (:)) (noLocA (EmbTyPat noAnn (HsTP noExtField t))) [])
  where
    isSplice (L _ SplicePat{}) = True
    isSplice _ = False

---------------------------------------------------------------------
-- REPLACE N-TH IMMEDIATE CHILD (REPLACES Uniplate.holes)

-- | Replace the @n@-th immediate child using 'GHC.Util.Uniplate.descendM'
--   as a fallback for rare AST constructors (e.g. splices inside types/patterns).
replaceNthFallback :: Data a => Int -> a -> a -> a
replaceNthFallback !target !rep = flip evalState (0 :: Int) . U.descendM step
  where
    step c = do
      i <- get
      put $! i + 1
      pure $ if i == target then rep else c

-- | Replace the @n@-th immediate child (0-indexed in 'exprChildren' order)
--   of an 'LHsExpr'. Used when a hint actually fires, avoiding allocating
--   reconstruction closures for every AST node.
replaceNthExpr :: Int -> LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs
replaceNthExpr !target !rep o@(L loc e) = case e of
  -- Fast path for the most common expression shapes (95%+ of cases)
  HsApp ext a b
    | target == 0 -> L loc (HsApp ext rep b)
    | target == 1 -> L loc (HsApp ext a rep)
    | otherwise -> o
  OpApp ext l op r
    | target == 0 -> L loc (OpApp ext rep op r)
    | target == 1 -> L loc (OpApp ext l rep r)
    | target == 2 -> L loc (OpApp ext l op rep)
    | otherwise -> o
  HsPar ext a
    | target == 0 -> L loc (HsPar ext rep)
    | otherwise -> o
  NegApp ext a se
    | target == 0 -> L loc (NegApp ext rep se)
    | otherwise -> o
  SectionL ext a b
    | target == 0 -> L loc (SectionL ext rep b)
    | target == 1 -> L loc (SectionL ext a rep)
    | otherwise -> o
  SectionR ext a b
    | target == 0 -> L loc (SectionR ext rep b)
    | target == 1 -> L loc (SectionR ext a rep)
    | otherwise -> o
  HsIf ext c t f
    | target == 0 -> L loc (HsIf ext rep t f)
    | target == 1 -> L loc (HsIf ext c rep f)
    | target == 2 -> L loc (HsIf ext c t rep)
    | otherwise -> o
  ExplicitList ext es ->
    L loc (ExplicitList ext (replaceListAt target rep es))
  ExplicitTuple ext args box ->
    L loc (ExplicitTuple ext (evalState (mapM replaceTupArg args) 0) box)
  HsGetField ext a fld
    | target == 0 -> L loc (HsGetField ext rep fld)
    | otherwise -> o
  HsStatic ext a
    | target == 0 -> L loc (HsStatic ext rep)
    | otherwise -> o
  HsPragE ext p a
    | target == 0 -> L loc (HsPragE ext p rep)
    | otherwise -> o
  ExplicitSum ext tag w a
    | target == 0 -> L loc (ExplicitSum ext tag w rep)
    | otherwise -> o
  HsTypedBracket ext a
    | target == 0 -> L loc (HsTypedBracket ext rep)
    | otherwise -> o
  HsTypedSplice ext a
    | target == 0 -> L loc (HsTypedSplice ext rep)
    | otherwise -> o
  ExprWithTySig ext a ty
    | target == 0 -> L loc (ExprWithTySig ext rep ty)
    | otherwise -> replaceNthFallback target rep o
  HsAppType ext a ty
    | target == 0 -> L loc (HsAppType ext rep ty)
    | otherwise -> replaceNthFallback target rep o
  _ -> replaceNthFallback target rep o
  where
    step :: LHsExpr GhcPs -> State Int (LHsExpr GhcPs)
    step c = do
      i <- get
      put $! i + 1
      pure $ if i == target then rep else c

    replaceTupArg (Present ext a) = Present ext <$> step a
    replaceTupArg m@Missing{} = pure m

replaceListAt :: Int -> a -> [a] -> [a]
replaceListAt !i !rep = go 0
  where
    go _ [] = []
    go !k (x : xs)
      | k == i = rep : xs
      | otherwise = x : go (k + 1) xs

-- | Replace the @n@-th immediate child (0-indexed in 'patChildren' order)
--   of an 'LPat'.
replaceNthPat :: Int -> LPat GhcPs -> LPat GhcPs -> LPat GhcPs
replaceNthPat !target !rep o@(L loc p) = case p of
  LazyPat ext _ | target == 0 -> L loc (LazyPat ext rep)
  AsPat ext n _ | target == 0 -> L loc (AsPat ext n rep)
  ParPat ext _ | target == 0 -> L loc (ParPat ext rep)
  BangPat ext _ | target == 0 -> L loc (BangPat ext rep)
  ListPat ext ps -> L loc (ListPat ext (replaceListAt target rep ps))
  TuplePat ext ps box -> L loc (TuplePat ext (replaceListAt target rep ps) box)
  OrPat ext (p1 NE.:| ps)
    | target == 0 -> L loc (OrPat ext (rep NE.:| ps))
    | otherwise -> L loc (OrPat ext (p1 NE.:| replaceListAt (target - 1) rep ps))
  SumPat ext _ tag w | target == 0 -> L loc (SumPat ext rep tag w)
  ConPat ext con (PrefixCon [] args) -> L loc (ConPat ext con (PrefixCon [] (replaceListAt target rep args)))
  ConPat ext con (InfixCon p1 p2)
    | target == 0 -> L loc (ConPat ext con (InfixCon rep p2))
    | target == 1 -> L loc (ConPat ext con (InfixCon p1 rep))
    | otherwise -> o
  ConPat ext con (RecCon (HsRecFields re flds dd)) ->
    L loc (ConPat ext con (RecCon (HsRecFields re (evalState (mapM replaceField flds) 0) dd)))
  SigPat ext _ sig | target == 0 -> L loc (SigPat ext rep sig)
  _ -> replaceNthFallback target rep o
  where
    replaceField (L l (HsFieldBind ann lhs rhs pun)) = do
      i <- get
      put $! i + 1
      pure $ L l (HsFieldBind ann lhs (if i == target then rep else rhs) pun)

-- | Replace the @n@-th immediate child (0-indexed in 'typeChildren' order)
--   of an 'LHsType'.
replaceNthType :: Int -> LHsType GhcPs -> LHsType GhcPs -> LHsType GhcPs
replaceNthType !target !rep o@(L loc t) = case t of
  HsAppTy ext a b
    | target == 0 -> L loc (HsAppTy ext rep b)
    | target == 1 -> L loc (HsAppTy ext a rep)
    | otherwise -> o
  HsAppKindTy ext a k
    | target == 0 -> L loc (HsAppKindTy ext rep k)
    | target == 1 -> L loc (HsAppKindTy ext a rep)
    | otherwise -> o
  HsFunTy ext arr a b ->
    L loc $ evalState (HsFunTy ext <$> repTyArrow arr <*> step a <*> step b) 0
  HsListTy ext _
    | target == 0 -> L loc (HsListTy ext rep)
    | otherwise -> o
  HsTupleTy ext sort ts -> L loc (HsTupleTy ext sort (replaceListAt target rep ts))
  HsSumTy ext ts -> L loc (HsSumTy ext (replaceListAt target rep ts))
  HsOpTy ext prom a op b
    | target == 0 -> L loc (HsOpTy ext prom rep op b)
    | target == 1 -> L loc (HsOpTy ext prom a op rep)
    | otherwise -> o
  HsParTy ext _
    | target == 0 -> L loc (HsParTy ext rep)
    | otherwise -> o
  HsIParamTy ext nm _
    | target == 0 -> L loc (HsIParamTy ext nm rep)
    | otherwise -> o
  HsKindSig ext a k
    | target == 0 -> L loc (HsKindSig ext rep k)
    | target == 1 -> L loc (HsKindSig ext a rep)
    | otherwise -> o
  HsDocTy ext _ doc
    | target == 0 -> L loc (HsDocTy ext rep doc)
    | otherwise -> o
  HsBangTy ext b _
    | target == 0 -> L loc (HsBangTy ext b rep)
    | otherwise -> o
  HsExplicitListTy ext prom ts -> L loc (HsExplicitListTy ext prom (replaceListAt target rep ts))
  HsExplicitTupleTy ext prom ts -> L loc (HsExplicitTupleTy ext prom (replaceListAt target rep ts))
  HsQualTy ext (L l ctx) body ->
    L loc $ evalState (HsQualTy ext . L l <$> mapM step ctx <*> step body) 0
  HsForAllTy ext tele body ->
    L loc $ evalState (HsForAllTy ext <$> repTele tele <*> step body) 0
  HsRecTy ext flds ->
    L loc $ evalState (HsRecTy ext <$> mapM repField flds) 0
  _ -> replaceNthFallback target rep o
  where
    step :: LHsType GhcPs -> State Int (LHsType GhcPs)
    step c = do
      i <- get
      put $! i + 1
      pure $ if i == target then rep else c

    repTyArrow (HsExplicitMult ext m) = HsExplicitMult ext <$> step m
    repTyArrow other = pure other

    repTele (HsForAllVis ext tvbs) = HsForAllVis ext <$> mapM repTvb tvbs
    repTele (HsForAllInvis ext tvbs) = HsForAllInvis ext <$> mapM repTvb tvbs

    repTvb (L l (HsTvb ext fl v (HsBndrKind bk k))) = L l . HsTvb ext fl v . HsBndrKind bk <$> step k
    repTvb other = pure other

    repField (L l (ConDeclField ext nms ty doc)) = L l . (\ty' -> ConDeclField ext nms ty' doc) <$> step ty

---------------------------------------------------------------------
-- STRICT LEFT-FOLD TRAVERSALS (ZERO THUNKS, ZERO INTERMEDIATE LISTS)

-- | Strict left-fold over the immediate maximal 'LHsExpr' children of an 'LHsExpr',
--   in exact pre-order (matching 'exprChildren').
foldlExprChildren :: forall r. (r -> LHsExpr GhcPs -> r) -> r -> LHsExpr GhcPs -> r
foldlExprChildren f !acc0 orig@(L _ e) = case e of
  HsVar{} -> acc0
  HsUnboundVar{} -> acc0
  HsOverLabel{} -> acc0
  HsIPVar{} -> acc0
  HsOverLit{} -> acc0
  HsLit{} -> acc0
  HsProjection{} -> acc0
  HsApp _ e1 e2 -> let !acc1 = f acc0 e1 in f acc1 e2
  OpApp _ e1 e2 e3 -> let !acc1 = f acc0 e1; !acc2 = f acc1 e2 in f acc2 e3
  HsPar _ e1 -> f acc0 e1
  NegApp _ e1 _ -> f acc0 e1
  SectionL _ e1 e2 -> let !acc1 = f acc0 e1 in f acc1 e2
  SectionR _ e1 e2 -> let !acc1 = f acc0 e1 in f acc1 e2
  HsIf _ e1 e2 e3 -> let !acc1 = f acc0 e1; !acc2 = f acc1 e2 in f acc2 e3
  ExplicitList _ es -> List.foldl' f acc0 es
  ExplicitTuple _ args _ -> List.foldl' goTupArg acc0 args
  ExplicitSum _ _ _ e1 -> f acc0 e1
  HsGetField _ e1 _ -> f acc0 e1
  HsStatic _ e1 -> f acc0 e1
  HsPragE _ _ e1 -> f acc0 e1
  HsTypedBracket _ e1 -> f acc0 e1
  HsTypedSplice _ e1 -> f acc0 e1
  HsUntypedSplice _ (HsUntypedSpliceExpr _ e1) -> f acc0 e1
  HsUntypedSplice _ HsQuasiQuote{} -> acc0
  HsLam _ _ mg -> goMG acc0 mg
  HsCase _ e1 mg -> let !acc1 = f acc0 e1 in goMG acc1 mg
  HsMultiIf _ grhss -> List.foldl' goGRHS acc0 grhss
  HsLet _ binds e1 -> let !acc1 = goLocalBinds acc0 binds in f acc1 e1
  HsDo _ _ (L _ stmts) -> List.foldl' goStmt acc0 stmts
  RecordCon _ _ (HsRecFields _ flds _) -> List.foldl' (\acc (L _ (HsFieldBind _ _ e1 _)) -> f acc e1) acc0 flds
  RecordUpd _ e1 flds ->
    let !acc1 = f acc0 e1
     in case flds of
          RegularRecUpdFields _ fs -> List.foldl' (\acc (L _ (HsFieldBind _ _ e2 _)) -> f acc e2) acc1 fs
          OverloadedRecUpdFields _ fs -> List.foldl' (\acc (L _ (HsFieldBind _ _ e2 _)) -> f acc e2) acc1 fs
  ArithSeq _ _ info -> case info of
    From e1 -> f acc0 e1
    FromThen e1 e2 -> let !acc1 = f acc0 e1 in f acc1 e2
    FromTo e1 e2 -> let !acc1 = f acc0 e1 in f acc1 e2
    FromThenTo e1 e2 e3 -> let !acc1 = f acc0 e1; !acc2 = f acc1 e2 in f acc2 e3
  HsAppType _ e1 (HsWC _ ty) -> let !acc1 = f acc0 e1 in goType acc1 ty
  ExprWithTySig _ e1 (HsWC _ (L _ (HsSig _ bndrs ty))) ->
    let !acc1 = f acc0 e1
        !acc2 = goOuterBndrs acc1 bndrs
     in goType acc2 ty
  _ -> List.foldl' f acc0 (exprChildren orig)
  where
    goTupArg !acc (Present _ e1) = f acc e1
    goTupArg !acc (Missing _) = acc

    goMG !acc (MG _ (L _ alts)) = List.foldl' goMatch acc alts

    goMatch !acc (L _ (Match _ _ (L _ pats) grhss)) =
      let !acc1 = List.foldl' goPat acc pats
       in goGRHSs acc1 grhss

    goGRHSs !acc (GRHSs _ grhss binds) =
      let !acc1 = List.foldl' goGRHS acc grhss
       in goLocalBinds acc1 binds

    goGRHS !acc (L _ (GRHS _ stmts body)) =
      let !acc1 = List.foldl' goStmt acc stmts
       in f acc1 body

    goStmt !acc (L _ s) = case s of
      LastStmt _ body _ _ -> f acc body
      BindStmt _ pat body -> let !acc1 = goPat acc pat in f acc1 body
      BodyStmt _ body _ _ -> f acc body
      LetStmt _ binds -> goLocalBinds acc binds
      ParStmt _ blocks _ _ ->
        List.foldl' (\a (ParStmtBlock _ stmts _ _) -> List.foldl' goStmt a stmts) acc blocks
      TransStmt _ _ stmts _ using mby _ _ _ ->
        let !a1 = List.foldl' goStmt acc stmts
            !a2 = f a1 using
         in case mby of
              Nothing -> a2
              Just by -> f a2 by
      RecStmt _ (L _ stmts) _ _ _ _ _ -> List.foldl' goStmt acc stmts

    goLocalBinds !acc (HsValBinds _ (ValBinds _ binds sigs)) =
      let !acc1 = List.foldl' goLBind acc binds
       in List.foldl' goLSig acc1 sigs
    goLocalBinds !acc (HsIPBinds _ (IPBinds _ binds)) =
      List.foldl' (\a (L _ (IPBind _ _ e1)) -> f a e1) acc binds
    goLocalBinds !acc EmptyLocalBinds{} = acc

    goLBind !acc (L _ b) = case b of
      FunBind _ _ mg -> goMG acc mg
      PatBind _ pat mult grhss ->
        let !a1 = goPat acc pat
            !a2 = case mult of HsMultAnn _ ty -> goType a1 ty; _ -> a1
         in goGRHSs a2 grhss
      VarBind _ _ e1 -> f acc e1
      PatSynBind _ (PSB _ _ _ pat dir) ->
        let !a1 = goPat acc pat
         in case dir of
              ExplicitBidirectional mg -> goMG a1 mg
              _ -> a1

    goPat !acc (L _ p) = case p of
      WildPat{} -> acc
      VarPat{} -> acc
      LitPat{} -> acc
      NPat{} -> acc
      NPlusKPat{} -> acc
      LazyPat _ p1 -> goPat acc p1
      AsPat _ _ p1 -> goPat acc p1
      ParPat _ p1 -> goPat acc p1
      BangPat _ p1 -> goPat acc p1
      ListPat _ ps -> List.foldl' goPat acc ps
      TuplePat _ ps _ -> List.foldl' goPat acc ps
      OrPat _ (p1 NE.:| ps) -> List.foldl' goPat (goPat acc p1) ps
      SumPat _ p1 _ _ -> goPat acc p1
      ConPat _ _ details -> case details of
        PrefixCon tyargs args ->
          let !a1 = List.foldl' (\a (HsConPatTyArg _ (HsTP _ ty)) -> goType a ty) acc tyargs
           in List.foldl' goPat a1 args
        RecCon (HsRecFields _ flds _) -> List.foldl' (\a (L _ (HsFieldBind _ _ p1 _)) -> goPat a p1) acc flds
        InfixCon p1 p2 -> goPat (goPat acc p1) p2
      ViewPat _ e1 p1 -> let !a1 = f acc e1 in goPat a1 p1
      SplicePat _ (HsUntypedSpliceExpr _ e1) -> f acc e1
      SplicePat _ HsQuasiQuote{} -> acc
      SigPat _ p1 (HsPS _ ty) -> goType (goPat acc p1) ty
      EmbTyPat _ (HsTP _ ty) -> goType acc ty
      InvisPat _ (HsTP _ ty) -> goType acc ty

    goOuterBndrs :: r -> HsOuterTyVarBndrs flag GhcPs -> r
    goOuterBndrs !acc HsOuterImplicit{} = acc
    goOuterBndrs !acc (HsOuterExplicit _ tvbs) = List.foldl' goTvb acc tvbs

    goTvb :: r -> LHsTyVarBndr flag GhcPs -> r
    goTvb !acc (L _ (HsTvb _ _ _ (HsBndrKind _ k))) = goType acc k
    goTvb !acc _ = acc

    goLSig !acc (L _ s) = case s of
      TypeSig _ _ (HsWC _ (L _ (HsSig _ bs ty))) -> goType (goOuterBndrs acc bs) ty
      PatSynSig _ _ (L _ (HsSig _ bs ty)) -> goType (goOuterBndrs acc bs) ty
      ClassOpSig _ _ _ (L _ (HsSig _ bs ty)) -> goType (goOuterBndrs acc bs) ty
      SpecSig _ _ sts _ -> List.foldl' (\a (L _ (HsSig _ bs ty)) -> goType (goOuterBndrs a bs) ty) acc sts
      SpecInstSig _ (L _ (HsSig _ bs ty)) -> goType (goOuterBndrs acc bs) ty
      _ -> acc

    goType !acc (L _ t) = case t of
      HsTyVar{} -> acc
      HsStarTy{} -> acc
      HsTyLit{} -> acc
      HsWildCardTy{} -> acc
      HsAppTy _ t1 t2 -> goType (goType acc t1) t2
      HsAppKindTy _ t1 k -> goType (goType acc t1) k
      HsFunTy _ arr t1 t2 ->
        let !a1 = case arr of HsExplicitMult _ m -> goType acc m; _ -> acc
         in goType (goType a1 t1) t2
      HsListTy _ t1 -> goType acc t1
      HsParTy _ t1 -> goType acc t1
      HsBangTy _ _ t1 -> goType acc t1
      HsDocTy _ t1 _ -> goType acc t1
      HsIParamTy _ _ t1 -> goType acc t1
      HsKindSig _ t1 k -> goType (goType acc t1) k
      HsOpTy _ _ t1 _ t2 -> goType (goType acc t1) t2
      HsTupleTy _ _ ts -> List.foldl' goType acc ts
      HsSumTy _ ts -> List.foldl' goType acc ts
      HsExplicitListTy _ _ ts -> List.foldl' goType acc ts
      HsExplicitTupleTy _ _ ts -> List.foldl' goType acc ts
      HsQualTy _ (L _ ctx) ty -> goType (List.foldl' goType acc ctx) ty
      HsForAllTy _ tele ty ->
        let !a1 = case tele of
              HsForAllVis _ tvbs -> List.foldl' goTvb acc tvbs
              HsForAllInvis _ tvbs -> List.foldl' goTvb acc tvbs
         in goType a1 ty
      HsRecTy _ flds -> List.foldl' (\a (L _ (ConDeclField _ _ ty _)) -> goType a ty) acc flds
      HsSpliceTy _ (HsUntypedSpliceExpr _ e1) -> f acc e1
      HsSpliceTy _ HsQuasiQuote{} -> acc
{-# INLINEABLE foldlExprChildren #-}

-- | Strict left-fold over an 'LHsExpr' and all its subexpressions in pre-order.
foldlExprUniverse :: (r -> LHsExpr GhcPs -> r) -> r -> LHsExpr GhcPs -> r
foldlExprUniverse f = go
  where
    go !acc e = let !acc1 = f acc e in foldlExprChildren go acc1 e
{-# INLINE foldlExprUniverse #-}

-- | Strict left-fold over the maximal 'LHsExpr' subtrees of an 'LHsDecl'.
foldlDeclTopExprs :: (r -> LHsExpr GhcPs -> r) -> r -> LHsDecl GhcPs -> r
foldlDeclTopExprs f !acc d = List.foldl' f acc (declTopExprs d)
{-# INLINE foldlDeclTopExprs #-}

-- | Strict left-fold over every 'LHsExpr' in an 'LHsDecl' in pre-order.
foldlDeclExprs :: (r -> LHsExpr GhcPs -> r) -> r -> LHsDecl GhcPs -> r
foldlDeclExprs f !acc = foldlDeclTopExprs (foldlExprUniverse f) acc
{-# INLINE foldlDeclExprs #-}

-- | Strict left-fold over the immediate maximal 'LPat' children of an 'LPat',
--   in exact pre-order (matching 'patChildren').
foldlPatChildren :: (r -> LPat GhcPs -> r) -> r -> LPat GhcPs -> r
foldlPatChildren f !acc0 orig@(L _ p) = case p of
  WildPat{} -> acc0
  VarPat{} -> acc0
  LitPat{} -> acc0
  NPat{} -> acc0
  NPlusKPat{} -> acc0
  LazyPat _ p1 -> f acc0 p1
  AsPat _ _ p1 -> f acc0 p1
  ParPat _ p1 -> f acc0 p1
  BangPat _ p1 -> f acc0 p1
  ListPat _ ps -> List.foldl' f acc0 ps
  TuplePat _ ps _ -> List.foldl' f acc0 ps
  OrPat _ (p1 NE.:| ps) -> List.foldl' f (f acc0 p1) ps
  SumPat _ p1 _ _ -> f acc0 p1
  ConPat _ _ (PrefixCon [] args) -> List.foldl' f acc0 args
  ConPat _ _ (InfixCon p1 p2) -> let !acc1 = f acc0 p1 in f acc1 p2
  ConPat _ _ (RecCon (HsRecFields _ flds _)) ->
    List.foldl' (\acc (L _ (HsFieldBind _ _ p1 _)) -> f acc p1) acc0 flds
  _ -> List.foldl' f acc0 (patChildren orig)
{-# INLINEABLE foldlPatChildren #-}

-- | Strict left-fold over the immediate maximal 'LHsType' children of an 'LHsType',
--   in exact pre-order (matching 'typeChildren').
foldlTypeChildren :: forall r. (r -> LHsType GhcPs -> r) -> r -> LHsType GhcPs -> r
foldlTypeChildren f !acc0 orig@(L _ t) = case t of
  HsTyVar{} -> acc0
  HsStarTy{} -> acc0
  HsTyLit{} -> acc0
  HsWildCardTy{} -> acc0
  HsAppTy _ t1 t2 -> let !acc1 = f acc0 t1 in f acc1 t2
  HsAppKindTy _ t1 k -> let !acc1 = f acc0 t1 in f acc1 k
  HsFunTy _ arr t1 t2 ->
    let !a1 = case arr of HsExplicitMult _ m -> f acc0 m; _ -> acc0
        !a2 = f a1 t1
     in f a2 t2
  HsListTy _ t1 -> f acc0 t1
  HsParTy _ t1 -> f acc0 t1
  HsBangTy _ _ t1 -> f acc0 t1
  HsDocTy _ t1 _ -> f acc0 t1
  HsIParamTy _ _ t1 -> f acc0 t1
  HsKindSig _ t1 k -> let !acc1 = f acc0 t1 in f acc1 k
  HsOpTy _ _ t1 _ t2 -> let !acc1 = f acc0 t1 in f acc1 t2
  HsTupleTy _ _ ts -> List.foldl' f acc0 ts
  HsSumTy _ ts -> List.foldl' f acc0 ts
  HsExplicitListTy _ _ ts -> List.foldl' f acc0 ts
  HsExplicitTupleTy _ _ ts -> List.foldl' f acc0 ts
  HsQualTy _ (L _ ctx) ty -> let !a1 = List.foldl' f acc0 ctx in f a1 ty
  HsForAllTy _ tele ty ->
    let !a1 = case tele of
          HsForAllVis _ tvbs -> List.foldl' goTvb acc0 tvbs
          HsForAllInvis _ tvbs -> List.foldl' goTvb acc0 tvbs
     in f a1 ty
  HsRecTy _ flds -> List.foldl' (\acc (L _ (ConDeclField _ _ ty _)) -> f acc ty) acc0 flds
  _ -> List.foldl' f acc0 (typeChildren orig)
  where
    goTvb :: r -> LHsTyVarBndr flag GhcPs -> r
    goTvb !acc (L _ (HsTvb _ _ _ (HsBndrKind _ k))) = f acc k
    goTvb !acc _ = acc
{-# INLINEABLE foldlTypeChildren #-}

-- | Strict left-fold over all 'LPat' nodes in a declaration in pre-order.
foldlDeclPats :: (r -> LPat GhcPs -> r) -> r -> LHsDecl GhcPs -> r
foldlDeclPats f !acc d = List.foldl' go acc (declTopPats d)
  where
    go !a p = let !a1 = f a p in foldlPatChildren go a1 p
{-# INLINE foldlDeclPats #-}

-- | Short-circuiting check for any 'HsQuasiQuote' inside an 'LHsExpr'.
exprHasQuasiQuote :: LHsExpr GhcPs -> Bool
exprHasQuasiQuote (L _ (HsUntypedSplice _ HsQuasiQuote{})) = True
exprHasQuasiQuote e = foldlExprChildren (\acc c -> acc || exprHasQuasiQuote c) False e

-- | Short-circuiting check for any 'HsLam' inside an 'LHsExpr'.
exprHasLambda :: LHsExpr GhcPs -> Bool
exprHasLambda (L _ HsLam{}) = True
exprHasLambda e = foldlExprChildren (\acc c -> acc || exprHasLambda c) False e

-- | Strict left-fold over every @LocatedN RdrName@ in an 'LHsDecl' in exact
--   pre-order (matching @universeBi :: LHsDecl GhcPs -> [LocatedN RdrName]@).
foldlDeclRdrNames :: forall r. (r -> LocatedN RdrName -> r) -> r -> LHsDecl GhcPs -> r
foldlDeclRdrNames f = goDecl
  where
    goDecl !acc (L _ d) = case d of
      TyClD _ td -> goTyClDecl acc td
      InstD _ ind -> goInstDecl acc ind
      DerivD _ (DerivDecl _ (HsWC _ st) mstrat _) ->
        let !a1 = goSigType acc st
         in maybe a1 (goDerivStrat a1) mstrat
      ValD _ b -> goBind acc b
      SigD _ s -> goSig acc s
      KindSigD _ (StandaloneKindSig _ r st) -> goSigType (f acc r) st
      DefD _ (DefaultDecl _ mr ts) -> List.foldl' goType (maybe acc (f acc) mr) ts
      ForD _ fd -> case fd of
        ForeignImport _ r st _ -> goSigType (f acc r) st
        ForeignExport _ r st _ -> goSigType (f acc r) st
      WarningD _ (Warnings _ ws) -> List.foldl' goWarn acc ws
      AnnD _ (HsAnnotation _ prov e) ->
        let !a1 = case prov of
              ValueAnnProvenance r -> f acc r
              TypeAnnProvenance r -> f acc r
              ModuleAnnProvenance -> acc
         in goExpr a1 e
      RuleD _ (HsRules _ rs) -> List.foldl' goRule acc rs
      SpliceD _ (SpliceDecl _ (L _ sp) _) -> goSplice acc sp
      DocD{} -> acc
      RoleAnnotD _ (RoleAnnotDecl _ r _) -> f acc r

    goWarn !acc (L _ (Warning _ rs _)) = List.foldl' f acc rs

    goRule !acc (L _ (HsRule _ _ _ mtvs tmvs lhs rhs)) =
      let !a1 = maybe acc (List.foldl' goTvb acc) mtvs
          !a2 = List.foldl' goRuleBndr a1 tmvs
          !a3 = goExpr a2 lhs
       in goExpr a3 rhs

    goRuleBndr !acc (L _ (RuleBndr _ r)) = f acc r
    goRuleBndr !acc (L _ (RuleBndrSig _ r (HsPS _ ty))) = goType (f acc r) ty

    goTyClDecl !acc = \case
      FamDecl _ fd -> goFamilyDecl acc fd
      SynDecl _ r qtvs _ rhs -> goType (goQTyVars (f acc r) qtvs) rhs
      DataDecl _ r qtvs _ defn -> goDataDefn (goQTyVars (f acc r) qtvs) defn
      ClassDecl _ mctx r qtvs _ fds sigs meths ats atdefs _ ->
        let !a1 = maybe acc (List.foldl' goType acc . unLoc) mctx
            !a2 = goQTyVars (f a1 r) qtvs
            !a3 = List.foldl' (\a (L _ (FunDep _ xs ys)) -> List.foldl' f (List.foldl' f a xs) ys) a2 fds
            !a4 = List.foldl' (\a (L _ s) -> goSig a s) a3 sigs
            !a5 = List.foldl' (\a (L _ b) -> goBind a b) a4 meths
            !a6 = List.foldl' (\a (L _ fd) -> goFamilyDecl a fd) a5 ats
         in List.foldl' (\a (L _ tfi) -> goTyFamInstDecl a tfi) a6 atdefs

    goFamilyDecl !acc (FamilyDecl _ info _ r qtvs _ (L _ res) minj) =
      let !a1 = goFamilyInfo acc info
          !a2 = goQTyVars (f a1 r) qtvs
          !a3 = goFamResSig a2 res
       in case minj of
            Just (L _ (InjectivityAnn _ r1 rs)) -> List.foldl' f (f a3 r1) rs
            Nothing -> a3

    goFamilyInfo !acc (ClosedTypeFamily (Just eqns)) = List.foldl' (\a (L _ eq) -> goFamEqn goType a eq) acc eqns
    goFamilyInfo !acc _ = acc

    goFamResSig !acc (KindSig _ k) = goType acc k
    goFamResSig !acc (TyVarSig _ tvb) = goTvb acc tvb
    goFamResSig !acc NoSig{} = acc

    goFamEqn :: (r -> rhs -> r) -> r -> FamEqn GhcPs rhs -> r
    goFamEqn frhs !acc (FamEqn _ r bndrs pats _ rhs) =
      let !a1 = goOuterBndrs (f acc r) bndrs
          !a2 = List.foldl' goHsArg a1 pats
       in frhs a2 rhs

    goHsArg !acc (HsValArg _ ty) = goType acc ty
    goHsArg !acc (HsTypeArg _ k) = goType acc k
    goHsArg !acc HsArgPar{} = acc

    goDataDefn !acc (HsDataDefn _ mctx _ mkind cons derivs) =
      let !a1 = maybe acc (List.foldl' goType acc . unLoc) mctx
          !a2 = maybe a1 (goType a1) mkind
          !a3 = case cons of
            NewTypeCon c -> goConDecl a2 c
            DataTypeCons _ cs -> List.foldl' goConDecl a2 cs
       in List.foldl' goDerivingClause a3 derivs

    goConDecl !acc (L _ cd) = case cd of
      ConDeclGADT _ nms (L _ bndrs) mctx args res _ ->
        let !a1 = List.foldl' f acc nms
            !a2 = goOuterBndrs a1 bndrs
            !a3 = maybe a2 (List.foldl' goType a2 . unLoc) mctx
            !a4 = goGADTArgs a3 args
         in goType a4 res
      ConDeclH98 _ nm _ exTvs mctx args _ ->
        let !a1 = List.foldl' goTvb (f acc nm) exTvs
            !a2 = maybe a1 (List.foldl' goType a1 . unLoc) mctx
         in goH98Args a2 args

    goGADTArgs !acc (PrefixConGADT _ args) = List.foldl' goScaled acc args
    goGADTArgs !acc (RecConGADT _ (L _ flds)) = List.foldl' goConDeclField acc flds

    goH98Args !acc (PrefixCon _ args) = List.foldl' goScaled acc args
    goH98Args !acc (RecCon (L _ flds)) = List.foldl' goConDeclField acc flds
    goH98Args !acc (InfixCon a b) = goScaled (goScaled acc a) b

    goScaled !acc (HsScaled arr ty) = goType (goTyArrow acc arr) ty

    goConDeclField !acc (L _ (ConDeclField _ flds ty _)) =
      goType (List.foldl' (\a (L _ (FieldOcc _ r)) -> f a r) acc flds) ty

    goDerivingClause !acc (L _ (HsDerivingClause _ mstrat (L _ tys))) =
      let !a1 = maybe acc (goDerivStrat acc) mstrat
       in case tys of
            DctSingle _ st -> goSigType a1 st
            DctMulti _ sts -> List.foldl' goSigType a1 sts

    goDerivStrat !acc (L _ (ViaStrategy (XViaStrategyPs _ st))) = goSigType acc st
    goDerivStrat !acc _ = acc

    goInstDecl !acc = \case
      ClsInstD _ (ClsInstDecl _ polyTy binds sigs tfis dfis _) ->
        let !a1 = goSigType acc polyTy
            !a2 = List.foldl' (\a (L _ b) -> goBind a b) a1 binds
            !a3 = List.foldl' (\a (L _ s) -> goSig a s) a2 sigs
            !a4 = List.foldl' (\a (L _ tfi) -> goTyFamInstDecl a tfi) a3 tfis
         in List.foldl' (\a (L _ dfi) -> goDataFamInstDecl a dfi) a4 dfis
      DataFamInstD _ d -> goDataFamInstDecl acc d
      TyFamInstD _ t -> goTyFamInstDecl acc t

    goTyFamInstDecl !acc (TyFamInstDecl _ eqn) = goFamEqn goType acc eqn
    goDataFamInstDecl !acc (DataFamInstDecl eqn) = goFamEqn goDataDefn acc eqn

    goSig !acc = \case
      TypeSig _ rs (HsWC _ st) -> goSigType (List.foldl' f acc rs) st
      PatSynSig _ rs st -> goSigType (List.foldl' f acc rs) st
      ClassOpSig _ _ rs st -> goSigType (List.foldl' f acc rs) st
      FixSig _ (FixitySig _ rs _) -> List.foldl' f acc rs
      InlineSig _ r _ -> f acc r
      SpecSig _ r sts _ -> List.foldl' goSigType (f acc r) sts
      SpecInstSig _ st -> goSigType acc st
      MinimalSig _ bf -> goBoolForm acc bf
      SCCFunSig _ r _ -> f acc r
      CompleteMatchSig _ rs mr -> maybe id (flip f) mr (List.foldl' f acc rs)

    goBoolForm !acc (L _ bf) = case bf of
      Var r -> f acc r
      And bs -> List.foldl' goBoolForm acc bs
      Or bs -> List.foldl' goBoolForm acc bs
      Parens b -> goBoolForm acc b

    goBind !acc = \case
      FunBind _ r mg -> goMG (f acc r) mg
      PatBind _ pat mult grhss ->
        let !a1 = goPat acc pat
            !a2 = case mult of HsMultAnn _ ty -> goType a1 ty; _ -> a1
         in goGRHSs goExpr a2 grhss
      VarBind _ _ e -> goExpr acc e
      PatSynBind _ (PSB _ r args pat dir) ->
        let !a1 = case args of
              PrefixCon _ rs -> List.foldl' f (f acc r) rs
              InfixCon r1 r2 -> f (f (f acc r) r1) r2
              RecCon flds -> List.foldl' (\a (RecordPatSynField (FieldOcc _ r1) r2) -> f (f a r1) r2) (f acc r) flds
            !a2 = goPat a1 pat
         in case dir of
              ExplicitBidirectional mg -> goMG a2 mg
              _ -> a2

    goLocalBinds !acc = \case
      HsValBinds _ (ValBinds _ binds sigs) ->
        List.foldl' (\a (L _ s) -> goSig a s) (List.foldl' (\a (L _ b) -> goBind a b) acc binds) sigs
      HsIPBinds _ (IPBinds _ binds) ->
        List.foldl' (\a (L _ (IPBind _ _ e)) -> goExpr a e) acc binds
      EmptyLocalBinds{} -> acc

    goMG !acc (MG _ (L _ alts)) = List.foldl' (goMatch goExpr) acc alts
    goMGCmd !acc (MG _ (L _ alts)) = List.foldl' (goMatch goCmd) acc alts

    goMatchCtxt !acc (FunRhs r _ _ _) = f acc r
    goMatchCtxt !acc (StmtCtxt (PatGuard c)) = goMatchCtxt acc c
    goMatchCtxt !acc _ = acc

    goMatch :: (r -> body -> r) -> r -> LMatch GhcPs body -> r
    goMatch fb !acc (L _ (Match _ ctxt (L _ pats) grhss)) =
      let !a1 = goMatchCtxt acc ctxt
          !a2 = List.foldl' goPat a1 pats
       in goGRHSs fb a2 grhss

    goGRHSs :: (r -> body -> r) -> r -> GRHSs GhcPs body -> r
    goGRHSs fb !acc (GRHSs _ grhss binds) =
      goLocalBinds (List.foldl' (goGRHS fb) acc grhss) binds

    goGRHS :: (r -> body -> r) -> r -> LGRHS GhcPs body -> r
    goGRHS fb !acc (L _ (GRHS _ stmts body)) =
      fb (List.foldl' (goStmt goExpr) acc stmts) body

    goStmt :: (r -> body -> r) -> r -> LStmtLR GhcPs GhcPs body -> r
    goStmt fb !acc (L _ s) = case s of
      LastStmt _ body _ _ -> fb acc body
      BindStmt _ pat body -> fb (goPat acc pat) body
      BodyStmt _ body _ _ -> fb acc body
      LetStmt _ binds -> goLocalBinds acc binds
      ParStmt _ blocks _ _ ->
        List.foldl' (\a (ParStmtBlock _ stmts _ _) -> List.foldl' (goStmt goExpr) a stmts) acc blocks
      TransStmt _ _ stmts _ using mby _ _ _ ->
        let !a1 = goExpr (List.foldl' (goStmt goExpr) acc stmts) using
         in maybe a1 (goExpr a1) mby
      RecStmt _ (L _ stmts) _ _ _ _ _ -> List.foldl' (goStmt fb) acc stmts

    goExpr !acc (L _ e) = case e of
      HsVar _ r -> f acc r
      HsUnboundVar{} -> acc
      HsOverLabel{} -> acc
      HsIPVar{} -> acc
      HsOverLit{} -> acc
      HsLit{} -> acc
      HsProjection{} -> acc
      HsApp _ e1 e2 -> goExpr (goExpr acc e1) e2
      OpApp _ e1 e2 e3 -> goExpr (goExpr (goExpr acc e1) e2) e3
      HsPar _ e1 -> goExpr acc e1
      NegApp _ e1 _ -> goExpr acc e1
      SectionL _ e1 e2 -> goExpr (goExpr acc e1) e2
      SectionR _ e1 e2 -> goExpr (goExpr acc e1) e2
      HsIf _ e1 e2 e3 -> goExpr (goExpr (goExpr acc e1) e2) e3
      ExplicitList _ es -> List.foldl' goExpr acc es
      ExplicitTuple _ args _ -> List.foldl' (\a arg -> case arg of Present _ e1 -> goExpr a e1; Missing _ -> a) acc args
      ExplicitSum _ _ _ e1 -> goExpr acc e1
      HsGetField _ e1 _ -> goExpr acc e1
      HsStatic _ e1 -> goExpr acc e1
      HsPragE _ _ e1 -> goExpr acc e1
      HsTypedBracket _ e1 -> goExpr acc e1
      HsTypedSplice _ e1 -> goExpr acc e1
      HsUntypedSplice _ sp -> goSplice acc sp
      HsUntypedBracket _ q -> goQuote acc q
      HsLam _ _ mg -> goMG acc mg
      HsCase _ e1 mg -> goMG (goExpr acc e1) mg
      HsMultiIf _ grhss -> List.foldl' (goGRHS goExpr) acc grhss
      HsLet _ binds e1 -> goExpr (goLocalBinds acc binds) e1
      HsDo _ _ (L _ stmts) -> List.foldl' (goStmt goExpr) acc stmts
      RecordCon _ r (HsRecFields _ flds _) ->
        List.foldl' (\a (L _ (HsFieldBind _ (L _ (FieldOcc _ fr)) e1 _)) -> goExpr (f a fr) e1) (f acc r) flds
      RecordUpd _ e1 flds ->
        let !a1 = goExpr acc e1
         in case flds of
              RegularRecUpdFields _ fs ->
                List.foldl' (\a (L _ (HsFieldBind _ (L _ (FieldOcc _ fr)) e2 _)) -> goExpr (f a fr) e2) a1 fs
              OverloadedRecUpdFields _ fs ->
                List.foldl' (\a (L _ (HsFieldBind _ _ e2 _)) -> goExpr a e2) a1 fs
      ArithSeq _ _ info -> case info of
        From e1 -> goExpr acc e1
        FromThen e1 e2 -> goExpr (goExpr acc e1) e2
        FromTo e1 e2 -> goExpr (goExpr acc e1) e2
        FromThenTo e1 e2 e3 -> goExpr (goExpr (goExpr acc e1) e2) e3
      HsAppType _ e1 (HsWC _ ty) -> goType (goExpr acc e1) ty
      ExprWithTySig _ e1 (HsWC _ st) -> goSigType (goExpr acc e1) st
      HsProc _ pat cmdTop -> goCmdTop (goPat acc pat) cmdTop
      HsEmbTy _ (HsWC _ ty) -> goType acc ty
      HsForAll _ tele e1 -> goExpr (goTele acc tele) e1
      HsQual _ (L _ ctx) e1 -> goExpr (List.foldl' goExpr acc ctx) e1
      HsFunArr _ arr e1 e2 ->
        let !a1 = case arr of HsExplicitMult _ m -> goExpr acc m; _ -> acc
         in goExpr (goExpr a1 e1) e2

    goSplice !acc (HsUntypedSpliceExpr _ e1) = goExpr acc e1
    goSplice !acc HsQuasiQuote{} = acc

    goQuote !acc = \case
      ExpBr _ e1 -> goExpr acc e1
      PatBr _ p -> goPat acc p
      DecBrL _ ds -> List.foldl' goDecl acc ds
      DecBrG _ g -> goGroup acc g
      TypBr _ ty -> goType acc ty
      VarBr _ _ r -> f acc r

    goGroup !acc (HsGroup _ (ValBinds _ binds sigs) splcds tyclds derivds fixds defds fords warnds annds ruleds _) =
      let !a1 = List.foldl' (\a (L _ s) -> goSig a s) (List.foldl' (\a (L _ b) -> goBind a b) acc binds) sigs
          !a2 = List.foldl' (\a (L _ (SpliceDecl _ (L _ sp) _)) -> goSplice a sp) a1 splcds
          !a3 = List.foldl' goTyClGroup a2 tyclds
          !a4 = List.foldl' (\a (L _ dd) -> goDecl a (noLocA (DerivD noExtField dd))) a3 derivds
          !a5 = List.foldl' (\a (L _ (FixitySig _ rs _)) -> List.foldl' f a rs) a4 fixds
          !a6 = List.foldl' (\a (L _ dd) -> goDecl a (noLocA (DefD noExtField dd))) a5 defds
          !a7 = List.foldl' (\a (L _ fd) -> goDecl a (noLocA (ForD noExtField fd))) a6 fords
          !a8 = List.foldl' (\a (L _ wd) -> goDecl a (noLocA (WarningD noExtField wd))) a7 warnds
          !a9 = List.foldl' (\a (L _ ad) -> goDecl a (noLocA (AnnD noExtField ad))) a8 annds
       in List.foldl' (\a (L _ rd) -> goDecl a (noLocA (RuleD noExtField rd))) a9 ruleds

    goTyClGroup !acc (TyClGroup _ tyclds roles kisigs instds) =
      let !a1 = List.foldl' (\a (L _ td) -> goTyClDecl a td) acc tyclds
          !a2 = List.foldl' (\a (L _ (RoleAnnotDecl _ r _)) -> f a r) a1 roles
          !a3 = List.foldl' (\a (L _ (StandaloneKindSig _ r st)) -> goSigType (f a r) st) a2 kisigs
       in List.foldl' (\a (L _ ind) -> goInstDecl a ind) a3 instds

    goCmdTop !acc (L _ (HsCmdTop _ cmd)) = goCmd acc cmd

    goCmd !acc (L _ c) = case c of
      HsCmdArrApp _ e1 e2 _ _ -> goExpr (goExpr acc e1) e2
      HsCmdArrForm _ e1 _ cmds -> List.foldl' goCmdTop (goExpr acc e1) cmds
      HsCmdApp _ cmd e1 -> goExpr (goCmd acc cmd) e1
      HsCmdLam _ _ mg -> goMGCmd acc mg
      HsCmdPar _ cmd -> goCmd acc cmd
      HsCmdCase _ e1 mg -> goMGCmd (goExpr acc e1) mg
      HsCmdIf _ _ e1 c1 c2 -> goCmd (goCmd (goExpr acc e1) c1) c2
      HsCmdLet _ binds cmd -> goCmd (goLocalBinds acc binds) cmd
      HsCmdDo _ (L _ stmts) -> List.foldl' (goStmt goCmd) acc stmts

    goPat !acc (L _ p) = case p of
      WildPat{} -> acc
      LitPat{} -> acc
      NPat{} -> acc
      VarPat _ r -> f acc r
      LazyPat _ p1 -> goPat acc p1
      AsPat _ r p1 -> goPat (f acc r) p1
      ParPat _ p1 -> goPat acc p1
      BangPat _ p1 -> goPat acc p1
      ListPat _ ps -> List.foldl' goPat acc ps
      TuplePat _ ps _ -> List.foldl' goPat acc ps
      OrPat _ (p1 NE.:| ps) -> List.foldl' goPat (goPat acc p1) ps
      SumPat _ p1 _ _ -> goPat acc p1
      ConPat _ r details -> case details of
        PrefixCon tyargs args ->
          List.foldl' goPat (List.foldl' (\a (HsConPatTyArg _ (HsTP _ ty)) -> goType a ty) (f acc r) tyargs) args
        RecCon (HsRecFields _ flds _) ->
          List.foldl' (\a (L _ (HsFieldBind _ (L _ (FieldOcc _ fr)) p1 _)) -> goPat (f a fr) p1) (f acc r) flds
        InfixCon p1 p2 -> goPat (goPat (f acc r) p1) p2
      ViewPat _ e1 p1 -> goPat (goExpr acc e1) p1
      SplicePat _ sp -> goSplice acc sp
      NPlusKPat _ r _ _ _ _ -> f acc r
      SigPat _ p1 (HsPS _ ty) -> goType (goPat acc p1) ty
      EmbTyPat _ (HsTP _ ty) -> goType acc ty
      InvisPat _ (HsTP _ ty) -> goType acc ty

    goType !acc (L _ t) = case t of
      HsStarTy{} -> acc
      HsTyLit{} -> acc
      HsWildCardTy{} -> acc
      HsTyVar _ _ r -> f acc r
      HsAppTy _ t1 t2 -> goType (goType acc t1) t2
      HsAppKindTy _ t1 k -> goType (goType acc t1) k
      HsFunTy _ arr t1 t2 -> goType (goType (goTyArrow acc arr) t1) t2
      HsListTy _ t1 -> goType acc t1
      HsParTy _ t1 -> goType acc t1
      HsBangTy _ _ t1 -> goType acc t1
      HsDocTy _ t1 _ -> goType acc t1
      HsIParamTy _ _ t1 -> goType acc t1
      HsKindSig _ t1 k -> goType (goType acc t1) k
      HsOpTy _ _ t1 r t2 -> goType (f (goType acc t1) r) t2
      HsTupleTy _ _ ts -> List.foldl' goType acc ts
      HsSumTy _ ts -> List.foldl' goType acc ts
      HsExplicitListTy _ _ ts -> List.foldl' goType acc ts
      HsExplicitTupleTy _ _ ts -> List.foldl' goType acc ts
      HsQualTy _ (L _ ctx) ty -> goType (List.foldl' goType acc ctx) ty
      HsForAllTy _ tele ty -> goType (goTele acc tele) ty
      HsRecTy _ flds -> List.foldl' goConDeclField acc flds
      HsSpliceTy _ sp -> goSplice acc sp

    goTyArrow !acc (HsExplicitMult _ m) = goType acc m
    goTyArrow !acc _ = acc

    goTele !acc (HsForAllVis _ tvbs) = List.foldl' goTvb acc tvbs
    goTele !acc (HsForAllInvis _ tvbs) = List.foldl' goTvb acc tvbs

    goOuterBndrs :: r -> HsOuterTyVarBndrs flag GhcPs -> r
    goOuterBndrs !acc HsOuterImplicit{} = acc
    goOuterBndrs !acc (HsOuterExplicit _ tvbs) = List.foldl' goTvb acc tvbs

    goQTyVars !acc (HsQTvs _ tvbs) = List.foldl' goTvb acc tvbs

    goTvb :: r -> LHsTyVarBndr flag GhcPs -> r
    goTvb !acc (L _ (HsTvb _ _ v k)) =
      let !a1 = case v of HsBndrVar _ r -> f acc r; HsBndrWildCard{} -> acc
       in case k of HsBndrKind _ kt -> goType a1 kt; HsBndrNoKind{} -> a1

    goSigType !acc (L _ (HsSig _ bndrs ty)) = goType (goOuterBndrs acc bndrs) ty
{-# INLINEABLE foldlDeclRdrNames #-}

declAllRdrNames :: LHsDecl GhcPs -> [LocatedN RdrName]
declAllRdrNames d = reverse (foldlDeclRdrNames (flip (:)) [] d)
