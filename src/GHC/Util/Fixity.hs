{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

-- | Re-associating operator applications according to fixities.
--
-- GHC's parser leaves operator applications associated to the left and the
-- renamer fixes them up with the fixities in scope. A linter has no
-- renamer, so this does the same with a table of known fixities.
--
-- This implements the algorithm of @Language.Haskell.GhclibParserEx.Fixity@
-- in a single direct bottom-up traversal over expressions and patterns,
-- using an 'IntMap' keyed by 'FastString' unique instead of a linear list
-- lookup and avoiding generic 'Data.Data' traversal overhead.
module GHC.Util.Fixity
  ( FixityTable
  , mkFixityTable
  , extendFixityTable
  , applyFixities
  , applyFixitiesModule
  , applyFixitiesModuleWith
  , applyFixitiesDecl
  , applyFixitiesDeclWith
  , applyFixitiesExpr
  , applyFixitiesExprWith
  , fixitiesFromModule
  ) where

import Data.Data (Data)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import GHC.Data.FastString (fsLit, uniqueOfFS)
import GHC.Hs
import GHC.Types.Fixity
import GHC.Types.Name.Occurrence (occNameFS, occNameString)
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
import GHC.Types.SrcLoc
import Language.Haskell.GhclibParserEx.Fixity (baseFixities)

import Data.Generics.Uniplate.DataOnly (transformBi)

-- | Fixities by operator 'FastString' unique. The first fixity given for a name wins.
newtype FixityTable = FixityTable (IntMap Fixity)

baseFixityMap :: IntMap Fixity
baseFixityMap = IntMap.fromListWith (\_ old -> old) [(uniqueOfFS (fsLit k), v) | (k, v) <- baseFixities]

-- | With no fixities, the fixities of @base@ are used.
mkFixityTable :: [(String, Fixity)] -> FixityTable
mkFixityTable [] = FixityTable baseFixityMap
mkFixityTable fixities =
  FixityTable $ IntMap.fromListWith (\_ old -> old) [(uniqueOfFS (fsLit k), v) | (k, v) <- fixities]

-- | Prepend module-local fixities onto an existing 'FixityTable'. When there
--   are no local fixities (the common case), returns the base table in O(1).
extendFixityTable :: [(String, Fixity)] -> FixityTable -> FixityTable
extendFixityTable [] base = base
extendFixityTable extras (FixityTable base) =
  FixityTable $
    IntMap.union
      (IntMap.fromListWith (\_ old -> old) [(uniqueOfFS (fsLit k), v) | (k, v) <- extras])
      base

lookupFixity :: FixityTable -> RdrName -> Fixity
lookupFixity (FixityTable table) name =
  IntMap.findWithDefault defaultFixity (uniqueOfFS (occNameFS (rdrNameOcc name))) table
{-# INLINE lookupFixity #-}

-- | Generic fallback for arbitrary 'Data' values.
applyFixities :: Data a => [(String, Fixity)] -> a -> a
applyFixities fixities = transformBi (patFix table) . transformBi (expFix table)
  where
    !table = mkFixityTable fixities

-- | Single-pass direct fixity resolution over a parsed module using a pre-built 'FixityTable'.
applyFixitiesModuleWith :: FixityTable -> Located (HsModule GhcPs) -> Located (HsModule GhcPs)
applyFixitiesModuleWith !table (L loc modu) =
  L loc modu{hsmodDecls = map (fixDecl table) (hsmodDecls modu)}

-- | Single-pass direct fixity resolution over a parsed module.
applyFixitiesModule :: [(String, Fixity)] -> Located (HsModule GhcPs) -> Located (HsModule GhcPs)
applyFixitiesModule fixities = applyFixitiesModuleWith (mkFixityTable fixities)

applyFixitiesDeclWith :: FixityTable -> LHsDecl GhcPs -> LHsDecl GhcPs
applyFixitiesDeclWith = fixDecl

applyFixitiesDecl :: [(String, Fixity)] -> LHsDecl GhcPs -> LHsDecl GhcPs
applyFixitiesDecl fixities = fixDecl (mkFixityTable fixities)

applyFixitiesExprWith :: FixityTable -> LHsExpr GhcPs -> LHsExpr GhcPs
applyFixitiesExprWith = fixExpr

applyFixitiesExpr :: [(String, Fixity)] -> LHsExpr GhcPs -> LHsExpr GhcPs
applyFixitiesExpr fixities = fixExpr (mkFixityTable fixities)

-- | The fixity declarations at the top level of a module.
fixitiesFromModule :: Located (HsModule GhcPs) -> [(String, Fixity)]
fixitiesFromModule (L _ m) = concatMap declFixities $ hsmodDecls m
  where
    declFixities :: LHsDecl GhcPs -> [(String, Fixity)]
    declFixities (L _ (SigD _ (FixSig _ (FixitySig _ ops fixity)))) =
      [(occNameString (rdrNameOcc (unLoc op)), fixity) | op <- ops]
    declFixities _ = []

---------------------------------------------------------------------
-- SINGLE-PASS BOTTOM-UP AST FIXITY TRAVERSAL

fixDecl :: FixityTable -> LHsDecl GhcPs -> LHsDecl GhcPs
fixDecl !table d@(L loc decl) = case decl of
  ValD ext b -> L loc (ValD ext (fixBind table b))
  TyClD ext (ClassDecl ce ctxt nm tvs fx fds sigs meths ats atdefs docs) ->
    L loc (TyClD ext (ClassDecl ce ctxt nm tvs fx fds sigs (map (fixLBind table) meths) ats atdefs docs))
  InstD ext (ClsInstD cie (ClsInstDecl ce pty binds sigs tfis dfis ov)) ->
    L loc (InstD ext (ClsInstD cie (ClsInstDecl ce pty (map (fixLBind table) binds) sigs tfis dfis ov)))
  AnnD ext (HsAnnotation ae prov e) ->
    L loc (AnnD ext (HsAnnotation ae prov (fixExpr table e)))
  RuleD ext (HsRules re rs) ->
    L loc (RuleD ext (HsRules re (map (fixRule table) rs)))
  SpliceD ext (SpliceDecl se (L sl sp) dec) ->
    L loc (SpliceD ext (SpliceDecl se (L sl (fixSplice table sp)) dec))
  -- Other declarations (type/data/family/sig/foreign/warning/doc/role) cannot
  -- contain expressions or patterns except via TH splices in types.
  TyClD{} -> d
  InstD{} -> d
  DerivD{} -> d
  SigD{} -> d
  KindSigD{} -> d
  DefD{} -> d
  ForD{} -> d
  WarningD{} -> d
  DocD{} -> d
  RoleAnnotD{} -> d

fixRule :: FixityTable -> LRuleDecl GhcPs -> LRuleDecl GhcPs
fixRule !table (L loc (HsRule ext nm act tvs tmvs lhs rhs)) =
  L loc (HsRule ext nm act tvs tmvs (fixExpr table lhs) (fixExpr table rhs))

fixLBind :: FixityTable -> LHsBind GhcPs -> LHsBind GhcPs
fixLBind !table (L loc b) = L loc (fixBind table b)

fixBind :: FixityTable -> HsBind GhcPs -> HsBind GhcPs
fixBind !table = \case
  FunBind ext fid mg -> FunBind ext fid (fixMG table mg)
  PatBind ext pat mult grhss -> PatBind ext (fixPat table pat) mult (fixGRHSs table fixExpr grhss)
  VarBind ext vid e -> VarBind ext vid (fixExpr table e)
  PatSynBind ext (PSB pe pid pargs pat dir) ->
    PatSynBind ext (PSB pe pid pargs (fixPat table pat) (fixPatSynDir table dir))

fixPatSynDir :: FixityTable -> HsPatSynDir GhcPs -> HsPatSynDir GhcPs
fixPatSynDir !table (ExplicitBidirectional mg) = ExplicitBidirectional (fixMG table mg)
fixPatSynDir _ d = d

fixLocalBinds :: FixityTable -> HsLocalBinds GhcPs -> HsLocalBinds GhcPs
fixLocalBinds !table = \case
  HsValBinds ext (ValBinds ve binds sigs) ->
    HsValBinds ext (ValBinds ve (map (fixLBind table) binds) sigs)
  HsIPBinds ext (IPBinds ie binds) ->
    HsIPBinds ext (IPBinds ie (map (\(L l (IPBind be nm e)) -> L l (IPBind be nm (fixExpr table e))) binds))
  e@EmptyLocalBinds{} -> e

fixMG :: FixityTable -> MatchGroup GhcPs (LHsExpr GhcPs) -> MatchGroup GhcPs (LHsExpr GhcPs)
fixMG !table (MG ext (L l alts)) = MG ext (L l (map (fixMatch table fixExpr) alts))

fixMGCmd :: FixityTable -> MatchGroup GhcPs (LHsCmd GhcPs) -> MatchGroup GhcPs (LHsCmd GhcPs)
fixMGCmd !table (MG ext (L l alts)) = MG ext (L l (map (fixMatch table fixCmd) alts))

fixMatch
  :: FixityTable
  -> (FixityTable -> body -> body)
  -> LMatch GhcPs body
  -> LMatch GhcPs body
fixMatch !table fb (L loc (Match ext ctxt (L lp pats) grhss)) =
  L loc (Match ext ctxt (L lp (map (fixPat table) pats)) (fixGRHSs table fb grhss))

fixGRHSs
  :: FixityTable
  -> (FixityTable -> body -> body)
  -> GRHSs GhcPs body
  -> GRHSs GhcPs body
fixGRHSs !table fb (GRHSs ext grhss binds) =
  GRHSs ext (map (fixGRHS table fb) grhss) (fixLocalBinds table binds)

fixGRHS
  :: FixityTable
  -> (FixityTable -> body -> body)
  -> LGRHS GhcPs body
  -> LGRHS GhcPs body
fixGRHS !table fb (L loc (GRHS ext stmts body)) =
  L loc (GRHS ext (map (fixStmt table fixExpr) stmts) (fb table body))

fixStmt
  :: FixityTable
  -> (FixityTable -> body -> body)
  -> LStmtLR GhcPs GhcPs body
  -> LStmtLR GhcPs GhcPs body
fixStmt !table fb (L loc s) = L loc $ case s of
  LastStmt ext body b se -> LastStmt ext (fb table body) b se
  BindStmt ext pat body -> BindStmt ext (fixPat table pat) (fb table body)
  BodyStmt ext body se1 se2 -> BodyStmt ext (fb table body) se1 se2
  LetStmt ext binds -> LetStmt ext (fixLocalBinds table binds)
  ParStmt ext blocks e se ->
    ParStmt ext (map (\(ParStmtBlock pe stmts vs se') -> ParStmtBlock pe (map (fixStmt table fixExpr) stmts) vs se') blocks) e se
  TransStmt ext form stmts bndrs using mby ret bnd fmp ->
    TransStmt ext form (map (fixStmt table fixExpr) stmts) bndrs (fixExpr table using) (fmap (fixExpr table) mby) ret bnd fmp
  RecStmt ext (L ls stmts) l1 l2 s1 s2 s3 ->
    RecStmt ext (L ls (map (fixStmt table fb) stmts)) l1 l2 s1 s2 s3

fixCmdTop :: FixityTable -> LHsCmdTop GhcPs -> LHsCmdTop GhcPs
fixCmdTop !table (L loc (HsCmdTop ext cmd)) = L loc (HsCmdTop ext (fixCmd table cmd))

fixCmd :: FixityTable -> LHsCmd GhcPs -> LHsCmd GhcPs
fixCmd !table (L loc c) = L loc $ case c of
  HsCmdArrApp ext e1 e2 t b -> HsCmdArrApp ext (fixExpr table e1) (fixExpr table e2) t b
  HsCmdArrForm ext e1 fx cmds -> HsCmdArrForm ext (fixExpr table e1) fx (map (fixCmdTop table) cmds)
  HsCmdApp ext cmd e1 -> HsCmdApp ext (fixCmd table cmd) (fixExpr table e1)
  HsCmdLam ext v mg -> HsCmdLam ext v (fixMGCmd table mg)
  HsCmdPar ext cmd -> HsCmdPar ext (fixCmd table cmd)
  HsCmdCase ext e1 mg -> HsCmdCase ext (fixExpr table e1) (fixMGCmd table mg)
  HsCmdIf ext se e1 c1 c2 -> HsCmdIf ext se (fixExpr table e1) (fixCmd table c1) (fixCmd table c2)
  HsCmdLet ext binds cmd -> HsCmdLet ext (fixLocalBinds table binds) (fixCmd table cmd)
  HsCmdDo ext (L ls stmts) -> HsCmdDo ext (L ls (map (fixStmt table fixCmd) stmts))

fixSplice :: FixityTable -> HsUntypedSplice GhcPs -> HsUntypedSplice GhcPs
fixSplice !table (HsUntypedSpliceExpr ext e) = HsUntypedSpliceExpr ext (fixExpr table e)
fixSplice _ q@HsQuasiQuote{} = q

fixQuote :: FixityTable -> HsQuote GhcPs -> HsQuote GhcPs
fixQuote !table = \case
  ExpBr ext e -> ExpBr ext (fixExpr table e)
  PatBr ext p -> PatBr ext (fixPat table p)
  DecBrL ext ds -> DecBrL ext (map (fixDecl table) ds)
  q -> q

fixExpr :: FixityTable -> LHsExpr GhcPs -> LHsExpr GhcPs
fixExpr !table orig@(L loc e) = case e of
  HsVar{} -> orig
  HsUnboundVar{} -> orig
  HsOverLabel{} -> orig
  HsIPVar{} -> orig
  HsOverLit{} -> orig
  HsLit{} -> orig
  HsProjection{} -> orig
  HsEmbTy{} -> orig
  HsApp ext a b -> L loc (HsApp ext (fixExpr table a) (fixExpr table b))
  OpApp _ l op r ->
    let !l' = fixExpr table l
        !op' = fixExpr table op
        !r' = fixExpr table r
     in mkOpApp table loc l' op' (operatorFixity table op') r'
  HsPar ext a -> L loc (HsPar ext (fixExpr table a))
  NegApp ext a se -> L loc (NegApp ext (fixExpr table a) se)
  SectionL ext a b -> L loc (SectionL ext (fixExpr table a) (fixExpr table b))
  SectionR ext a b -> L loc (SectionR ext (fixExpr table a) (fixExpr table b))
  HsLam ext v mg -> L loc (HsLam ext v (fixMG table mg))
  HsAppType ext a ty -> L loc (HsAppType ext (fixExpr table a) ty)
  ExplicitTuple ext args box -> L loc (ExplicitTuple ext (map fixTupArg args) box)
    where
      fixTupArg (Present pe a) = Present pe (fixExpr table a)
      fixTupArg m@Missing{} = m
  ExplicitSum ext tag w a -> L loc (ExplicitSum ext tag w (fixExpr table a))
  HsCase ext scrut mg -> L loc (HsCase ext (fixExpr table scrut) (fixMG table mg))
  HsIf ext c t f -> L loc (HsIf ext (fixExpr table c) (fixExpr table t) (fixExpr table f))
  HsMultiIf ext grhss -> L loc (HsMultiIf ext (map (fixGRHS table fixExpr) grhss))
  HsLet ext binds body -> L loc (HsLet ext (fixLocalBinds table binds) (fixExpr table body))
  HsDo ext fl (L ls stmts) -> L loc (HsDo ext fl (L ls (map (fixStmt table fixExpr) stmts)))
  ExplicitList ext es -> L loc (ExplicitList ext (map (fixExpr table) es))
  RecordCon ext con (HsRecFields re flds dd) ->
    L loc (RecordCon ext con (HsRecFields re (map (\(L l (HsFieldBind ann lhs rhs pun)) -> L l (HsFieldBind ann lhs (fixExpr table rhs) pun)) flds) dd))
  RecordUpd ext a flds ->
    L loc (RecordUpd ext (fixExpr table a) (fixRecUpd flds))
    where
      fixRecUpd (RegularRecUpdFields ue fs) =
        RegularRecUpdFields ue (map (\(L l (HsFieldBind ann lhs rhs pun)) -> L l (HsFieldBind ann lhs (fixExpr table rhs) pun)) fs)
      fixRecUpd (OverloadedRecUpdFields ue fs) =
        OverloadedRecUpdFields ue (map (\(L l (HsFieldBind ann lhs rhs pun)) -> L l (HsFieldBind ann lhs (fixExpr table rhs) pun)) fs)
  HsGetField ext a fld -> L loc (HsGetField ext (fixExpr table a) fld)
  ExprWithTySig ext a ty -> L loc (ExprWithTySig ext (fixExpr table a) ty)
  ArithSeq ext se info -> L loc (ArithSeq ext se (fixArithSeq info))
    where
      fixArithSeq (From a) = From (fixExpr table a)
      fixArithSeq (FromThen a b) = FromThen (fixExpr table a) (fixExpr table b)
      fixArithSeq (FromTo a b) = FromTo (fixExpr table a) (fixExpr table b)
      fixArithSeq (FromThenTo a b c) = FromThenTo (fixExpr table a) (fixExpr table b) (fixExpr table c)
  HsTypedBracket ext a -> L loc (HsTypedBracket ext (fixExpr table a))
  HsUntypedBracket ext q -> L loc (HsUntypedBracket ext (fixQuote table q))
  HsTypedSplice ext a -> L loc (HsTypedSplice ext (fixExpr table a))
  HsUntypedSplice ext sp -> L loc (HsUntypedSplice ext (fixSplice table sp))
  HsProc ext pat cmdTop -> L loc (HsProc ext (fixPat table pat) (fixCmdTop table cmdTop))
  HsStatic ext a -> L loc (HsStatic ext (fixExpr table a))
  HsPragE ext p a -> L loc (HsPragE ext p (fixExpr table a))
  HsForAll ext tele a -> L loc (HsForAll ext tele (fixExpr table a))
  HsQual ext (L lc ctx) a -> L loc (HsQual ext (L lc (map (fixExpr table) ctx)) (fixExpr table a))
  HsFunArr ext arr a b ->
    let arr' = case arr of
          HsExplicitMult ae m -> HsExplicitMult ae (fixExpr table m)
          other -> other
     in L loc (HsFunArr ext arr' (fixExpr table a) (fixExpr table b))

fixPat :: FixityTable -> LPat GhcPs -> LPat GhcPs
fixPat !table orig@(L loc p) = case p of
  WildPat{} -> orig
  VarPat{} -> orig
  LitPat{} -> orig
  NPat{} -> orig
  NPlusKPat{} -> orig
  EmbTyPat{} -> orig
  InvisPat{} -> orig
  LazyPat ext p1 -> L loc (LazyPat ext (fixPat table p1))
  AsPat ext n p1 -> L loc (AsPat ext n (fixPat table p1))
  ParPat ext p1 -> L loc (ParPat ext (fixPat table p1))
  BangPat ext p1 -> L loc (BangPat ext (fixPat table p1))
  ListPat ext ps -> L loc (ListPat ext (map (fixPat table) ps))
  TuplePat ext ps box -> L loc (TuplePat ext (map (fixPat table) ps) box)
  OrPat ext ps -> L loc (OrPat ext (fmap (fixPat table) ps))
  SumPat ext p1 tag w -> L loc (SumPat ext (fixPat table p1) tag w)
  ConPat ext con details -> case details of
    PrefixCon tyargs args -> L loc (ConPat ext con (PrefixCon tyargs (map (fixPat table) args)))
    RecCon (HsRecFields re flds dd) ->
      L loc (ConPat ext con (RecCon (HsRecFields re (map (\(L l (HsFieldBind ann lhs rhs pun)) -> L l (HsFieldBind ann lhs (fixPat table rhs) pun)) flds) dd)))
    InfixCon p1 p2 ->
      let !p1' = fixPat table p1
          !p2' = fixPat table p2
       in L loc (mkConOpPat table con (lookupFixity table (unLoc con)) p1' p2')
  ViewPat ext e1 p1 -> L loc (ViewPat ext (fixExpr table e1) (fixPat table p1))
  SplicePat ext sp -> L loc (SplicePat ext (fixSplice table sp))
  SigPat ext p1 sig -> L loc (SigPat ext (fixPat table p1) sig)

---------------------------------------------------------------------
-- OPERATOR RE-ASSOCIATION

-- | Applied bottom-up, so the left operand is already re-associated.
expFix :: FixityTable -> LHsExpr GhcPs -> LHsExpr GhcPs
expFix table (L loc (OpApp _ l op r)) = mkOpApp table loc l op (operatorFixity table op) r
expFix _ e = e

-- | The fixity of an operator. The parser only puts variables in operator
-- position, so the default is never used for code that parses.
operatorFixity :: FixityTable -> LHsExpr GhcPs -> Fixity
operatorFixity table (L _ (HsVar _ (L _ name))) = lookupFixity table name
operatorFixity _ _ = defaultFixity

-- | Build @e1 op2 e2@, where @e1@ is already re-associated and @e2@ is not
-- an operator application (but may be a negation). This is GHC's
-- @mkOpAppRn@ without the error reporting.
mkOpApp :: FixityTable -> SrcSpanAnnA -> LHsExpr GhcPs -> LHsExpr GhcPs -> Fixity -> LHsExpr GhcPs -> LHsExpr GhcPs
-- (e11 `op1` e12) `op2` e2
mkOpApp table loc e1@(L _ (OpApp x1 e11 op1 e12)) op2 fix2 e2
  | nofixError = L loc (OpApp noExtField e1 op2 e2)
  | associateRight = L loc (OpApp x1 e11 op1 (mkOpApp table (combineLocsA e12 e2) e12 op2 fix2 e2))
  where
    (nofixError, associateRight) = compareFixity (operatorFixity table op1) fix2
-- (- negArg) `op` e2
mkOpApp table loc e1@(L _ (NegApp _ negArg negName)) op2 fix2 e2
  | nofixError = L loc (OpApp noExtField e1 op2 e2)
  | associateRight = L loc (NegApp noAnn (mkOpApp table (combineLocsA negArg e2) negArg op2 fix2 e2) negName)
  where
    (nofixError, associateRight) = compareFixity negateFixity fix2
-- e1 `op` - negArg. Negation can appear on the right; we want right
-- association there.
mkOpApp _ loc e1 op1 fix1 e2@(L _ NegApp {})
  | not associateRight = L loc (OpApp noExtField e1 op1 e2)
  where
    (_, associateRight) = compareFixity fix1 negateFixity
mkOpApp _ loc e1 op _ e2 = L loc (OpApp noExtField e1 op e2)

patFix :: FixityTable -> LPat GhcPs -> LPat GhcPs
patFix table (L loc (ConPat _ op (InfixCon p1 p2))) =
  L loc (mkConOpPat table op (lookupFixity table $ unLoc op) p1 p2)
patFix _ p = p

-- | The pattern equivalent of 'mkOpApp'.
mkConOpPat :: FixityTable -> LocatedN RdrName -> Fixity -> LPat GhcPs -> LPat GhcPs -> Pat GhcPs
mkConOpPat table op2 fix2 p1@(L loc (ConPat _ op1 (InfixCon p11 p12))) p2
  | nofixError = ConPat noAnn op2 (InfixCon p1 p2)
  | associateRight = ConPat noAnn op1 (InfixCon p11 (L loc (mkConOpPat table op2 fix2 p12 p2)))
  | otherwise = ConPat noAnn op2 (InfixCon p1 p2)
  where
    fix1 = lookupFixity table $ unLoc op1
    (nofixError, associateRight) = compareFixity fix1 fix2
mkConOpPat _ op _ p1 p2 = ConPat noAnn op (InfixCon p1 p2)
