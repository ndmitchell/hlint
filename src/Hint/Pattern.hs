{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns, PatternGuards, TypeFamilies #-}

{-
    Improve the structure of code

<TEST>
yes x y = if a then b else if c then d else e -- yes x y ; | a = b ; | c = d ; | otherwise = e
x `yes` y = if a then b else if c then d else e -- x `yes` y ; | a = b ; | c = d ; | otherwise = e
no x y = if a then b else c
-- foo b | c <- f b = c -- foo (f -> c) = c
-- foo x y b z | c:cs <- f g b = c -- foo x y (f g -> c:cs) z = c
foo b | c <- f b = c + b
foo b | c <- f b = c where f = here
foo b | c <- f b = c where foo = b
foo b | c <- f b = c \
      | c <- f b = c
foo x = yes x x where yes x y = if a then b else if c then d else e -- yes x y ; | a = b ; | c = d ; | otherwise = e
foo x | otherwise = y -- foo x = y
foo x = x + x where --
foo x | a = b | True = d -- foo x | a = b ; | otherwise = d
foo (Bar _ _ _ _) = x -- Bar{}
foo (Bar _ x _ _) = x
foo (Bar _ _) = x
foo = case f v of _ -> x -- x
foo = case v of v -> x -- x
foo = case v of z -> z
foo = case v of _ | False -> x
foo x | x < -2 * 3 = 4
foo = case v of !True -> x -- True
{-# LANGUAGE BangPatterns #-}; foo = case v of !True -> x -- True
{-# LANGUAGE BangPatterns #-}; foo = case v of !(Just x) -> x -- (Just x)
{-# LANGUAGE BangPatterns #-}; foo = case v of !(x : xs) -> x -- (x:xs)
{-# LANGUAGE BangPatterns #-}; foo = case v of !1 -> x -- 1
{-# LANGUAGE BangPatterns #-}; foo = case v of !x -> x
{-# LANGUAGE BangPatterns #-}; foo = case v of !(I# x) -> y -- (I# x)
foo = let ~x = 1 in y -- x
foo = let ~(x:xs) = y in z
{-# LANGUAGE BangPatterns #-}; foo = let !x = undefined in y
{-# LANGUAGE BangPatterns #-}; foo = let !(I# x) = 4 in x
{-# LANGUAGE BangPatterns #-}; foo = let !(Just x) = Nothing in 3
{-# LANGUAGE BangPatterns #-}; foo = 1 where f !False = 2 -- False
{-# LANGUAGE BangPatterns #-}; foo = 1 where !False = True
{-# LANGUAGE BangPatterns #-}; foo = 1 where g (Just !True) = Nothing -- True
{-# LANGUAGE BangPatterns #-}; foo = 1 where Just !True = Nothing
foo otherwise = 1 -- _
foo ~x = y -- x
{-# LANGUAGE Strict #-} foo ~x = y
{-# LANGUAGE BangPatterns #-}; foo !(x, y) = x -- (x, y)
{-# LANGUAGE BangPatterns #-}; foo ![x] = x -- [x]
foo !Bar { bar = x } = x -- Bar { bar = x }
{-# LANGUAGE BangPatterns #-}; l !(() :: ()) = x -- (() :: ())
foo x@_ = x -- x
foo x@Foo = x
otherwise = True
</TEST>
-}


module Hint.Pattern(patternHint) where

import Hint.Type(DeclHint,Idea,modComments,firstDeclComments,ideaTo,toSSA,toRefactSrcSpan,suggest,suggestRemove,warn)
import GHC.Util.Traverse (foldlExprChildren, foldlPatChildren)
import Data.Function
import Data.List.Extra
import Data.Maybe
import Data.Either
import Refact.Types hiding (RType(Pattern, Match), SrcSpan)
import Refact.Types qualified as R (RType(Pattern, Match), SrcSpan)

import GHC.Data.FastString (FastString, fsLit)
import GHC.Hs hiding(asPattern)
import GHC.Types.SrcLoc
import GHC.Types.Name.Reader
import GHC.Types.Name.Occurrence
import GHC.Types.Basic hiding (Pattern)
import GHC.Data.Strict qualified

import GHC.Util
import Language.Haskell.GhclibParserEx.GHC.Hs.Pat
import Language.Haskell.GhclibParserEx.GHC.Hs.Expr
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader

patternHint :: DeclHint
patternHint _scope modu = \x@(L declLoc _) ->
    revFast (goDecl declLoc strict [] x)
  where
    -- Comments appearing without an empty line before the first
    -- declaration in a module are now associated with the declaration
    -- not the module so to be safe, look also at `firstDeclComments
    -- modu`
    -- (https://gitlab.haskell.org/ghc/ghc/-/merge_requests/9517).
    !strict = "Strict" `elem` concatMap snd (languagePragmas (pragmas (modComments modu) ++ pragmas (firstDeclComments modu)))

    revFast [] = []
    revFast [a] = [a]
    revFast xs = reverse xs

-- | Single-pass strict traversal checking function/pattern bindings ('hints'),
--   lazy/strict patterns ('patHint'), and redundant @case@ expressions ('expHint')
--   without cloning the AST or walking it multiple times.
goDecl :: SrcSpanAnnA -> Bool -> [Idea] -> LHsDecl GhcPs -> [Idea]
goDecl declLoc !strict !acc (L _ d) = case d of
  ValD _ b -> goBind declLoc strict acc b
  TyClD _ (ClassDecl _ _ _ _ _ _ _ meths _ _ _) -> foldl' (\a (L _ b) -> goBind declLoc strict a b) acc meths
  InstD _ (ClsInstD _ (ClsInstDecl _ _ binds _ _ _ _)) -> foldl' (\a (L _ b) -> goBind declLoc strict a b) acc binds
  AnnD _ (HsAnnotation _ _ e) -> goExpr declLoc strict True acc e
  RuleD _ (HsRules _ rs) -> foldl' (\a (L _ (HsRule _ _ _ _ _ l r)) -> goExpr declLoc strict True (goExpr declLoc strict True a l) r) acc rs
  SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) _) -> goExpr declLoc strict True acc e
  _ -> acc

goBind :: SrcSpanAnnA -> Bool -> [Idea] -> HsBind GhcPs -> [Idea]
goBind declLoc !strict !acc b = case b of
  FunBind _ _ (MG _ (L _ alts)) ->
    foldl' (goFunMatch declLoc strict) acc alts
  o@(PatBind _ pat _ grhss) ->
    let gen msg (Pattern _ _ [p'] r') rs =
          suggest msg (noLoc o :: Located (HsBind GhcPs)) (noLoc (PatBind noExtField p' (pat_mult o) r') :: Located (HsBind GhcPs)) rs
        gen _ _ _ = error "Hint.Pattern: invariant violated"
        !acc1 = foldl' (flip (:)) acc (hints gen (Pattern (locA declLoc) Bind [pat] grhss))
        !acc2 = foldl' (flip (:)) acc1 (patHint strict False pat)
        -- Inside PatBind's pat_lhs, sub-patterns are NOT checked with strict=True
        -- (matching transformBi noPatBind), though ViewPat/SplicePat expressions
        -- still need expHint.
        !acc3 = goPat declLoc strict False acc2 pat
     in goGRHSs declLoc strict True acc3 grhss
  VarBind _ _ e -> goExpr declLoc strict True acc e
  PatSynBind _ (PSB _ _ _ pat dir) ->
    let !acc1 = goPat declLoc strict True acc pat
     in case dir of
          ExplicitBidirectional mg -> goMG declLoc strict True acc1 mg
          _ -> acc1

goFunMatch :: SrcSpanAnnA -> Bool -> [Idea] -> LMatch GhcPs (LHsExpr GhcPs) -> [Idea]
goFunMatch declLoc !strict !acc o@(L loc (Match _ ctx (L lpats pats) grhss)) =
  let gen msg (Pattern _ _ ps' r') =
        suggest msg (reLoc o) (noLoc (Match noExtField ctx (L lpats ps') r') :: Located (Match GhcPs (LHsExpr GhcPs)))
      !acc1 = foldl' (flip (:)) acc (hints gen (Pattern (locA loc) R.Match pats grhss))
      !acc2 = foldl' (goPat declLoc strict True) acc1 pats
   in goGRHSs declLoc strict True acc2 grhss

goMG :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> MatchGroup GhcPs (LHsExpr GhcPs) -> [Idea]
goMG declLoc !strict !checkPats !acc (MG _ (L _ alts)) =
  foldl' (\a (L _ (Match _ _ (L _ pats) grhss)) ->
    let !a1 = foldl' (goPat declLoc strict checkPats) a pats
     in goGRHSs declLoc strict checkPats a1 grhss) acc alts

goGRHSs :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> GRHSs GhcPs (LHsExpr GhcPs) -> [Idea]
goGRHSs declLoc !strict !checkPats !acc (GRHSs _ grhss binds) =
  let !acc1 = foldl' (goGRHS declLoc strict checkPats) acc grhss
   in goLocalBinds declLoc strict checkPats acc1 binds

goGRHS :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> LGRHS GhcPs (LHsExpr GhcPs) -> [Idea]
goGRHS declLoc !strict !checkPats !acc (L _ (GRHS _ stmts body)) =
  let !acc1 = foldl' (goStmt declLoc strict checkPats) acc stmts
   in goExpr declLoc strict checkPats acc1 body

goLocalBinds :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> HsLocalBinds GhcPs -> [Idea]
goLocalBinds declLoc !strict !checkPats !acc = \case
  HsValBinds _ (ValBinds _ binds _) ->
    if checkPats
      then foldl' (\a (L _ b) -> goBind declLoc strict a b) acc binds
      else foldl' (\a (L _ b) -> goBindNoPats declLoc strict a b) acc binds
  HsIPBinds _ (IPBinds _ binds) ->
    foldl' (\a (L _ (IPBind _ _ e)) -> goExpr declLoc strict checkPats a e) acc binds
  EmptyLocalBinds{} -> acc

goBindNoPats :: SrcSpanAnnA -> Bool -> [Idea] -> HsBind GhcPs -> [Idea]
goBindNoPats declLoc !strict !acc = \case
  FunBind _ _ mg -> goMG declLoc strict False acc mg
  PatBind _ pat _ grhss -> goGRHSs declLoc strict False (goPat declLoc strict False acc pat) grhss
  VarBind _ _ e -> goExpr declLoc strict False acc e
  PatSynBind _ (PSB _ _ _ pat dir) ->
    let !a1 = goPat declLoc strict False acc pat
     in case dir of
          ExplicitBidirectional mg -> goMG declLoc strict False a1 mg
          _ -> a1

goStmt :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> ExprLStmt GhcPs -> [Idea]
goStmt declLoc !strict !checkPats !acc (L _ s) = case s of
  LastStmt _ body _ _ -> goExpr declLoc strict checkPats acc body
  BindStmt _ pat body ->
    let !acc1 = goPat declLoc strict checkPats acc pat
     in goExpr declLoc strict checkPats acc1 body
  BodyStmt _ body _ _ -> goExpr declLoc strict checkPats acc body
  LetStmt _ binds -> goLocalBinds declLoc strict checkPats acc binds
  ParStmt _ blocks _ _ ->
    foldl' (\a (ParStmtBlock _ stmts _ _) -> foldl' (goStmt declLoc strict checkPats) a stmts) acc blocks
  TransStmt _ _ stmts _ using mby _ _ _ ->
    let !a1 = foldl' (goStmt declLoc strict checkPats) acc stmts
        !a2 = goExpr declLoc strict checkPats a1 using
     in maybe a2 (goExpr declLoc strict checkPats a2) mby
  RecStmt _ (L _ stmts) _ _ _ _ _ -> foldl' (goStmt declLoc strict checkPats) acc stmts

goPat :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> LPat GhcPs -> [Idea]
goPat declLoc !strict !checkPats !acc p@(L _ pat) =
  let !acc1 = if checkPats then foldl' (flip (:)) acc (patHint strict True p) else acc
   in case pat of
        ViewPat _ e p1 ->
          let !acc2 = goExpr declLoc strict checkPats acc1 e
           in goPat declLoc strict checkPats acc2 p1
        SplicePat _ (HsUntypedSpliceExpr _ e) -> goExpr declLoc strict checkPats acc1 e
        _ -> foldlPatChildren (goPat declLoc strict checkPats) acc1 p

goExpr :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> LHsExpr GhcPs -> [Idea]
goExpr declLoc !strict !checkPats !acc orig@(L _ e) = case e of
  HsCase _ scrut mg ->
    let !acc1 = foldl' (flip (:)) acc (expHint orig)
        !acc2 = goExpr declLoc strict checkPats acc1 scrut
     in goMG declLoc strict checkPats acc2 mg
  HsLam _ _ mg -> goMG declLoc strict checkPats acc mg
  HsLet _ binds body ->
    let !acc1 = goLocalBinds declLoc strict checkPats acc binds
     in goExpr declLoc strict checkPats acc1 body
  HsDo _ _ (L _ stmts) -> foldl' (goStmt declLoc strict checkPats) acc stmts
  HsMultiIf _ grhss -> foldl' (goGRHS declLoc strict checkPats) acc grhss
  HsUntypedBracket _ (DecBrL _ ds) ->
    foldl' (goDecl declLoc strict) acc ds
  HsProc _ pat cmdTop ->
    let !acc1 = goPat declLoc strict checkPats acc pat
     in goCmdTop declLoc strict checkPats acc1 cmdTop
  _ -> foldlExprChildren (goExpr declLoc strict checkPats) acc orig

goCmdTop :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> LHsCmdTop GhcPs -> [Idea]
goCmdTop declLoc !strict !checkPats !acc (L _ (HsCmdTop _ cmd)) = goCmd declLoc strict checkPats acc cmd

goCmd :: SrcSpanAnnA -> Bool -> Bool -> [Idea] -> LHsCmd GhcPs -> [Idea]
goCmd declLoc !strict !checkPats !acc (L _ c) = case c of
  HsCmdArrApp _ e1 e2 _ _ -> goExpr declLoc strict checkPats (goExpr declLoc strict checkPats acc e1) e2
  HsCmdArrForm _ e1 _ cmds -> foldl' (goCmdTop declLoc strict checkPats) (goExpr declLoc strict checkPats acc e1) cmds
  HsCmdApp _ cmd e1 -> goExpr declLoc strict checkPats (goCmd declLoc strict checkPats acc cmd) e1
  HsCmdLam _ _ (MG _ (L _ alts)) -> foldl' goCmdMatch acc alts
  HsCmdPar _ cmd -> goCmd declLoc strict checkPats acc cmd
  HsCmdCase _ e1 (MG _ (L _ alts)) -> foldl' goCmdMatch (goExpr declLoc strict checkPats acc e1) alts
  HsCmdIf _ _ e1 c1 c2 -> goCmd declLoc strict checkPats (goCmd declLoc strict checkPats (goExpr declLoc strict checkPats acc e1) c1) c2
  HsCmdLet _ binds cmd -> goCmd declLoc strict checkPats (goLocalBinds declLoc strict checkPats acc binds) cmd
  HsCmdDo _ (L _ stmts) -> foldl' goCmdStmt acc stmts
  where
    goCmdMatch !a (L _ (Match _ _ (L _ pats) (GRHSs _ grhss binds))) =
      let !a1 = foldl' (goPat declLoc strict checkPats) a pats
          !a2 = foldl' (\a' (L _ (GRHS _ stmts body)) -> goCmd declLoc strict checkPats (foldl' (goStmt declLoc strict checkPats) a' stmts) body) a1 grhss
       in goLocalBinds declLoc strict checkPats a2 binds
    goCmdStmt !a (L _ s) = case s of
      LastStmt _ body _ _ -> goCmd declLoc strict checkPats a body
      BindStmt _ pat body -> goCmd declLoc strict checkPats (goPat declLoc strict checkPats a pat) body
      BodyStmt _ body _ _ -> goCmd declLoc strict checkPats a body
      LetStmt _ binds -> goLocalBinds declLoc strict checkPats a binds
      RecStmt _ (L _ stmts) _ _ _ _ _ -> foldl' goCmdStmt a stmts
      _ -> a

{-
-- Do not suggest view patterns, they aren't something everyone likes sufficiently
hints gen (Pattern pats (GuardedRhss _ [GuardedRhs _ [Generator _ pat (App _ op (view -> Var_ p))] bod]) bind)
    | Just i <- findIndex (=~= (toNamed p :: Pat_)) pats
    , p `notElem` (vars bod ++ vars bind)
    , vars op `disjoint` decsBind, pvars pats `disjoint` vars op, pvars pat `disjoint` pvars pats
    = [gen "Use view patterns" $
       Pattern (take i pats ++ [PParen an $ PViewPat an op pat] ++ drop (i+1) pats) (UnGuardedRhs an bod) bind]
    where
        decsBind = nub $ concatMap declBind $ childrenBi bind
-}

hints :: (String -> Pattern -> [Refactoring R.SrcSpan] -> Idea) -> Pattern -> [Idea]
hints gen (Pattern l rtype pat (GRHSs _ [L _ (GRHS _ [] bod)] bind))
  | length guards > 2 = [gen "Use guards" (Pattern l rtype pat (GRHSs emptyComments guards bind)) [refactoring]]
  where
    rawGuards :: [(LHsExpr GhcPs, LHsExpr GhcPs)]
    rawGuards = asGuards bod

    mkGuard :: LHsExpr GhcPs -> (LHsExpr GhcPs -> GRHS GhcPs (LHsExpr GhcPs))
    mkGuard a = GRHS noAnn [noLocA $ BodyStmt noExtField a noSyntaxExpr noSyntaxExpr]

    guards :: [LGRHS GhcPs (LHsExpr GhcPs)]
    guards = map (noLocA . uncurry mkGuard) rawGuards

    (lhs, rhs) = unzip rawGuards

    mkTemplate c ps =
      -- Check if the expression has been injected or is natural.
      zipWith checkLoc ps ['1' .. '9']
      where
        checkLoc p@(L l _) v = if locA l == noSrcSpan then Left p else Right (c ++ [v], toSSA p)

    patSubts =
      case pat of
        [p] -> [Left p] -- Substitution doesn't work properly for PatBinds.
                        -- This will probably produce unexpected results if the pattern contains any template variables.
        ps  -> mkTemplate "p100" ps
    guardSubts = mkTemplate "g100" lhs
    exprSubts  = mkTemplate "e100" rhs
    templateGuards = map noLocA (zipWith (mkGuard `on` toString) guardSubts exprSubts)

    toString (Left e) = e
    toString (Right (v, _)) = strToVar v
    toString' (Left e) = e
    toString' (Right (v, _)) = strToPat v

    template = fromMaybe "" $ ideaTo (gen "" (Pattern l rtype (map toString' patSubts) (GRHSs emptyComments templateGuards bind)) [])

    f :: [Either a (String, R.SrcSpan)] -> [(String, R.SrcSpan)]
    f = rights
    refactoring = Replace rtype (toRefactSrcSpan l) (f patSubts ++ f guardSubts ++ f exprSubts) template
hints gen (Pattern l t pats o@(GRHSs _ [L _ (GRHS _ [test] bod)] bind))
  | isGuardVar otherwiseFS test || isGuardVar trueFS test
  = [gen "Redundant guard" (Pattern l t pats o{grhssGRHSs=[noLocA (GRHS noAnn [] bod)]}) [Delete Stmt (toSSA test)]]
hints _ (Pattern l t pats bod@(GRHSs _ _ binds)) | f binds
  = [suggestRemove "Redundant where" whereSpan "where" [ {- TODO refactoring for redundant where -} ]]
  where
    f :: HsLocalBinds GhcPs -> Bool
    f (HsValBinds _ (ValBinds _ l _)) = null l
    f (HsIPBinds _ (IPBinds _ l)) = null l
    f _ = False
    whereSpan = case l of
      UnhelpfulSpan s -> UnhelpfulSpan s
      RealSrcSpan s _ ->
        let end = realSrcSpanEnd s
            start = mkRealSrcLoc (srcSpanFile s) (srcLocLine end) (srcLocCol end - 5)
         in RealSrcSpan (mkRealSrcSpan start end) GHC.Data.Strict.Nothing
hints gen (Pattern l t pats o@(GRHSs _ (unsnoc -> Just (gs, L _ (GRHS _ [test] bod))) binds))
  | isGuardVar trueFS test
  = let otherwise_ = noLocA $ BodyStmt noExtField (strToVar "otherwise") noSyntaxExpr noSyntaxExpr in
      [gen "Use otherwise" (Pattern l t pats o{grhssGRHSs = gs ++ [noLocA (GRHS noAnn [otherwise_] bod)]}) [Replace Expr (toSSA test) [] "otherwise"]]
hints _ _ = []

otherwiseFS, trueFS :: FastString
otherwiseFS = fsLit "otherwise"
trueFS = fsLit "True"

isGuardVar :: FastString -> GuardLStmt GhcPs -> Bool
isGuardVar fs (L _ (BodyStmt _ (L _ (HsVar _ (L _ (Unqual occ)))) _ _)) = occNameFS occ == fs
isGuardVar _ _ = False

asGuards :: LHsExpr GhcPs -> [(LHsExpr GhcPs, LHsExpr GhcPs)]
asGuards (L _ (HsPar _ x)) = asGuards x
asGuards (L _ (HsIf _ a b c)) = (a, b) : asGuards c
asGuards x = [(strToVar "otherwise", x)]

data Pattern = Pattern SrcSpan R.RType [LPat GhcPs] (GRHSs GhcPs (LHsExpr GhcPs))

-- First Bool is if 'Strict' is a language extension. Second Bool is
-- if this pattern in this context is going to be evaluated strictly.
patHint :: Bool -> Bool -> LPat GhcPs -> [Idea]
patHint _ _ o@(L _ (ConPat _ name (PrefixCon _ args)))
  | length args >= 3 && all isPWildcard args =
  let rec_fields = HsRecFields noExtField [] Nothing :: HsRecFields GhcPs (LPat GhcPs)
      new        = noLocA $ ConPat noAnn name (RecCon rec_fields) :: LPat GhcPs
  in
  [suggest "Use record patterns" (reLoc o) (reLoc new) [Replace R.Pattern (toSSA o) [] (unsafePrettyPrint new)]]
patHint _ _ o@(L _ (VarPat _ (L _ name)))
  | occNameFS (rdrNameOcc name) == otherwiseFS =
    [warn "Used otherwise as a pattern" (reLoc o) (noLoc (WildPat noExtField) :: Located (Pat GhcPs)) []]
patHint lang strict o@(L _ (BangPat _ pat@(L _ x)))
  | strict, f x = [warn "Redundant bang pattern" (reLoc o) (noLoc x :: Located (Pat GhcPs)) [r]]
  where
    f :: Pat GhcPs -> Bool
    f (ParPat _ (L _ x)) = f x
    f (AsPat _ _ (L _ x)) = f x
    f LitPat {} = True
    f NPat {} = True
    f ConPat {} = True
    f TuplePat {} = True
    f ListPat {} = True
    f (SigPat _ (L _ p) _) = f p
    f _ = False
    r = Replace R.Pattern (toSSA o) [("x", toSSA pat)] "x"
patHint False _ o@(L _ (LazyPat _ pat@(L _ x)))
  | f x = [warn "Redundant irrefutable pattern" (reLoc o) (noLoc x :: Located (Pat GhcPs)) [r]]
  where
    f :: Pat GhcPs -> Bool
    f (ParPat _ (L _ x)) = f x
    f (AsPat _ _ (L _ x)) = f x
    f WildPat{} = True
    f VarPat{} = True
    f _ = False
    r = Replace R.Pattern (toSSA o) [("x", toSSA pat)] "x"
patHint _ _ o@(L _ (AsPat _ v (L _ (WildPat _)))) =
  [warn "Redundant as-pattern" (reLoc o) (reLoc v) [Replace R.Pattern (toSSA o) [] (rdrNameStr v)]]
patHint _ _ _ = []

expHint :: LHsExpr GhcPs -> [Idea]
 -- Note the 'FromSource' in these equations (don't warn on generated match groups).
expHint o@(L _ (HsCase _ _ (MG FromSource (L _ [L _ (Match _ CaseAlt (L _ [L _ (WildPat _)]) (GRHSs _ [L _ (GRHS _ [] e)] (EmptyLocalBinds _))) ])))) =
  [suggest "Redundant case" (reLoc o) (reLoc e) [r]]
  where
    r = Replace Expr (toSSA o) [("x", toSSA e)] "x"
expHint o@(L _ (HsCase _ (L _ (HsVar _ (L _ x))) (MG FromSource (L _ [L _ (Match _ CaseAlt (L _ [L _ (VarPat _ (L _ y))]) (GRHSs _ [L _ (GRHS _ [] e)] (EmptyLocalBinds _))) ]))))
  | occNameStr x == occNameStr y =
      [suggest "Redundant case" (reLoc o) (reLoc e) [r]]
  where
    r = Replace Expr (toSSA o) [("x", toSSA e)] "x"
expHint _ = []
