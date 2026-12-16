{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns, ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
{-

Raise an error if you are bracketing an atom, or are enclosed by a
list bracket.

<TEST>
-- expression bracket reduction
yes = (f x) x -- @Suggestion f x x
no = f (x x)
yes = (foo) -- foo
yes = (foo bar) -- @Suggestion foo bar
yes = foo (bar) -- @Warning bar
yes = foo ((x x)) -- @Suggestion (x x)
yes = (f x) ||| y -- @Suggestion f x ||| y
yes = if (f x) then y else z -- @Suggestion if f x then y else z
yes = if x then (f y) else z -- @Suggestion if x then f y else z
yes = (a foo) :: Int -- @Suggestion a foo :: Int
yes = [(foo bar)] -- @Suggestion [foo bar]
yes = foo ((x y), z) -- @Suggestion (x y, z)
yes = C { f = (e h) } -- @Suggestion C {f = e h}
yes = \ x -> (x && x) -- @Suggestion \x -> x && x
no = \(x -> y) -> z
yes = (`foo` (bar baz)) -- @Suggestion (`foo` bar baz)
yes = f ((x)) -- @Warning x
main = do f; (print x) -- @Suggestion do f print x
yes = f (x) y -- @Warning x
no = f (+x) y
no = f ($ x) y
no = ($ x)
yes = (($ x))  -- @Warning ($ x)
no = ($ 1)
yes = (($ 1)) -- @Warning ($ 1)
no = (+5)
yes = ((+5)) -- @Warning (+5)
issue909 = case 0 of { _ | n <- (0 :: Int) -> n }
issue909 = foo (\((x :: z) -> y) -> 9 + x * 7)
issue909 = foo (\((x : z) -> y) -> 9 + x * 7) -- \(x : z -> y) -> 9 + x * 7
issue909 = let ((x:: y) -> z) = q in q
issue909 = do {((x :: y) -> z) <- e; return 1}
issue970 = (f x +) (g x) -- f x + (g x)
issue969 = (Just \x -> x || x) *> Just True
issue1179 = do(this is a test) -- do this is a test
issue1212 = $(Git.hash)

-- no record dot syntax
referenceDesignator = ReferenceDesignator (p.placementReferenceDesignator)

-- record dot syntax
{-# LANGUAGE OverloadedRecordDot #-} \
referenceDesignator = ReferenceDesignator (p.placementReferenceDesignator) -- p.placementReferenceDesignator @NoRefactor: refactor requires GHC >= 9.2.1

-- type bracket reduction
foo :: (Int -> Int) -> Int
foo :: (Maybe Int) -> a -- @Suggestion Maybe Int -> a
instance Named (DeclHead S)
data Foo = Foo {foo :: (Maybe Foo)} -- @Suggestion foo :: Maybe Foo

-- pattern bracket reduction
foo (x:xs) = 1
foo (True) = 1 -- @Warning True
foo ((True)) = 1 -- @Warning True
f x = case x of (Nothing) -> 1; _ -> 2 -- Nothing

-- dollar reduction tests
no = groupFsts . sortFst $ mr
yes = split "to" $ names -- split "to" names
yes = white $ keysymbol -- white keysymbol
yes = operator foo $ operator -- operator foo operator
no = operator foo $ operator bar
yes = return $ Record{a=b}
no = f $ [1,2..5] -- f [1,2..5]

-- $/bracket rotation tests
yes = (b $ c d) ++ e -- b (c d) ++ e
yes = (a b $ c d) ++ e -- a b (c d) ++ e
no = (f . g $ a) ++ e
no = quickCheck ((\h -> cySucc h == succ h) :: Hygiene -> Bool)
foo = (case x of y -> z; q -> w) :: Int

-- backup fixity resolution
main = do a += b . c; return $ a . b

-- <$> bracket tests
yes = (foo . bar x) <$> baz q -- foo . bar x <$> baz q
no = foo . bar x <$> baz q

-- annotations
main = 1; {-# ANN module ("HLint: ignore Use camelCase" :: String) #-}
main = 1; {-# ANN module (1 + (2)) #-} -- 2

-- special case from esqueleto, see #224
main = operate <$> (select $ from $ \user -> return $ user ^. UserEmail)
-- unknown fixity, see #426
bad x = x . (x +? x . x)
-- special case people don't like to warn on
special = foo $ f{x=1}
special = foo $ Rec{x=1}
special = foo (f{x=1})
loadCradleOnlyonce = skipManyTill anyMessage (message @PublishDiagnosticsNotification)
-- These used to require a bracket
$(pure [])
$(x)
-- People aren't a fan of the record constructors being secretly atomic
function (Ctor (Rec { field })) = Ctor (Rec {field = 1})

-- type splices are a bit special
no = f @($x)

-- template haskell is harder
issue1292 = [e| handleForeignCatch $ \ $(varP pylonExPtrVarName) -> $(quoteExp C.block modifiedStr) |]

-- no warnings for single-argument constraint contexts
foo :: (A) => ()
bar :: (A a) => ()
foo' :: ((A) => ()) -> ()
bar' :: ((A a) => ()) -> ()
data Dict c where Dict :: (c) => Dict c
data Dict' c a where Dict' :: (c a) => Dict' c a

-- issue1501: Redundant bracket hint resulted in a parse error
x = f $ \(Proxy @a) -> True
</TEST>
-}


module Hint.Bracket(bracketHint, bracketExpr, bracketExprParCheck, dollarOne, bracketDeclNonExpr, isAnnOrSpliceDecl) where

import Data.List qualified as List
import Hint.Type(DeclHint,Idea(..),rawIdea,warn,suggest,Severity(..),toRefactSrcSpan,toSSA)
import GHC.Util.Traverse
import Refact.Types

import GHC.Data.FastString (FastString, fsLit)
import GHC.Hs
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader (RdrName(..))
import GHC.Utils.Outputable
import GHC.Types.SrcLoc
import GHC.Util
import Language.Haskell.GhclibParserEx.GHC.Hs.Expr
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable

bracketHint :: DeclHint
bracketHint _ _ x =
  revFast $
    let !acc1 = List.foldl' (flip (bracketExpr True)) [] (topExprs x)
     in bracketDeclNonExpr x acc1
   where
     revFast [] = []
     revFast [a] = [a]
     revFast xs = reverse xs

     -- Brackets at the roots of annotations and splices are fine, so we strip them.
     stripTopPar (L _ (HsPar _ e)) = e
     stripTopPar e = e

     topExprs (L _ (AnnD _ (HsAnnotation _ _ e))) = [stripTopPar e]
     topExprs (L _ (SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) _))) = [stripTopPar e]
     topExprs d = declTopExprs d

isAnnOrSpliceDecl :: LHsDecl GhcPs -> Bool
isAnnOrSpliceDecl (L _ AnnD{}) = True
isAnnOrSpliceDecl (L _ SpliceD{}) = True
isAnnOrSpliceDecl _ = False
{-# INLINE isAnnOrSpliceDecl #-}

bracketDeclNonExpr :: LHsDecl GhcPs -> [Idea] -> [Idea]
bracketDeclNonExpr x !acc0 =
  let !acc1 = List.foldl' (flip (bracketType False)) acc0 (topTypes x)
      !acc2 = List.foldl' (flip (bracketPat False)) acc1 (declTopPats x)
   in List.foldl' (\acc fld -> List.foldl' (flip (:)) acc (fieldDecl fld)) acc2 (declConDeclFields x)
  where
     -- Remove single-atom contexts like @(c) => ...@ from declaration contexts
     -- before extracting top-level types (without touching expressions/patterns).
     topTypes (L loc (TyClD ext d)) = declTopTypes (L loc (TyClD ext (stripTyClCtx d)))
     topTypes (L loc (InstD ext d)) = declTopTypes (L loc (InstD ext (stripInstCtx d)))
     topTypes d = declTopTypes d

     stripCtx (L l [ty]) | isAtom ty = L l []
     stripCtx c = c

     stripTyClCtx d@ClassDecl{tcdCtxt = Just c} = d{tcdCtxt = Just (stripCtx c)}
     stripTyClCtx d@DataDecl{tcdDataDefn = defn} = d{tcdDataDefn = stripDataDefnCtx defn}
     stripTyClCtx d = d

     stripInstCtx (DataFamInstD ext (DataFamInstDecl eqn@FamEqn{feqn_rhs = defn})) =
       DataFamInstD ext (DataFamInstDecl eqn{feqn_rhs = stripDataDefnCtx defn})
     stripInstCtx (ClsInstD ext ci@ClsInstDecl{cid_datafam_insts = dfis}) =
       ClsInstD ext ci{cid_datafam_insts = map (\(L l (DataFamInstDecl eqn@FamEqn{feqn_rhs = defn})) -> L l (DataFamInstDecl eqn{feqn_rhs = stripDataDefnCtx defn})) dfis}
     stripInstCtx d = d

     stripDataDefnCtx defn@HsDataDefn{dd_ctxt = mc, dd_cons = cons} =
       defn{dd_ctxt = fmap stripCtx mc, dd_cons = stripCons cons}

     stripCons (NewTypeCon c) = NewTypeCon (stripCon c)
     stripCons (DataTypeCons td cs) = DataTypeCons td (map stripCon cs)

     stripCon (L l c@ConDeclGADT{con_mb_cxt = Just ctx}) = L l c{con_mb_cxt = Just (stripCtx ctx)}
     stripCon (L l c@ConDeclH98{con_mb_cxt = Just ctx}) = L l c{con_mb_cxt = Just (stripCtx ctx)}
     stripCon c = c

-- | Check whether a parenthesized expression @v@ (with @hasParent@, child
--   index @i@, parent @o@) triggers a redundant-bracket hint. Returns
--   @Just (depth, idea)@ where @depth >= 1@ is the number of enclosing
--   'HsPar' layers stripped by 'remParens'', so a fused walker knows how many
--   nested 'HsPar' nodes to skip checking for redundant brackets.
bracketExprParCheck :: Bool -> Bool -> Int -> LHsExpr GhcPs -> LHsExpr GhcPs -> Maybe (Int, Idea)
bracketExprParCheck root hasParent i o v = case stripPars 0 v of
  (0, _) -> Nothing
  (depth, x)
    | not hasParent
    , root || isAtom x
    , not (isPartialAtom Nothing x) ->
        Just (depth, (if isAtom x then bracketError else bracketWarning) msg v x)
    | hasParent
    , isAtom x
    , not (isPartialAtom (Just o) x) ->
        Just (depth, bracketError msg v x)
    | hasParent
    , not (needBracket i o x)
    , not (isPartialAtom (Just o) x)
    , not (exprHasSplicePat o) ->
        let typ = findType v
            r = Replace typ (toSSA v) [("x", toSSA x)] "x"
         in Just (depth, rawIdea Suggestion msg (getLocA v) (prettyExpr o) (Just (prettyExpr (replaceNthExpr i x o))) [] [r])
    | otherwise -> Nothing
  where
    msg = "Redundant bracket"
    stripPars !d e = case remParen e of
      Just e' -> stripPars (d + 1) e'
      Nothing -> (d, e)

-- | Strict single-pass expression bracket + dollar checker.
bracketExpr :: Bool -> LHsExpr GhcPs -> [Idea] -> [Idea]
bracketExpr root e0 !acc0 = f False 0 e0 e0 acc0
  where
    msg = "Redundant bracket"

    f :: Bool -> Int -> LHsExpr GhcPs -> LHsExpr GhcPs -> [Idea] -> [Idea]
    f False _ _ o@(remParens' -> Just x) !acc
      | root || isAtom x
      , not (isPartialAtom Nothing x)
      = let !acc1 = (if isAtom x then bracketError else bracketWarning) msg o x : acc
         in g x acc1
    f True _ p o@(remParens' -> Just x) !acc
      | isAtom x
      , not (isPartialAtom (Just p) x)
      = let !acc1 = bracketError msg o x : acc
         in g x acc1
    f True i o v@(remParens' -> Just x) !acc
      | not (needBracket i o x)
      , not (isPartialAtom (Just o) x)
      , not (exprHasSplicePat o)
      = let typ = findType v
            r = Replace typ (toSSA v) [("x", toSSA x)] "x"
            !acc1 = rawIdea Suggestion msg (getLocA v) (prettyExpr o) (Just (prettyExpr (replaceNthExpr i x o))) [] [r] : acc
         in g x acc1
    f _ _ _ x !acc = g x acc

    g :: LHsExpr GhcPs -> [Idea] -> [Idea]
    g o !acc =
      let !acc1 = dollarOne o acc
       in snd $ foldlExprChildren (\(!i, !a) c -> (i + 1, f True i o c a)) (0 :: Int, acc1) o

-- | Strict single-pass type bracket checker (handles single-atom HsQualTy contexts inline).
bracketType :: Bool -> LHsType GhcPs -> [Idea] -> [Idea]
bracketType root t0 !acc0 = f False 0 t0 t0 acc0
  where
    msg = "Redundant bracket"

    f :: Bool -> Int -> LHsType GhcPs -> LHsType GhcPs -> [Idea] -> [Idea]
    f False _ _ o@(remParens' -> Just x) !acc
      | root || isAtom x
      = let !acc1 = (if isAtom x then bracketError else bracketWarning) msg o x : acc
         in g x acc1
    f True _ _ o@(remParens' -> Just x) !acc
      | isAtom x
      = let !acc1 = bracketError msg o x : acc
         in g x acc1
    f True i o v@(remParens' -> Just x) !acc
      | not (needBracket i o x)
      , not (typeHasSplicePat o)
      = let typ = findType v
            r = Replace typ (toSSA v) [("x", toSSA x)] "x"
            !acc1 = rawIdea Suggestion msg (getLocA v) (unsafePrettyPrint o) (Just (unsafePrettyPrint (replaceNthType i x o))) [] [r] : acc
         in g x acc1
    f _ _ _ x !acc = g x acc

    g :: LHsType GhcPs -> [Idea] -> [Idea]
    g (L loc (HsQualTy ext (L lc [c]) body)) !acc
      | isAtom c =
          let o' = L loc (HsQualTy ext (L lc []) body)
           in f True 0 o' body acc
    g o !acc =
      snd $ foldlTypeChildren (\(!i, !a) c -> (i + 1, f True i o c a)) (0 :: Int, acc) o

-- | Strict single-pass pattern bracket checker.
bracketPat :: Bool -> LPat GhcPs -> [Idea] -> [Idea]
bracketPat root p0 !acc0 = f False 0 p0 p0 acc0
  where
    msg = "Redundant bracket"

    f :: Bool -> Int -> LPat GhcPs -> LPat GhcPs -> [Idea] -> [Idea]
    f False _ _ o@(remParens' -> Just x) !acc
      | root || isAtom x
      = let !acc1 = (if isAtom x then bracketError else bracketWarning) msg o x : acc
         in g x acc1
    f True _ _ o@(remParens' -> Just x) !acc
      | isAtom x
      = let !acc1 = bracketError msg o x : acc
         in g x acc1
    f True i o v@(remParens' -> Just x) !acc
      | not (needBracket i o x)
      , not (patHasSplicePat o)
      = let typ = findType v
            r = Replace typ (toSSA v) [("x", toSSA x)] "x"
            !acc1 = rawIdea Suggestion msg (getLocA v) (unsafePrettyPrint o) (Just (unsafePrettyPrint (replaceNthPat i x o))) [] [r] : acc
         in g x acc1
    f _ _ _ x !acc = g x acc

    g :: LPat GhcPs -> [Idea] -> [Idea]
    g o !acc =
      snd $ foldlPatChildren (\(!i, !a) c -> (i + 1, f True i o c a)) (0 :: Int, acc) o

-- If we find ourselves in the context of a section and we want to
-- issue a warning that a child therein has unnecessary brackets,
-- we'd rather report 'Found : (`Foo` (Bar Baz))' rather than 'Found :
-- `Foo` (Bar Baz)'. If left to 'unsafePrettyPrint' we'd get the
-- latter (in contrast to the HSE pretty printer). This patches things
-- up.
prettyExpr :: LHsExpr GhcPs -> String
prettyExpr s@(L _ SectionL{}) = unsafePrettyPrint (nlHsPar s :: LHsExpr GhcPs)
prettyExpr s@(L _ SectionR{}) = unsafePrettyPrint (nlHsPar s :: LHsExpr GhcPs)
prettyExpr x = unsafePrettyPrint x

-- 'Just _' if at least one set of parens were removed. 'Nothing' if
-- zero parens were removed.
remParens' :: Brackets (LocatedA a) => LocatedA a -> Maybe (LocatedA a)
remParens' = fmap go . remParen
  where
    go e = maybe e go (remParen e)

-- note(sf, 2022-06-02): i've completely bluffed my way through this.
-- see
-- https://gitlab.haskell.org/ghc/ghc/-/commit/7975202ba9010c581918413808ee06fbab9ac85f
-- for where splice expressions were refactored.
isPartialAtom :: Maybe (LHsExpr GhcPs) -> LHsExpr GhcPs -> Bool
-- Might be '$x', which was really '$ x', but TH enabled misparsed it.
isPartialAtom _ (L _ (HsUntypedSplice _ HsUntypedSpliceExpr{})) = True
-- Might be '$(x)' where the brackets are required in GHC 8.10 and below
isPartialAtom (Just (L _ HsUntypedSplice{})) _ = True
isPartialAtom _ x = isRecConstr x || isRecUpdate x

bracketWarning msg o x =
  suggest msg (reLoc o) (reLoc x) [Replace (findType x) (toSSA o) [("x", toSSA x)] "x"]

bracketError :: (Outputable a, Outputable b, Brackets (LocatedA b)) => String -> LocatedA a -> LocatedA b -> Idea
bracketError msg o x =
  warn msg (reLoc o) (reLoc x) [Replace (findType x) (toSSA o) [("x", toSSA x)] "x"]

fieldDecl ::  LConDeclField GhcPs -> [Idea]
fieldDecl o@(L loc f@ConDeclField{cd_fld_type=v@(L l (HsParTy _ c))}) =
   let r = L loc (f{cd_fld_type=c}) :: LConDeclField GhcPs in
   [rawIdea Suggestion "Redundant bracket" (locA l)
    (showSDocUnsafe $ ppr_fld o) -- Note this custom printer!
    (Just (showSDocUnsafe $ ppr_fld r))
    []
    [Replace Type (toSSA v) [("x", toSSA c)] "x"]]
   where
     -- If we call 'unsafePrettyPrint' on a field decl, we won't like
     -- the output (e.g. "[foo, bar] :: T"). Here we use a custom
     -- printer to work around (snarfed from Hs.Types.pprConDeclFields)
     ppr_fld (L _ ConDeclField { cd_fld_names = ns, cd_fld_type = ty, cd_fld_doc = doc })
       = pprMaybeWithDoc doc (ppr_names ns <+> dcolon <+> ppr ty)
     ppr_fld (L _ (XConDeclField x)) = ppr x

     ppr_names [n] = ppr n
     ppr_names ns = sep (punctuate comma (map ppr ns))
fieldDecl _ = []

fmapOpFS :: FastString
fmapOpFS = fsLit "<$>"

isFmapOp :: LHsExpr GhcPs -> Bool
isFmapOp (L _ (HsVar _ (L _ (Unqual occ)))) = occNameFS occ == fmapOpFS
isFmapOp _ = False
{-# INLINE isFmapOp #-}

-- This function relies heavily on fixities having been applied to the
-- raw parse tree.
dollarOne :: LHsExpr GhcPs -> [Idea] -> [Idea]
dollarOne x !acc = case x of
  L l (OpApp _ a d b) ->
    let !acc1 =
          if isDol d
            then
              let y = noLocA (HsApp noExtField a b) :: LHsExpr GhcPs
               in if not (needBracket 0 y a) && not (needBracket 1 y b) && not (isPartialAtom (Just x) b)
                    then
                      let r = Replace Expr (toSSA x) [("a", toSSA a), ("b", toSSA b)] "a b"
                       in (suggest "Redundant $" (reLoc x) (reLoc y) [r]){ideaSpan = locA (getLoc d)} : acc
                    else acc
            else acc
        !acc2 = checkMovePar (L l . OpApp noExtField a d) b acc1
        !acc3 = checkMovePar (\lhs -> L l (OpApp noExtField lhs d b)) a acc2
     in case a of
          L locPar (HsPar _ o1@(L locNoPar (OpApp _ _ (isDot -> True) _)))
            | isFmapOp d ->
                let y = noLocA (OpApp noExtField o1 d b) :: LHsExpr GhcPs
                    r = Replace Expr (toRefactSrcSpan (locA locPar)) [("a", toRefactSrcSpan (locA locNoPar))] "a"
                 in (suggest "Redundant bracket" (reLoc x) (reLoc y) [r]){ideaSpan = locA locPar} : acc3
          _ -> acc3
  L _ (HsApp _ (L _ (HsPar _ (L _ (SectionL _ a b)))) c) ->
    let y = noLocA $ OpApp noExtField a b c :: LHsExpr GhcPs
        r = Replace Expr (toSSA x) [("x", toSSA a), ("op", toSSA b), ("y", toSSA c)] "x op y"
     in suggest "Redundant section" (reLoc x) (reLoc y) [r] : acc
  _ -> acc
  where
    checkMovePar t e@(L _ (HsPar _ (L _ (OpApp _ a1 op1 a2)))) !a
      | isDol op1
      , isVar a1 || isApp a1 || isPar a1
      , not (isAtom a2)
      , varToStr a1 /= "select" -- special case for esqueleto, see #224
      = let y = noLocA $ HsApp noExtField a1 (nlHsPar a2)
            r = Replace Expr (toSSA e) [("a", toSSA a1), ("b", toSSA a2)] "a (b)"
         in suggest "Move brackets to avoid $" (reLoc x) (reLoc (t y)) [r] : a
    checkMovePar _ _ !a = a
    {-# INLINE checkMovePar #-}
