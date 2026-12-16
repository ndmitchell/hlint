{-# LANGUAGE PatternGuards, ViewPatterns, FlexibleContexts, ScopedTypeVariables, TupleSections #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveFunctor #-}
{-# LANGUAGE DataKinds, GADTs, ExistentialQuantification, ImportQualifiedPost #-}

module GHC.Util.Unify(
    Subst(..), fromSubst,
    validSubst, removeParens, substitute,
    unifyExp
    ) where

import Control.Applicative
import Control.Monad
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BSU
import Data.Generics.Uniplate.DataOnly
import Data.Char
import Data.Data
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List.Extra
import Data.Word (Word64)
import GHC.Fingerprint (Fingerprint(..))
import Type.Reflection qualified as R
import Type.Reflection.Unsafe qualified as RU
import Unsafe.Coerce

import GHC.Hs
import GHC.Types.SrcLoc
import GHC.Utils.Outputable hiding ((<>))
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader

import Language.Haskell.GhclibParserEx.GHC.Hs.Pat
import Language.Haskell.GhclibParserEx.GHC.Hs.Expr
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader
import GHC.Util.HsExpr
import GHC.Util.View
import Data.Maybe
import GHC.Data.FastString

isUnifyVar :: String -> Bool
isUnifyVar [x] = x == '?' || isAlpha x
isUnifyVar [] = False
isUnifyVar xs = all (== '?') xs

isUnifyVarFS :: FastString -> Bool
isUnifyVarFS fs =
  let bs = bytesFS fs
      n = BS.length bs
   in if n == 1
        then
          let b = BSU.unsafeIndex bs 0
           in b == 63 || (b >= 97 && b <= 122) || (b >= 65 && b <= 90) || (b >= 0x80 && isUnifyVar (unpackFS fs))
        else n > 1 && BS.all (== 63) bs
{-# INLINE isUnifyVarFS #-}

isUnifyRdr :: LocatedN RdrName -> Bool
isUnifyRdr (L _ (Unqual occ)) = isUnifyVarFS (occNameFS occ)
isUnifyRdr _ = False
{-# INLINE isUnifyRdr #-}

---------------------------------------------------------------------
-- SUBSTITUTION DATA TYPE

-- A list of substitutions. A key may be duplicated, you need to call
--  'check' to ensure the substitution is valid.
newtype Subst a = Subst [(String, a)]
    deriving (Semigroup, Monoid, Functor)

-- Unpack the substitution.
fromSubst :: Subst a -> [(String, a)]
fromSubst (Subst xs) = xs

instance Outputable a => Show (Subst a) where
    show (Subst xs) = unlines [a ++ " = " ++ unsafePrettyPrint b | (a,b) <- xs]

-- Check the unification is valid and simplify it.
validSubst :: (a -> a -> Bool) -> Subst a -> Maybe (Subst a)
validSubst eq = fmap Subst . mapM f . groupSort . fromSubst
    where f (x, y : ys) | all (eq y) ys = Just (x, y)
          f _ = Nothing

-- Remove unnecessary brackets from a Subst. The first argument is a list of unification variables
-- for which brackets should be removed from their substitutions.
removeParens :: [String] -> Subst (LHsExpr GhcPs) -> Subst (LHsExpr GhcPs)
removeParens noParens (Subst xs) = Subst $
  map (\(x, y) -> if x `elem` noParens then (x, fromParen y) else (x, y)) xs

-- Perform a substitution.
-- Returns (suggested replacement, (refactor template, no bracket vars)). It adds/removes brackets
-- for both the suggested replacement and the refactor template appropriately. The "no bracket vars"
-- is a list of substitution variables which, when expanded, should have the brackets stripped.
--
-- Examples:
--   (traverse foo (bar baz), (traverse f (x), []))
--   (zipWith foo bar baz, (f a b, [f]))
substitute :: Subst (LHsExpr GhcPs) -> LHsExpr GhcPs -> (LHsExpr GhcPs, (LHsExpr GhcPs, [String]))
substitute (Subst bind) = transformBracketOld exp . transformBi pat . transformBi typ
  where
    exp :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs)
    -- Variables.
    exp (L _ (HsVar _ x)) = lookup (rdrNameStr x) bind
    -- Operator applications.
    exp (L loc (OpApp _ lhs (L _ (HsVar _ x)) rhs))
      | Just y <- lookup (rdrNameStr x) bind = Just (L loc (OpApp noExtField lhs y rhs))
    -- Left sections.
    exp (L loc (SectionL _ exp (L _ (HsVar _ x))))
      | Just y <- lookup (rdrNameStr x) bind = Just (L loc (SectionL noExtField exp y))
    -- Right sections.
    exp (L loc (SectionR _ (L _ (HsVar _ x)) exp))
      | Just y <- lookup (rdrNameStr x) bind = Just (L loc (SectionR noExtField y exp))
    exp _ = Nothing

    pat :: LPat GhcPs -> LPat GhcPs
    -- Pattern variables.
    pat (L _ (VarPat _ x))
      | Just y@(L _ HsVar{}) <- lookup (rdrNameStr x) bind = strToPat $ varToStr y
    pat x = x :: LPat GhcPs

    typ :: LHsType GhcPs -> LHsType GhcPs
    -- Type variables.
    typ (L _ (HsTyVar _ _ x))
      | Just (L _ (HsAppType _ _ (HsWC _ y))) <- lookup (rdrNameStr x) bind = y
    typ x = x :: LHsType GhcPs


---------------------------------------------------------------------
-- UNIFICATION

type NameMatch = LocatedN RdrName -> LocatedN RdrName -> Bool

-- | Unification, obeys the property that if @unify a b = s@, then
-- @substitute s a = b@.
--
-- The type of the values is compared with each special type by its
-- fingerprint. A cast of the pair @(x, y)@ would build the 'TypeRep' of the
-- pair type, and hash it, for every field of every candidate.
unify' :: forall a . Data a => NameMatch -> Bool -> a -> a -> Maybe (Subst (LHsExpr GhcPs))
unify' nm root x y
    | Just R.HRefl <- R.eqTypeRep rep (R.typeRep :: R.TypeRep (LHsExpr GhcPs)) = unifyExp' nm root x y
    | Just R.HRefl <- R.eqTypeRep rep (R.typeRep :: R.TypeRep (LPat GhcPs)) = unifyPat' nm x y
    | Just R.HRefl <- R.eqTypeRep rep (R.typeRep :: R.TypeRep (LHsType GhcPs)) = unifyType' nm x y
    | Just R.HRefl <- R.eqTypeRep rep (R.typeRep :: R.TypeRep FastString) = if x == y then Just mempty else Nothing
    | isLayoutType rep = Just mempty
    | otherwise = unifyDef' nm x y
    where
        rep = R.typeRep :: R.TypeRep a

isLayoutType :: R.TypeRep a -> Bool
isLayoutType rep =
    let Fingerprint hi lo = RU.typeRepFingerprint rep
     in IntMap.lookup (fromIntegral lo) layoutFingerprints == Just hi
{-# INLINE isLayoutType #-}

-- | Annotations, tokens and locations, which never affect whether two pieces
-- of syntax unify, keyed by TypeRep fingerprint for O(1) lookup.
layoutFingerprints :: IntMap Word64
layoutFingerprints = IntMap.fromList
    [ let Fingerprint hi lo = RU.typeRepFingerprint r in (fromIntegral lo, hi)
    | R.SomeTypeRep r <-
        [ R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn EpaLocation))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnContext))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnExplicitSum))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnFieldLabel))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn (AnnList [EpToken ","])))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnListItem))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnParen))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnPragma))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnProjection))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnsIf))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnSig))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn AnnsModule))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn EpAnnHsCase))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn EpAnnImportDecl))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn EpAnnSumPat))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn EpAnnUnboundVar))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn GrhsAnn))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn HsRuleAnn))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn NameAnn))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpAnn NoEpAnns))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "let"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "in"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "@"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "("))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken ")"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "type"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "%"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "%1"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpToken "⊸"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep (EpUniToken "->" "→"))
        , R.SomeTypeRep (R.typeRep :: R.TypeRep TokenLocation)
        , R.SomeTypeRep (R.typeRep :: R.TypeRep SrcSpan)
        ]
    ]

-- | Unify two values with the same constructor, field by field, stopping at
-- the first field that does not unify.
unifyDef' :: Data a => NameMatch -> a -> a -> Maybe (Subst (LHsExpr GhcPs))
unifyDef' nm x y
    | toConstr x /= toConstr y = Nothing
    | otherwise = fmap snd $ unFields $ gfoldl step (const $ Fields $ Just (gmapQ Field y, mempty)) x
    where
        step :: Data d => Fields (d -> b) -> d -> Fields b
        step (Fields acc) field = Fields $ do
            (Field other : rest, subst) <- acc
            -- unsafeCoerce is safe because the same constructor has fields of
            -- the same types in the same order.
            s <- unify' nm False field (unsafeCoerce other)
            pure (rest, subst <> s)

-- | A field of the code, of any type.
data Field = forall d . Data d => Field d

-- | The code's fields still to unify, and the substitution so far.
newtype Fields a = Fields {unFields :: Maybe ([Field], Subst (LHsExpr GhcPs))}

unifyComposed' :: NameMatch
               -> LHsExpr GhcPs
               -> LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs
               -> Maybe (Subst (LHsExpr GhcPs), Maybe (LHsExpr GhcPs))
unifyComposed' nm x1 y11 dot y12 =
  ((, Just y11) <$> unifyExp' nm False x1 y12)
    <|> case y12 of
          (L _ (OpApp _ y121 dot' y122)) | isDot dot' ->
            unifyComposed' nm x1 (noLocA (OpApp noExtField y11 dot y121)) dot' y122
          _ -> Nothing

-- unifyExp handles the cases where both x and y are HsApp, or y is OpApp. Otherwise,
-- delegate to unifyExp'. These are the cases where we potentially need to call
-- unifyComposed' to handle left composition.
--
-- y is allowed to partially match x (the lhs of the hint), if y is a function application where
-- the function is a composition of functions. In this case the second component of the result is
-- the unmatched part of y, which will be attached to the rhs of the hint after substitution.
--
-- Example:
--   x = head (drop n x)
--   y = foo . bar . baz . head $ drop 2 xs
--   result = (Subst [(n, 2), (x, xs)], Just (foo . bar . baz))
unifyExp :: NameMatch -> Bool -> LHsExpr GhcPs -> LHsExpr GhcPs -> Maybe (Subst (LHsExpr GhcPs), Maybe (LHsExpr GhcPs))
-- Match wildcard operators.
unifyExp nm root (L _ (OpApp _ lhs1 (L _ (HsVar _ op1)) rhs1))
                 (L _ (OpApp _ lhs2 (L _ (HsVar _ op2)) rhs2))
    | isUnifyRdr op1 =
        (, Nothing) . (Subst [(rdrNameStr op1, strToVar (rdrNameStr op2))] <>) <$>
        liftA2 (<>) (unifyExp' nm False lhs1 lhs2) (unifyExp' nm False rhs1 rhs2)

-- Options: match directly, and expand through '.'
unifyExp nm root x@(L _ (HsApp _ x1 x2)) (L _ (HsApp _ y1 y2)) =
    ((, Nothing) <$> liftA2 (<>) (unifyExp' nm False x1 y1) (unifyExp' nm False x2 y2)) <|> unifyComposed
  where
    -- Unify a function application where the function is a composition of functions.
    unifyComposed
      | (L _ (OpApp _ y11 dot y12)) <- fromParen y1, isDot dot =
          if not root then
              -- Attempt #1: rewrite '(fun1 . fun2) arg' as 'fun1 (fun2 arg)', and unify it with 'x'.
              -- The guard ensures that you don't get duplicate matches because the matching engine
              -- auto-generates hints in dot-form.
              (, Nothing) <$> unifyExp' nm root x (noLocA (HsApp noExtField y11 (noLocA (HsApp noExtField y12 y2))))
          else do
              -- Attempt #2: rewrite '(fun1 . fun2 ... funn) arg' as 'fun1 $ (fun2 ... funn) arg',
              -- 'fun1 . fun2 $ (fun3 ... funn) arg', 'fun1 . fun2 . fun3 $ (fun4 ... funn) arg',
              -- and so on, unify the rhs of '$' with 'x', and store the lhs of '$' into 'extra'.
              -- You can only add to extra if you are at the root (otherwise 'extra' has nowhere to go).
              rhs <- unifyExp' nm False x2 y2
              (lhs, extra) <- unifyComposed' nm x1 y11 dot y12
              pure (lhs <> rhs, extra)
      | otherwise = Nothing

-- Options: match directly, then expand through '$', then desugar infix.
unifyExp nm root x (L _ (OpApp _ lhs2 op2@(L _ (HsVar _ op2')) rhs2))
    | (L _ (OpApp _ lhs1 op1@(L _ (HsVar _ op1')) rhs1)) <- x =
        guard (nm op1' op2') >> (, Nothing) <$> liftA2 (<>) (unifyExp' nm False lhs1 lhs2) (unifyExp' nm False rhs1 rhs2)
    | isDol op2 = unifyExp nm root x $ noLocA (HsApp noExtField lhs2 rhs2)
    | isAmp op2 = unifyExp nm root x $ noLocA (HsApp noExtField rhs2 lhs2)
    -- Fast rejection before allocating desugared HsApp nodes: desugaring produces
    -- ((op2 lhs2) rhs2), which can only match a 2-arg app whose head unifies with op2
    -- (or a single unify var / 1-arg app whose function is a unify var).
    | L _ (HsApp _ (L _ (HsVar _ f1)) _) <- x, not (isUnifyRdr f1) = Nothing
    | L _ (HsApp _ (L _ (HsApp _ (L _ (HsVar _ f1)) _)) _) <- x, not (isUnifyRdr f1), not (nm f1 op2') = Nothing
    | otherwise  = unifyExp nm root x $ noLocA (HsApp noExtField (noLocA (HsApp noExtField op2 (addPar lhs2))) (addPar rhs2))
        where
          -- add parens around when desugaring the expression, if necessary
          addPar :: LHsExpr GhcPs -> LHsExpr GhcPs
          addPar x = if isAtom x then x else addParen x

unifyExp nm root x y = (, Nothing) <$> unifyExp' nm root x y

ampFS :: FastString
ampFS = fsLit "&"

isAmp :: LHsExpr GhcPs -> Bool
isAmp (L _ (HsVar _ (L _ (Unqual occ)))) = occNameFS occ == ampFS
isAmp _ = False
{-# INLINE isAmp #-}

-- | If we "throw away" the extra than we have no where to put it, and the substitution is wrong
noExtra :: Maybe (Subst (LHsExpr GhcPs), Maybe (LHsExpr GhcPs)) -> Maybe (Subst (LHsExpr GhcPs))
noExtra (Just (x, Nothing)) = Just x
noExtra _ = Nothing

unifyList :: (a -> a -> Maybe (Subst (LHsExpr GhcPs))) -> [a] -> [a] -> Maybe (Subst (LHsExpr GhcPs))
unifyList _ [] [] = Just mempty
unifyList f (a : as) (b : bs) = liftA2 (<>) (f a b) (unifyList f as bs)
unifyList _ _ _ = Nothing
{-# INLINE unifyList #-}

-- App/InfixApp are analysed specially for performance reasons. If
-- 'root = True', this is the outside of the expr. Do not expand out a
-- dot at the root, since otherwise you get two matches because of
-- 'readRule' (Bug #570).
unifyExp' :: NameMatch -> Bool -> LHsExpr GhcPs -> LHsExpr GhcPs -> Maybe (Subst (LHsExpr GhcPs))
-- Don't substitute for type apps, since no one writes rules imagining
-- they exist.
unifyExp' nm root (L _ (HsVar _ v)) y | isUnifyRdr v, not $ isTypeApp y = Just $ Subst [(rdrNameStr v, y)]
unifyExp' nm root (L _ (HsVar _ x)) (L _ (HsVar _ y)) | nm x y = Just mempty

-- Brackets are not added when expanding '$' in user code, so tolerate
-- them in the match even if they aren't in the user code.
-- Also, allow the user to put in more brackets than they strictly need (e.g. with infix).
unifyExp' nm root x y | not root, isJust x2 || isJust y2 = unifyExp' nm root (fromMaybe x x2) (fromMaybe y y2)
    where
        -- Make sure we deal with the weird brackets that can't be removed around sections
        x2 = remParen x
        y2 = remParen y

unifyExp' nm root x@(L _ (OpApp _ _ (L _ (HsVar _ _)) _))
                  y@(L _ (OpApp _ _ (L _ (HsVar _ _)) _)) =
  noExtra $ unifyExp nm root x y
unifyExp' nm root (L _ (SectionL _ exp1 op1)) (L _ (SectionL _ exp2 op2))
    | L _ (HsVar _ v) <- op1, isUnifyRdr v, L _ (HsVar _ o2) <- op2 =
        (Subst [(rdrNameStr v, strToVar (rdrNameStr o2))] <>) <$> unifyExp' nm False exp1 exp2
    | otherwise = liftA2 (<>) (unifyExp' nm False exp1 exp2) (unifyExp' nm False op1 op2)
unifyExp' nm root (L _ (SectionR _ op1 exp1)) (L _ (SectionR _ op2 exp2))
    | L _ (HsVar _ v) <- op1, isUnifyRdr v, L _ (HsVar _ o2) <- op2 =
        (Subst [(rdrNameStr v, strToVar (rdrNameStr o2))] <>) <$> unifyExp' nm False exp1 exp2
    | otherwise = liftA2 (<>) (unifyExp' nm False op1 op2) (unifyExp' nm False exp1 exp2)

unifyExp' nm root x@(L _ HsApp{}) y@(L _ HsApp{}) =
  noExtra $ unifyExp nm root x y

unifyExp' nm root x y@(L _ (OpApp _ _ (L _ (HsVar _ _)) _)) =
  noExtra $ unifyExp nm root x y

unifyExp' nm root (L _ (HsUntypedBracket _ (VarBr _ b0 (occNameStr . unLoc -> v1))))
                  (L _ (HsUntypedBracket _ (VarBr _ b1 (occNameStr . unLoc -> v2))))
    | b0 == b1 && isUnifyVar v1 = Just (Subst [(v1, strToVar v2)])

-- Fast direct structural cases (avoiding Data.Data gfoldl / gmapQ in unifyDef')
unifyExp' nm _ (L _ (HsPar _ x1)) (L _ (HsPar _ y1)) = unifyExp' nm False x1 y1
unifyExp' nm _ (L _ (NegApp _ x1 _)) (L _ (NegApp _ y1 _)) = unifyExp' nm False x1 y1
unifyExp' nm _ (L _ (HsIf _ c1 t1 f1)) (L _ (HsIf _ c2 t2 f2)) = do
    s1 <- unifyExp' nm False c1 c2
    s2 <- unifyExp' nm False t1 t2
    s3 <- unifyExp' nm False f1 f2
    pure (s1 <> s2 <> s3)
unifyExp' nm _ (L _ (ExplicitList _ xs)) (L _ (ExplicitList _ ys)) = unifyList (unifyExp' nm False) xs ys
unifyExp' nm _ (L _ (ExplicitTuple _ xs b1)) (L _ (ExplicitTuple _ ys b2))
    | b1 == b2 = unifyList unifyTupArg xs ys
    | otherwise = Nothing
    where
        unifyTupArg (Present _ a) (Present _ b) = unifyExp' nm False a b
        unifyTupArg (Missing _) (Missing _) = Just mempty
        unifyTupArg _ _ = Nothing

unifyExp' nm root x y | isOther x, isOther y = unifyDef' nm x y
    where
        -- Types that are not already handled in unify.
        {-# INLINE isOther #-}
        isOther :: LHsExpr GhcPs -> Bool
        isOther (L _ HsVar{}) = False
        isOther (L _ HsApp{}) = False
        isOther (L _ OpApp{}) = False
        isOther _ = True

unifyExp' _ _ _ _ = Nothing

unifyPat' :: NameMatch -> LPat GhcPs -> LPat GhcPs -> Maybe (Subst (LHsExpr GhcPs))
unifyPat' _ (L _ (VarPat _ x)) (L _ (VarPat _ y)) =
  Just $ Subst [(rdrNameStr x, strToVar(rdrNameStr y))]
unifyPat' _ (L _ (VarPat _ x)) (L _ (WildPat _)) =
  let s = rdrNameStr x in Just $ Subst [(s, strToVar("_" ++ s))]
unifyPat' _ (L _ WildPat{}) (L _ WildPat{}) = Just mempty
unifyPat' nm (L _ (ParPat _ p1)) (L _ (ParPat _ p2)) = unifyPat' nm p1 p2
unifyPat' nm (L _ (BangPat _ p1)) (L _ (BangPat _ p2)) = unifyPat' nm p1 p2
unifyPat' nm (L _ (LazyPat _ p1)) (L _ (LazyPat _ p2)) = unifyPat' nm p1 p2
unifyPat' nm (L _ (ListPat _ ps1)) (L _ (ListPat _ ps2)) = unifyList (unifyPat' nm) ps1 ps2
unifyPat' nm (L _ (TuplePat _ ps1 b1)) (L _ (TuplePat _ ps2 b2))
    | b1 == b2 = unifyList (unifyPat' nm) ps1 ps2
    | otherwise = Nothing
unifyPat' nm (L _ (ConPat _ x d1)) (L _ (ConPat _ y d2))
    | rdrNameStr x /= rdrNameStr y = Nothing
    | PrefixCon [] a1 <- d1, PrefixCon [] a2 <- d2 = unifyList (unifyPat' nm) a1 a2
    | InfixCon l1 r1 <- d1, InfixCon l2 r2 <- d2 = liftA2 (<>) (unifyPat' nm l1 l2) (unifyPat' nm r1 r2)
unifyPat' nm x y =
  unifyDef' nm x y

unifyType' :: NameMatch -> LHsType GhcPs -> LHsType GhcPs -> Maybe (Subst (LHsExpr GhcPs))
unifyType' nm (L loc (HsTyVar _ _ x)) y =
  let wc = HsWC noExtField y :: LHsWcType (NoGhcTc GhcPs)
      unused = strToVar "__unused__"
      appType = L loc (HsAppType noAnn unused wc)
 in Just $ Subst [(rdrNameStr x, appType)]
unifyType' nm x y = unifyDef' nm x y
