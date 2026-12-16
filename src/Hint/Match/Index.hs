{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Pre-filtering of @lhs ==> rhs@ match rules.
--
-- Trying every rule against every subexpression costs most of the run
-- time of a lint. A rule can only match an expression that contains each
-- name the rule's left-hand side requires: in "GHC.Util.Unify" a
-- left-hand-side variable that is not a unification variable only unifies
-- with a subject variable that has the same unqualified occurrence name,
-- and every rewrite the unifier tries (through @$@, @&@, @.@ and infix
-- applications) is built from nodes of the subject itself.
--
-- A rule can also only match an expression with the same constructor at its
-- root as the rule's left-hand side: unification never strips brackets at
-- the root, and only rewrites an operator application into an application
-- (see "GHC.Util.Unify"). A unification variable at the root matches
-- anything.
--
-- The index records the required names and the root of each rule.
-- 'subjects' computes, bottom-up and once per expression tree, which of
-- those names each subexpression contains, and 'candidates' returns just the
-- rules whose required names are all present and whose root fits, in their
-- original order. The result is the same set of matches in the same order,
-- with far fewer attempts.
module Hint.Match.Index
  ( RuleIndex
  , buildRuleIndex
  , Subject (..)
  , subjects
  , candidates
  , foldCandidates
  ) where

import Data.Bits ((.|.), (.&.), shiftL)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (minimumBy, sort)
import Data.List qualified as List
import Data.List.Extra (merge, zipFrom, zipWithFrom)
import Data.Ord (comparing)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word64)

import GHC.Data.FastString (FastString, uniqueOfFS)
import GHC.Hs
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import GHC.Util.Traverse (exprChildren, exprUniverse)
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader (rdrNameStr)

import Config.Type (isUnifyVar)

-- | An anchored rule entry: rule id, required root tag (-1 if wildcard),
--   and required name ids other than the anchor itself.
data AnchorRule = AnchorRule !Int !Int ![Int]

-- | Rules of type @a@, indexed by the names their left-hand side requires.
data RuleIndex a = RuleIndex
  { ruleById :: !(Vector a)
    -- ^ Rules by their position in the original rule list.
  , nameIds :: !(IntMap Int)
    -- ^ Dense ids for every required name, keyed by the 'FastString' unique.
  , byAnchor :: !(Vector [AnchorRule])
    -- ^ For each name id, the rules anchored on it with their root and extra
    -- required name ids. Each rule is anchored on exactly one of its required names.
  , anchorRootMask :: !(Vector Word64)
    -- ^ For each name id, bitmask of expression root tags that at least one
    --   rule anchored on that name can match.
  , globalAnchoredRoots :: !Word64
    -- ^ Bitmask of expression root tags that at least one anchored rule can match.
  , unanchoredByRoot :: !(Vector [Int])
    -- ^ For each constructor tag at the root of a subexpression, the rules that
    -- require no names and may match it, in order.
  , unanchoredRulesByRoot :: !(Vector [a])
    -- ^ Pre-resolved unanchored rules per root tag, avoiding per-node mapping
    --   when there are no anchored hits.
  }

-- | A subexpression to try rules on, with its parent and child position (as
-- 'GHC.Util.HsExpr.universeParentExp' gives) and the required names it
-- contains.
data Subject = Subject
  { subjectParent :: Maybe (Int, LHsExpr GhcPs)
  , subjectExpr :: LHsExpr GhcPs
  , subjectNames :: !IntSet
  , subjectRoot :: !Int
    -- ^ The tag of the constructor at its root.
  }

numRootTags :: Int
numRootTags = 39

anyRootTag, appRootTag, opRootTag :: Int
anyRootTag = -1
appRootTag = 7
opRootTag = 9

-- | Dense constructor tag for an 'HsExpr' root, matching the 40 constructors
--   of 'HsExpr'. Avoids 'Data.Data.toConstr' overhead on every subexpression.
exprRootTag :: HsExpr GhcPs -> Int
exprRootTag e = case e of
  HsVar{} -> 0
  HsUnboundVar{} -> 1
  HsOverLabel{} -> 2
  HsIPVar{} -> 3
  HsOverLit{} -> 4
  HsLit{} -> 5
  HsLam{} -> 6
  HsApp{} -> 7
  HsAppType{} -> 8
  OpApp{} -> 9
  NegApp{} -> 10
  HsPar{} -> 11
  SectionL{} -> 12
  SectionR{} -> 13
  ExplicitTuple{} -> 14
  ExplicitSum{} -> 15
  HsCase{} -> 16
  HsIf{} -> 17
  HsMultiIf{} -> 18
  HsLet{} -> 19
  HsDo{} -> 20
  ExplicitList{} -> 21
  RecordCon{} -> 22
  RecordUpd{} -> 23
  HsGetField{} -> 24
  HsProjection{} -> 25
  ExprWithTySig{} -> 26
  ArithSeq{} -> 27
  HsTypedBracket{} -> 28
  HsUntypedBracket{} -> 29
  HsTypedSplice{} -> 30
  HsUntypedSplice{} -> 31
  HsProc{} -> 32
  HsStatic{} -> 33
  HsPragE{} -> 34
  HsEmbTy{} -> 35
  HsForAll{} -> 36
  HsQual{} -> 37
  HsFunArr{} -> 38
{-# INLINE exprRootTag #-}

fitsRoot :: Int -> Int -> Bool
fitsRoot ruleRoot subjRoot =
  ruleRoot == anyRootTag
    || ruleRoot == subjRoot
    || (ruleRoot == appRootTag && subjRoot == opRootTag)
{-# INLINE fitsRoot #-}

ruleRootMask :: Int -> Word64
ruleRootMask rRoot
  | rRoot == anyRootTag = (1 `shiftL` numRootTags) - 1
  | rRoot == appRootTag = (1 `shiftL` appRootTag) .|. (1 `shiftL` opRootTag)
  | otherwise = 1 `shiftL` rRoot

buildRuleIndex :: forall a. (a -> LHsExpr GhcPs) -> [a] -> RuleIndex a
buildRuleIndex lhsOf rules =
  let !ruleVec = V.fromList rules
      !unancIds = V.generate numRootTags (\t -> [i | (i, rt) <- unanchored, fitsRoot rt t])
      !unancRules = V.map (map (ruleVec V.!)) unancIds
      !anchorVec = V.generate numNames (\n -> IntMap.findWithDefault [] n anchoredMap)
      !maskVec = V.map (List.foldl' (\acc (AnchorRule _ rr _) -> acc .|. ruleRootMask rr) 0) anchorVec
      !globalMask = V.foldl' (.|.) 0 maskVec
   in RuleIndex
    { ruleById = ruleVec
    , nameIds = ids
    , byAnchor = anchorVec
    , anchorRootMask = maskVec
    , globalAnchoredRoots = globalMask
    , unanchoredByRoot = unancIds
    , unanchoredRulesByRoot = unancRules
    }
  where
    numbered :: [(Int, a)]
    numbered = zipFrom 0 rules

    roots :: IntMap Int
    roots = IntMap.fromList [(i, rootTag $ lhsOf r) | (i, r) <- numbered]

    unanchored :: [(Int, Int)]
    unanchored = [(i, roots IntMap.! i) | (i, []) <- required]

    requiredFS :: [(Int, [FastString])]
    requiredFS = [(i, requiredNames $ lhsOf r) | (i, r) <- numbered]

    uniqueNames :: [Int]
    uniqueNames = IntSet.toList . IntSet.fromList $ concatMap (map uniqueOfFS . snd) requiredFS

    numNames :: Int
    numNames = length uniqueNames

    ids :: IntMap Int
    ids = IntMap.fromList $ zip uniqueNames [0 ..]

    required :: [(Int, [Int])]
    required =
      [ (i, IntSet.toList . IntSet.fromList $ map ((ids IntMap.!) . uniqueOfFS) names)
      | (i, names) <- requiredFS
      ]

    -- How many rules require each name. A rule is anchored on its rarest
    -- name so that it is looked at for as few subexpressions as possible.
    ruleCount :: IntMap Int
    ruleCount = IntMap.fromListWith (+) [(n, 1 :: Int) | (_, ns) <- required, n <- ns]

    anchoredMap :: IntMap [AnchorRule]
    anchoredMap =
      IntMap.fromListWith (flip (++))
        [ (anchor, [AnchorRule i (roots IntMap.! i) (filter (/= anchor) ns)])
        | (i, ns@(_ : _)) <- required
        , let anchor = minimumBy (comparing (ruleCount IntMap.!)) ns
        ]

-- | Occurrence names of the variables in a rule's left-hand side, excluding
-- unification variables.
requiredNames :: LHsExpr GhcPs -> [FastString]
requiredNames lhs =
  [ occNameFS $ rdrNameOcc name
  | L _ (HsVar _ located@(L _ name)) <- exprUniverse lhs
  , not . isUnifyVar $ rdrNameStr located
  ]

-- | The constructor tag at the root of a rule's left-hand side, or
-- 'anyRootTag' for a unification variable, which matches any expression.
rootTag :: LHsExpr GhcPs -> Int
rootTag (L _ (HsVar _ name)) | isUnifyVar $ rdrNameStr name = anyRootTag
rootTag (L _ e) = exprRootTag e

-- | Every subexpression of a root expression in pre-order, the same order
-- as 'GHC.Util.HsExpr.universeParentExp'.
subjects :: RuleIndex a -> LHsExpr GhcPs -> [Subject]
subjects index root = snd (go Nothing root) []
  where
    !nids = nameIds index

    go :: Maybe (Int, LHsExpr GhcPs) -> LHsExpr GhcPs -> (IntSet, [Subject] -> [Subject])
    go parent x =
      case exprChildren x of
        [] ->
          let !names = own x
              !rt = exprRootTag (unLoc x)
           in (names, (Subject parent x names rt :))
        [c0] ->
          let !(n0, d0) = go (Just (0, x)) c0
              !names = combineOwn x n0
              !rt = exprRootTag (unLoc x)
           in (names, \rest -> Subject parent x names rt : d0 rest)
        [c0, c1] ->
          let !(n0, d0) = go (Just (0, x)) c0
              !(n1, d1) = go (Just (1, x)) c1
              !names = combineOwn x (IntSet.union n0 n1)
              !rt = exprRootTag (unLoc x)
           in (names, \rest -> Subject parent x names rt : d0 (d1 rest))
        cs ->
          let kids = zipWithFrom (\i c -> go (Just (i, x)) c) 0 cs
              !names = combineOwn x (List.foldl' (\acc (n, _) -> IntSet.union acc n) IntSet.empty kids)
              !rt = exprRootTag (unLoc x)
              emit rest = Subject parent x names rt : foldr (\(_, d) acc -> d acc) rest kids
           in (names, emit)

    own :: LHsExpr GhcPs -> IntSet
    own (L _ (HsVar _ (L _ name))) =
      maybe IntSet.empty IntSet.singleton (IntMap.lookup (uniqueOfFS . occNameFS $ rdrNameOcc name) nids)
    own _ = IntSet.empty
    {-# INLINE own #-}

    combineOwn :: LHsExpr GhcPs -> IntSet -> IntSet
    combineOwn (L _ (HsVar _ (L _ name))) s =
      case IntMap.lookup (uniqueOfFS . occNameFS $ rdrNameOcc name) nids of
        Just nid -> IntSet.insert nid s
        Nothing -> s
    combineOwn _ s = s
    {-# INLINE combineOwn #-}

-- | The rules that may match a subexpression, in original rule order.
candidates :: RuleIndex a -> Subject -> [a]
candidates index subject = candidatesFor index (subjectNames subject) (subjectRoot subject)

candidatesFor :: RuleIndex a -> IntSet -> Int -> [a]
candidatesFor index !present !rt
  | IntSet.null present || (globalAnchoredRoots index .&. rtBit) == 0 =
      unanchoredRulesByRoot index V.! rt
  | otherwise =
      let !anchors = byAnchor index
          !masks = anchorRootMask index
          anchoredHits = IntSet.foldr collect [] present
          collect !n acc
            | (masks V.! n .&. rtBit) == 0 = acc
            | otherwise = foldr check acc (anchors V.! n)
          check (AnchorRule i rRoot extra) acc
            | fitsRoot rRoot rt && allPresent extra = i : acc
            | otherwise = acc
          allPresent [] = True
          allPresent (k : ks) = IntSet.member k present && allPresent ks
       in case anchoredHits of
            [] -> unanchoredRulesByRoot index V.! rt
            _ ->
              let !rules = ruleById index
                  unanchoredHere = unanchoredByRoot index V.! rt
               in map (rules V.!) $ case unanchoredHere of
                    [] -> sort anchoredHits
                    _ -> merge unanchoredHere (sort anchoredHits)
  where
    !rtBit = 1 `shiftL` rt
{-# INLINE candidatesFor #-}

data Emit r = Empty | Emit (r -> r)

(<+>) :: Emit r -> Emit r -> Emit r
Empty <+> b = b
a <+> Empty = a
Emit f <+> Emit g = Emit (f . g)
{-# INLINE (<+>) #-}

-- | Fold over every subexpression of @root@ (in pre-order) that has at least
--   one candidate rule, passing its parent, expression, and candidate rules.
--   Avoids allocating 'Subject', 'Maybe (Int, LHsExpr)', child lists, boxed
--   return tuples, and closures for subexpressions with no candidate rules.
foldCandidates
  :: forall a r
  . RuleIndex a
  -> LHsExpr GhcPs
  -> (Maybe (Int, LHsExpr GhcPs) -> LHsExpr GhcPs -> [a] -> r -> r)
  -> r
  -> r
foldCandidates index root onMatch acc0 =
  case go False 0 root root of
    (# _, Empty #) -> acc0
    (# _, Emit f #) -> f acc0
  where
    !nids = nameIds index
    !unancRules = unanchoredRulesByRoot index
    !hasUnancVar = not (null (unancRules V.! 0))
    !hasUnancLit = not (null (unancRules V.! 5))
    !hasUnancOverLit = not (null (unancRules V.! 4))

    mkEmit :: Bool -> Int -> LHsExpr GhcPs -> LHsExpr GhcPs -> IntSet -> Int -> Emit r -> Emit r
    mkEmit hasParent pIdx pExpr x !names !rt kidsEmit =
      case candidatesFor index names rt of
        [] -> kidsEmit
        cs ->
          let !parent = if hasParent then Just (pIdx, pExpr) else Nothing
           in Emit (onMatch parent x cs) <+> kidsEmit
    {-# INLINE mkEmit #-}

    go :: Bool -> Int -> LHsExpr GhcPs -> LHsExpr GhcPs -> (# IntSet, Emit r #)
    go hasParent pIdx pExpr x@(L _ e) = case e of
      HsVar _ (L _ name) ->
        case IntMap.lookup (uniqueOfFS . occNameFS $ rdrNameOcc name) nids of
          Just nid ->
            let !ns = IntSet.singleton nid
             in (# ns, mkEmit hasParent pIdx pExpr x ns 0 Empty #)
          Nothing
            | hasUnancVar -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 0 Empty #)
            | otherwise -> (# IntSet.empty, Empty #)
      HsLit{}
        | hasUnancLit -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 5 Empty #)
        | otherwise -> (# IntSet.empty, Empty #)
      HsOverLit{}
        | hasUnancOverLit -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 4 Empty #)
        | otherwise -> (# IntSet.empty, Empty #)
      HsUnboundVar{} -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 1 Empty #)
      HsOverLabel{} -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 2 Empty #)
      HsIPVar{} -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 3 Empty #)
      HsProjection{} -> (# IntSet.empty, mkEmit hasParent pIdx pExpr x IntSet.empty 25 Empty #)
      HsApp _ a b ->
        let !(# n0, d0 #) = go True 0 x a
            !(# n1, d1 #) = go True 1 x b
            !ns = IntSet.union n0 n1
         in (# ns, mkEmit hasParent pIdx pExpr x ns 7 (d0 <+> d1) #)
      OpApp _ a op b ->
        let !(# n0, d0 #) = go True 0 x a
            !(# n1, d1 #) = go True 1 x op
            !(# n2, d2 #) = go True 2 x b
            !ns = IntSet.union n0 (IntSet.union n1 n2)
         in (# ns, mkEmit hasParent pIdx pExpr x ns 9 (d0 <+> d1 <+> d2) #)
      HsPar _ a ->
        let !(# n0, d0 #) = go True 0 x a
         in (# n0, mkEmit hasParent pIdx pExpr x n0 11 d0 #)
      NegApp _ a _ ->
        let !(# n0, d0 #) = go True 0 x a
         in (# n0, mkEmit hasParent pIdx pExpr x n0 10 d0 #)
      SectionL _ a b ->
        let !(# n0, d0 #) = go True 0 x a
            !(# n1, d1 #) = go True 1 x b
            !ns = IntSet.union n0 n1
         in (# ns, mkEmit hasParent pIdx pExpr x ns 12 (d0 <+> d1) #)
      SectionR _ a b ->
        let !(# n0, d0 #) = go True 0 x a
            !(# n1, d1 #) = go True 1 x b
            !ns = IntSet.union n0 n1
         in (# ns, mkEmit hasParent pIdx pExpr x ns 13 (d0 <+> d1) #)
      HsIf _ c t f ->
        let !(# n0, d0 #) = go True 0 x c
            !(# n1, d1 #) = go True 1 x t
            !(# n2, d2 #) = go True 2 x f
            !ns = IntSet.union n0 (IntSet.union n1 n2)
         in (# ns, mkEmit hasParent pIdx pExpr x ns 17 (d0 <+> d1 <+> d2) #)
      ExplicitList _ es ->
        let !(# ns, ds #) = goList x 0 es
         in (# ns, mkEmit hasParent pIdx pExpr x ns 21 ds #)
      ExplicitTuple _ args _ ->
        let !(# ns, ds #) = goTupArgs x 0 args
         in (# ns, mkEmit hasParent pIdx pExpr x ns 14 ds #)
      RecordCon _ _ (HsRecFields _ flds _) ->
        let !(# ns, ds #) = goRecFields x 0 flds
         in (# ns, mkEmit hasParent pIdx pExpr x ns 22 ds #)
      RecordUpd _ a flds ->
        let !(# n0, d0 #) = go True 0 x a
            !(# n1, d1 #) = case flds of
              RegularRecUpdFields _ fs -> goRecFields x 1 fs
              OverloadedRecUpdFields _ fs -> goRecFields x 1 fs
            !ns = IntSet.union n0 n1
         in (# ns, mkEmit hasParent pIdx pExpr x ns 23 (d0 <+> d1) #)
      HsGetField _ a _ ->
        let !(# n0, d0 #) = go True 0 x a
         in (# n0, mkEmit hasParent pIdx pExpr x n0 24 d0 #)
      HsStatic _ a ->
        let !(# n0, d0 #) = go True 0 x a
         in (# n0, mkEmit hasParent pIdx pExpr x n0 33 d0 #)
      HsPragE _ _ a ->
        let !(# n0, d0 #) = go True 0 x a
         in (# n0, mkEmit hasParent pIdx pExpr x n0 34 d0 #)
      ExplicitSum _ _ _ a ->
        let !(# n0, d0 #) = go True 0 x a
         in (# n0, mkEmit hasParent pIdx pExpr x n0 15 d0 #)
      _ ->
        let !(# ns, ds #) = goList x 0 (exprChildren x)
            !rt = exprRootTag e
         in (# ns, mkEmit hasParent pIdx pExpr x ns rt ds #)

    goTupArgs :: LHsExpr GhcPs -> Int -> [HsTupArg GhcPs] -> (# IntSet, Emit r #)
    goTupArgs _ _ [] = (# IntSet.empty, Empty #)
    goTupArgs p !i (Missing _ : rest) = goTupArgs p i rest
    goTupArgs p !i (Present _ c : rest) =
      let !(# n0, d0 #) = go True i p c
          !(# n1, d1 #) = goTupArgs p (i + 1) rest
       in (# IntSet.union n0 n1, d0 <+> d1 #)

    goRecFields :: LHsExpr GhcPs -> Int -> [LocatedA (HsFieldBind lhs (LHsExpr GhcPs))] -> (# IntSet, Emit r #)
    goRecFields _ _ [] = (# IntSet.empty, Empty #)
    goRecFields p !i [L _ (HsFieldBind _ _ c _)] = go True i p c
    goRecFields p !i (L _ (HsFieldBind _ _ c _) : rest) =
      let !(# n0, d0 #) = go True i p c
          !(# n1, d1 #) = goRecFields p (i + 1) rest
       in (# IntSet.union n0 n1, d0 <+> d1 #)

    goList :: LHsExpr GhcPs -> Int -> [LHsExpr GhcPs] -> (# IntSet, Emit r #)
    goList _ _ [] = (# IntSet.empty, Empty #)
    goList p !i [c] = go True i p c
    goList p !i (c : cs) =
      let !(# n0, d0 #) = go True i p c
          !(# n1, d1 #) = goList p (i + 1) cs
       in (# IntSet.union n0 n1, d0 <+> d1 #)
