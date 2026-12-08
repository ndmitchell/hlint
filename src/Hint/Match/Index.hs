{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ScopedTypeVariables #-}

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
-- The index records the required names of each rule. 'subjects' computes,
-- bottom-up and once per expression tree, which of those names each
-- subexpression contains, and 'candidates' returns just the rules whose
-- required names are all present, in their original order. The result is
-- the same set of matches in the same order, with far fewer attempts.
module Hint.Match.Index
  ( RuleIndex
  , buildRuleIndex
  , Subject (..)
  , subjects
  , candidates
  ) where

import Data.Generics.Uniplate.DataOnly (children, universe)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (minimumBy, sort)
import Data.List.Extra (zipFrom, zipWithFrom)
import Data.Ord (comparing)

import GHC.Data.FastString (FastString, uniqueOfFS)
import GHC.Hs
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..))
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader (rdrNameStr)

import Config.Type (isUnifyVar)

-- | Rules of type @a@, indexed by the names their left-hand side requires.
data RuleIndex a = RuleIndex
  { ruleById :: !(IntMap a)
    -- ^ Rules by their position in the original rule list.
  , nameIds :: !(IntMap Int)
    -- ^ Dense ids for every required name, keyed by the 'FastString' unique.
  , byAnchor :: !(IntMap [(Int, [Int])])
    -- ^ For each name id, the rules anchored on it with all their required
    -- name ids. Each rule is anchored on exactly one of its required names.
  , unanchored :: ![Int]
    -- ^ Rules that require no names, tried on every subexpression.
  }

-- | A subexpression to try rules on, with its parent and child position (as
-- 'GHC.Util.HsExpr.universeParentExp' gives) and the required names it
-- contains.
data Subject = Subject
  { subjectParent :: Maybe (Int, LHsExpr GhcPs)
  , subjectExpr :: LHsExpr GhcPs
  , subjectNames :: !IntSet
  }

buildRuleIndex :: forall a. (a -> LHsExpr GhcPs) -> [a] -> RuleIndex a
buildRuleIndex lhsOf rules =
  RuleIndex
    { ruleById = IntMap.fromList numbered
    , nameIds = ids
    , byAnchor = IntMap.fromListWith (flip (++)) anchored
    , unanchored = [i | (i, []) <- required]
    }
  where
    numbered :: [(Int, a)]
    numbered = zipFrom 0 rules

    requiredFS :: [(Int, [FastString])]
    requiredFS = [(i, requiredNames $ lhsOf r) | (i, r) <- numbered]

    ids :: IntMap Int
    ids =
      IntMap.fromList $
        flip zip [0 ..] $ IntSet.toList . IntSet.fromList $ concatMap (map uniqueOfFS . snd) requiredFS

    required :: [(Int, [Int])]
    required =
      [ (i, IntSet.toList . IntSet.fromList $ map ((ids IntMap.!) . uniqueOfFS) names)
      | (i, names) <- requiredFS
      ]

    -- How many rules require each name. A rule is anchored on its rarest
    -- name so that it is looked at for as few subexpressions as possible.
    ruleCount :: IntMap Int
    ruleCount = IntMap.fromListWith (+) [(n, 1 :: Int) | (_, ns) <- required, n <- ns]

    anchored :: [(Int, [(Int, [Int])])]
    anchored =
      [ (anchor, [(i, ns)])
      | (i, ns@(_ : _)) <- required
      , let anchor = minimumBy (comparing (ruleCount IntMap.!)) ns
      ]

-- | Occurrence names of the variables in a rule's left-hand side, excluding
-- unification variables.
requiredNames :: LHsExpr GhcPs -> [FastString]
requiredNames lhs =
  [ occNameFS $ rdrNameOcc name
  | L _ (HsVar _ located@(L _ name)) <- universe lhs
  , not . isUnifyVar $ rdrNameStr located
  ]

-- | Every subexpression of a root expression in pre-order, the same order
-- as 'GHC.Util.HsExpr.universeParentExp'.
subjects :: RuleIndex a -> LHsExpr GhcPs -> [Subject]
subjects index root = snd (go Nothing root) []
  where
    go :: Maybe (Int, LHsExpr GhcPs) -> LHsExpr GhcPs -> (IntSet, [Subject] -> [Subject])
    go parent x =
      let kids = zipWithFrom (\i c -> go (Just (i, x)) c) 0 $ children x
          names = IntSet.unions (own x : map fst kids)
          emit rest = names `seq` Subject parent x names : foldr (\(_, d) acc -> d acc) rest kids
       in (names, emit)

    own :: LHsExpr GhcPs -> IntSet
    own (L _ (HsVar _ (L _ name))) = maybe IntSet.empty IntSet.singleton $ nameId name
    own _ = IntSet.empty

    nameId :: RdrName -> Maybe Int
    nameId name = IntMap.lookup (uniqueOfFS . occNameFS $ rdrNameOcc name) (nameIds index)

-- | The rules that may match a subexpression, in original rule order.
candidates :: RuleIndex a -> Subject -> [a]
candidates index subject =
  map (ruleById index IntMap.!) . sort $ unanchored index ++ anchoredHits
  where
    present :: IntSet
    present = subjectNames subject

    anchoredHits :: [Int]
    anchoredHits =
      [ i
      | n <- IntSet.toList present
      , (i, ns) <- IntMap.findWithDefault [] n (byAnchor index)
      , all (`IntSet.member` present) ns
      ]
