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
  ) where

import Data.Generics.Uniplate.DataOnly (children, universe)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Data (constrIndex, dataTypeConstrs, dataTypeOf, toConstr)
import Data.List (minimumBy, sort)
import Data.List.Extra (merge, zipFrom, zipWithFrom)
import Data.Ord (comparing)

import GHC.Data.FastString (FastString, fsLit, uniqueOfFS)
import GHC.Hs
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader (RdrName, mkVarUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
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
  , rootOf :: !(IntMap Int)
    -- ^ The constructor index at the root of each rule whose left-hand side
    -- is not a unification variable.
  , unanchoredByRoot :: !(IntMap [Int])
    -- ^ For each constructor at the root of a subexpression, the rules that
    -- require no names and may match it, in order.
  }

-- | A subexpression to try rules on, with its parent and child position (as
-- 'GHC.Util.HsExpr.universeParentExp' gives) and the required names it
-- contains.
data Subject = Subject
  { subjectParent :: Maybe (Int, LHsExpr GhcPs)
  , subjectExpr :: LHsExpr GhcPs
  , subjectNames :: !IntSet
  , subjectRoot :: !Int
    -- ^ The index of the constructor at its root.
  }

buildRuleIndex :: forall a. (a -> LHsExpr GhcPs) -> [a] -> RuleIndex a
buildRuleIndex lhsOf rules =
  RuleIndex
    { ruleById = IntMap.fromList numbered
    , nameIds = ids
    , byAnchor = IntMap.fromListWith (flip (++)) anchored
    , rootOf = roots
    , unanchoredByRoot = IntMap.fromList
        [(t, [i | i <- unanchored, fits roots i t]) | t <- [1 .. length (dataTypeConstrs $ dataTypeOf (undefined :: HsExpr GhcPs))]]
    }
  where
    roots :: IntMap Int
    roots = IntMap.fromList [(i, t) | (i, r) <- numbered, Just t <- [rootConstructor $ lhsOf r]]

    unanchored :: [Int]
    unanchored = [i | (i, []) <- required]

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

-- | The index of the constructor at the root of a rule's left-hand side, or
-- 'Nothing' for a unification variable, which matches any expression.
rootConstructor :: LHsExpr GhcPs -> Maybe Int
rootConstructor (L _ (HsVar _ name)) | isUnifyVar $ rdrNameStr name = Nothing
rootConstructor (L _ e) = Just $ constrIndex $ toConstr e

-- | Whether a rule may match a subexpression, by their roots: the same
-- constructor, or an operator application for an application, which
-- unification rewrites into one.
fits :: IntMap Int -> Int -> Int -> Bool
fits roots i subjectRoot = case IntMap.lookup i roots of
  Nothing -> True
  Just t -> t == subjectRoot || (t == applicationIndex && subjectRoot == operatorIndex)

applicationIndex, operatorIndex :: Int
applicationIndex = constrIndex $ toConstr (HsApp noExtField hole hole :: HsExpr GhcPs)
operatorIndex = constrIndex $ toConstr (OpApp noExtField hole hole hole :: HsExpr GhcPs)

hole :: LHsExpr GhcPs
hole = noLocA $ HsVar noExtField $ noLocA $ mkVarUnqual $ fsLit "_"

-- | Every subexpression of a root expression in pre-order, the same order
-- as 'GHC.Util.HsExpr.universeParentExp'.
subjects :: RuleIndex a -> LHsExpr GhcPs -> [Subject]
subjects index root = snd (go Nothing root) []
  where
    go :: Maybe (Int, LHsExpr GhcPs) -> LHsExpr GhcPs -> (IntSet, [Subject] -> [Subject])
    go parent x =
      let kids = zipWithFrom (\i c -> go (Just (i, x)) c) 0 $ children x
          names = IntSet.unions (own x : map fst kids)
          emit rest = names `seq` Subject parent x names (constrIndex $ toConstr $ unLoc x) : foldr (\(_, d) acc -> d acc) rest kids
       in (names, emit)

    own :: LHsExpr GhcPs -> IntSet
    own (L _ (HsVar _ (L _ name))) = maybe IntSet.empty IntSet.singleton $ nameId name
    own _ = IntSet.empty

    nameId :: RdrName -> Maybe Int
    nameId name = IntMap.lookup (uniqueOfFS . occNameFS $ rdrNameOcc name) (nameIds index)

-- | The rules that may match a subexpression, in original rule order.
candidates :: RuleIndex a -> Subject -> [a]
candidates index subject =
  map (ruleById index IntMap.!) $ merge unanchoredHere (sort anchoredHits)
  where
    present :: IntSet
    present = subjectNames subject

    unanchoredHere :: [Int]
    unanchoredHere = IntMap.findWithDefault [] (subjectRoot subject) (unanchoredByRoot index)

    anchoredHits :: [Int]
    anchoredHits =
      [ i
      | n <- IntSet.toList present
      , (i, ns) <- IntMap.findWithDefault [] n (byAnchor index)
      , fits (rootOf index) i (subjectRoot subject)
      , all (`IntSet.member` present) ns
      ]
