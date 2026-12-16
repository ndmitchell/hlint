{-
    Find type occurrences whose one-component module qualifier repeats the type
    name, such as 'Map.Map', 'Set.Set' or 'Text.Text'. A module may be imported
    twice, so the qualified import can stay and a second import can bring
    just the type into scope unqualified:

    > import Data.Map (Map)
    > import Data.Map qualified as Map

    A qualifier that is a full module name, as in 'Data.Map.Map', is left alone.
    Two modules that both export a 'Map' can only be told apart by their full
    names, so there the qualifier is carrying its weight.

<TEST>
foo :: Map.Map k v -- @Suggestion Map
type Foo = Set.Set Int -- Set
data Foo = Foo Text.Text -- Text
newtype Foo = Foo {unFoo :: Seq.Seq Int} -- Seq
instance C Text.Text -- Text
foo = undefined :: Map.Map k v -- Map
import qualified Data.Map as Map \
foo :: Map.Map k v -- @Note requires importing Data.Map (Map)
import qualified Data.Map as Map \
import qualified Data.IntMap as Map \
foo :: Map.Map k v -- @Note requires importing Map unqualified
import Data.Map (Map) \
import qualified Data.Map as Map \
foo :: Map.Map k v -- @Note Map is already in scope unqualified
import qualified Data.Map as Map \
import Foo (Map) \
foo :: Map.Map k v
import qualified Data.Map as M \
foo :: M.Map k v
foo :: Map k v
foo :: Map.Key k
foo :: Data.Map.Map k v
foo :: Data.Map.Strict.Map k v
import qualified Data.Map \
import qualified Foo.Map \
foo :: Data.Map.Map k v -> Foo.Map.Map k v
foo = Map.Map
foo = Map.empty
import Data.Map as Map
</TEST>
-}

{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
module Hint.Stutter(stutterHint) where

import Data.List qualified as List
import Hint.Type(DeclHint,Idea,Note(..),Severity(..),rawIdea)
import GHC.Util(Scope,possModules,importedUnqualified)

import GHC.Util.Traverse (declTopTypes, foldlTypeChildren)
import Prelude

import GHC.Hs
import GHC.Types.Name.Occurrence
import GHC.Types.Name.Reader
import GHC.Types.SrcLoc
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable

stutterHint :: DeclHint
stutterHint scope _ decl =
  case List.foldl' go [] (declTopTypes decl) of
    [] -> []
    [a] -> [a]
    xs -> reverse xs
  where
    go :: [Idea] -> LHsType GhcPs -> [Idea]
    go !acc (L l ty@(HsTyVar x promoted lname@(L nameLoc name)))
      | stutters name
      , let occ = rdrNameOcc name
      , not $ qualifierDisambiguates scope lname occ
      , let unqualified = HsTyVar x promoted (L nameLoc (mkRdrUnqual occ)) :: HsType GhcPs
      = rawIdea Suggestion "Redundant module qualifier" (locA l)
          (unsafePrettyPrint ty)
          (Just $ unsafePrettyPrint unqualified)
          [Note $ importNote scope lname occ]
          [] : acc
    go !acc t = foldlTypeChildren go acc t

-- | Is the qualifier telling two types apart? An import that already binds the
-- name unqualified to some other module makes it load-bearing: dropping it
-- would be an ambiguous occurrence, or worse, silently the other type.
qualifierDisambiguates :: Scope -> LocatedN RdrName -> OccName -> Bool
qualifierDisambiguates scope name occ =
    any (`notElem` possModules scope name) $ importedUnqualified scope (mkRdrUnqual occ)

-- | Is the qualifier a single component repeating the name it qualifies, as in
-- @Map.Map@? A qualifier that is a full module name, as in @Data.Map.Map@, is
-- how you tell two modules' @Map@s apart, so it does not count.
stutters :: RdrName -> Bool
stutters (Qual modu occ) = moduleNameString modu == occNameString occ
stutters _ = False

-- | Spell out what has to change for the qualifier to go away, which is nothing
-- at all when the type is already in scope unqualified. Where an import is
-- needed, deliberately silent on whether it joins the qualified one or replaces
-- it, since that depends on whether the qualifier is used elsewhere.
importNote :: Scope -> LocatedN RdrName -> OccName -> String
importNote scope name occ
    | not $ null $ importedUnqualified scope (mkRdrUnqual occ) =
        occNameString occ ++ " is already in scope unqualified"
    | [modu] <- possModules scope name =
        "requires importing " ++ moduleNameString modu ++ " (" ++ occNameString occ ++ ")"
    | otherwise = "requires importing " ++ occNameString occ ++ " unqualified"
