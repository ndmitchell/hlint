{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns #-}

module GHC.Util.Scope (
   Scope
  ,scopeCreate,scopeMatch,scopeMove,possModules,importedUnqualified
) where

import GHC.Hs
import GHC.Types.SrcLoc
import GHC.Types.SourceText
import GHC.Data.FastString
import GHC.Types.Name.Reader
import GHC.Types.Name.Occurrence
import GHC.Types.PkgQual

import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable

import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List.Extra
import Data.Maybe

data ImportListSpec
  = ImportOpen
  | ImportHiding !IntSet
  | ImportExplicit !IntSet !Bool -- ^ (explicitly listed name uniques, has IEThingAll)

data ImportEntry = ImportEntry
  { ieModName :: !ModuleName
  , ieAlias :: !(Maybe ModuleName)
  , ieQualified :: !Bool
  , ieList :: ImportListSpec -- Lazy: only built if this import is actually queried
  }

-- A scope is a list of import declarations together with a lazily-indexed
-- summary for fast O(1) name lookup.
data Scope = Scope ![LImportDecl GhcPs] [ImportEntry] !Bool

scopeHasOpenPrelude :: Scope -> Bool
scopeHasOpenPrelude (Scope _ _ p) = p
{-# INLINE scopeHasOpenPrelude #-}

instance Semigroup Scope where
  Scope d1 e1 p1 <> Scope d2 e2 p2 = Scope (d1 ++ d2) (e1 ++ e2) (p1 || p2)

instance Monoid Scope where
  mempty = Scope [] [] False

instance Show Scope where
  show (Scope x _ _) = unsafePrettyPrint x

preludeModuleName :: ModuleName
preludeModuleName = mkModuleName "Prelude"

emptyModuleName :: ModuleName
emptyModuleName = mkModuleName ""

mkImportEntry :: LImportDecl GhcPs -> ImportEntry
mkImportEntry (L _ i) =
  ImportEntry
    { ieModName = unLoc (ideclName i)
    , ieAlias = unLoc <$> ideclAs i
    , ieQualified = ideclQualified i /= NotQualified
    , ieList = case ideclImportList i of
        Nothing -> ImportOpen
        Just (EverythingBut, L _ xs) -> ImportHiding (fst (collectIEs xs))
        Just (Exactly, L _ xs) ->
          let !(s, hasAll) = collectIEs xs
           in ImportExplicit s hasAll
    }
  where
    collectIEs :: [LIE GhcPs] -> (IntSet, Bool)
    collectIEs = foldl' step (IntSet.empty, False)
      where
        step (!s, !hasAll) (L _ ie) = case ie of
          IEVar _ y _ -> (IntSet.insert (unwrapUnique y) s, hasAll)
          IEThingAbs _ y _ -> (IntSet.insert (unwrapUnique y) s, hasAll)
          IEThingAll _ y _ -> (IntSet.insert (unwrapUnique y) s, True)
          IEThingWith _ y _ ys _ ->
            (foldl' (\acc z -> IntSet.insert (unwrapUnique z) acc) (IntSet.insert (unwrapUnique y) s) ys, hasAll)
          _ -> (s, hasAll)

    unwrapUnique :: LIEWrappedName GhcPs -> Int
    unwrapUnique w = uniqueOfFS (occNameFS (rdrNameOcc (ieWrappedName (unLoc w))))

isOpenPreludeDecl :: LImportDecl GhcPs -> Bool
isOpenPreludeDecl (L _ i) =
  unLoc (ideclName i) == preludeModuleName
    && ideclQualified i == NotQualified
    && isNothing (ideclImportList i)

-- Create a 'Scope from a module's import declarations.
scopeCreate :: HsModule GhcPs -> Scope
scopeCreate xs = Scope decls (map mkImportEntry decls) hasOpenPrelude
  where
    pkg :: LImportDecl GhcPs -> Maybe StringLiteral
    pkg (L _ x) =
      case ideclPkgQual x of
        RawPkgQual s -> Just s
        NoRawPkgQual -> Nothing

    res :: [LImportDecl GhcPs]
    res = [x | x <- hsmodImports xs
             , pkg x /= Just (StringLiteral NoSourceText (fsLit "hint") Nothing)
          ]

    prelude :: LImportDecl GhcPs
    prelude = noLocA $ simpleImportDecl preludeModuleName

    isPrelude :: LImportDecl GhcPs -> Bool
    isPrelude (L _ x) = unLoc (ideclName x) == preludeModuleName

    hasExplicitPrelude = any isPrelude res
    decls = [prelude | not hasExplicitPrelude] ++ res
    hasOpenPrelude = not hasExplicitPrelude || any isOpenPreludeDecl res

-- Test if two names in two scopes may be referring to the same
-- thing. This is the case if the names are equal and (1) denote a
-- builtin type or data constructor or (2) the intersection of the
-- candidate modules where the two names arise is non-empty.
scopeMatch :: (Scope, LocatedN RdrName) -> (Scope, LocatedN RdrName) -> Bool
scopeMatch (a, x) (b, y)
  | isSpecial x && isSpecial y = rdrNameStr x == rdrNameStr y
  | isSpecial x || isSpecial y = False
  | occNameFS (rdrNameOcc (unLoc x)) /= occNameFS (rdrNameOcc (unLoc y)) = False
  | L _ (Unqual _) <- x, L _ (Unqual _) <- y, scopeHasOpenPrelude a, scopeHasOpenPrelude b = True
  | otherwise = not (possModules a x `disjointOrd` possModules b y)

-- Given a name in a scope, and a new scope, create a name for the new
-- scope that will refer to the same thing. If the resulting name is
-- ambiguous, pick a plausible candidate.
scopeMove :: (Scope, LocatedN RdrName) -> Scope -> LocatedN RdrName
scopeMove (a, x@(fromQual -> Just name)) (Scope b entries _) = case imps of
  [] | -- If `possModules a x` includes Prelude, but `b` does not contain any module that may import `x`,
       -- then unqualify `x` and assume that it is from Prelude (#1298).
       any (\(L _ r) -> (fst <$> isQual_maybe r) == Just preludeModuleName) real -> unqual x
     | otherwise -> headDef x real
  imp:_ | all (\i -> ideclQualified i /= NotQualified) imps -> noLocA $ mkRdrQual (unLoc . fromMaybe (ideclName imp) $ firstJust ideclAs imps) name
        | otherwise -> unqual x
  where
    real :: [LocatedN RdrName]
    real = [noLocA $ mkRdrQual m name | m <- possModules a x]

    imps :: [ImportDecl GhcPs]
    imps = [unLoc i | r <- real, (i, e) <- zip b entries, possImportEntry e r /= NotImported]
scopeMove (_, x) _ = x

-- Calculate which modules a name could possibly lie in. If 'x' is
-- qualified but no imported element matches it, assume the user just
-- lacks an import.
-- 'prelude' is added to the result, unless we are certain which module a name is from (#1298).
possModules :: Scope -> LocatedN RdrName -> [ModuleName]
possModules (Scope _ entries _) x =
    [preludeModuleName | preludeModuleName `notElem` map fst res, not (any snd res)] ++ fmap fst res
  where
    res0, res :: [(ModuleName, Bool)]
    res0 = [ (ieModName e, isImported == Imported)
           | e <- entries, let isImported = possImportEntry e x, isImported /= NotImported ]

    res | isSpecial x = [(emptyModuleName, True)]
        | L _ (Qual modName _) <- x = [(modName, True) | null res0] ++ res0
        | otherwise = res0

-- Calculate which modules certainly bring 'x' into scope unqualified, namely
-- those imported with an explicit list naming it.
importedUnqualified :: Scope -> RdrName -> [ModuleName]
importedUnqualified (Scope _ entries _) x =
    [ieModName e | e <- entries, possImportEntry e (noLocA x) == Imported]

data IsImported = Imported | PossiblyImported | NotImported deriving (Eq)

possImportUnqual :: ImportListSpec -> Int -> IsImported
possImportUnqual ImportOpen _ = PossiblyImported
possImportUnqual (ImportHiding hidden) !u
  | IntSet.member u hidden = NotImported
  | otherwise = PossiblyImported
possImportUnqual (ImportExplicit named hasAll) !u
  | IntSet.member u named = Imported
  | hasAll = PossiblyImported
  | otherwise = NotImported
{-# INLINE possImportUnqual #-}

possImportEntry :: ImportEntry -> LocatedN RdrName -> IsImported
possImportEntry _ n | isSpecial n = NotImported
possImportEntry e (L _ (Qual modName x))
  | modName == ieModName e || ieAlias e == Just modName
  , possImportUnqual (ieList e) (uniqueOfFS (occNameFS x)) /= NotImported
  = Imported
  | otherwise = NotImported
possImportEntry e (L _ (Unqual x))
  | not (ieQualified e) = possImportUnqual (ieList e) (uniqueOfFS (occNameFS x))
  | otherwise = NotImported
possImportEntry _ _ = NotImported
{-# INLINE possImportEntry #-}
