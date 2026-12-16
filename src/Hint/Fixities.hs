{-

Raise a warning if you have redundant brackets in nested infix expressions.

<TEST>
yes = 1 + (2 * 3) -- @Ignore 1 + 2 * 3
yes = (2 * 3) + 1 -- @Ignore 2 * 3 + 1
no = (1 + 2) * 3
no = 3 * (1 + 2)
no = 1 + 2 * 3
no = 2 * 3 + 1
yes = (a >>= f) >>= g -- @Ignore a >>= f >>= g
no = (a >>= \x -> b) >>= g
</TEST>
-}

{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}

module Hint.Fixities(fixitiesHint) where

import Hint.Type(DeclHint,Idea(..),rawIdea,toSSA)
import Config.Type
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import GHC.Util.Traverse (declTopExprs, foldlExprChildren)
import Refact.Types

import GHC.Data.FastString (fsLit, uniqueOfFS)
import GHC.Types.Fixity(compareFixity)
import Fixity
import GHC.Hs
import GHC.Util
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable
import GHC.Types.SrcLoc
import GHC.Types.Name.Reader
import GHC.Types.Name.Occurrence

fixitiesHint :: [Setting] -> DeclHint
fixitiesHint settings = \_ _ x ->
  revFast $ List.foldl' (infixBracket fixities) [] (declTopExprs x)
   where
     revFast [] = []
     revFast [a] = [a]
     revFast xs = reverse xs
     !fixities =
       IntMap.union
         (IntMap.fromListWith (\_ old -> old) [toEntry (toFixity fx) | Infix fx <- settings])
         defaultFixityMap
     toEntry (name, fx) = (uniqueOfFS (fsLit name), fx)

defaultFixityMap :: IntMap Fixity
defaultFixityMap = IntMap.fromList [(uniqueOfFS (fsLit name), fx) | (name, fx) <- toFixity <$> defaultFixities]

infixBracket :: IntMap Fixity -> [Idea] -> LHsExpr GhcPs -> [Idea]
infixBracket fixities = go
  where
    msg = "Redundant bracket due to operator fixities"

    go :: [Idea] -> LHsExpr GhcPs -> [Idea]
    go !acc o@(L loc (OpApp ext l op@(L _ (HsVar _ (L _ (Unqual p)))) r)) =
      let !acc1 = checkChild 0 o (\x -> L loc (OpApp ext x op r)) p l acc
          !acc2 = go acc1 l
          !acc3 = checkChild 2 o (L loc . OpApp ext l op) p r acc2
       in go acc3 r
    go !acc o = foldlExprChildren go acc o

    checkChild :: Int -> LHsExpr GhcPs -> (LHsExpr GhcPs -> LHsExpr GhcPs) -> OccName -> LHsExpr GhcPs -> [Idea] -> [Idea]
    checkChild i o gen p v !acc
      | Just x <- remParen v
      , redundantInfixBracket fixities i p x
      = rawIdea Ignore msg (locA (getLoc v)) (unsafePrettyPrint o)
          (Just (unsafePrettyPrint (gen x))) [] [Replace (findType v) (toSSA v) [("x", toSSA x)] "x"] : acc
      | otherwise = acc

redundantInfixBracket :: IntMap Fixity -> Int -> OccName -> LHsExpr GhcPs -> Bool
redundantInfixBracket fixities i p (L _ (OpApp _ _ (L _ (HsVar _ (L _ (Unqual c)))) (L _ cr))) =
    let (lop, rop)
            | i == 0 = (c, p)
            | otherwise = (p, c)
    in
    case compareFixity <$> IntMap.lookup (uniqueOfFS (occNameFS lop)) fixities
                       <*> IntMap.lookup (uniqueOfFS (occNameFS rop)) fixities of
    Just (False, r)
        | i == 0 -> not (needParenAsChild cr || r)
        | otherwise -> r
    _ -> False
redundantInfixBracket _ _ _ _ = False

needParenAsChild :: HsExpr p -> Bool
needParenAsChild HsLet{} = True
needParenAsChild HsDo{} = True
needParenAsChild HsLam{} = True
needParenAsChild HsCase{} = True
needParenAsChild HsIf{} = True
needParenAsChild _ = False
