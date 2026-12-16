{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ViewPatterns, PatternGuards, FlexibleContexts #-}
{-
    Find and match:

<TEST>
yes = 1:2:[] -- [1,2]
yes = ['h','e','l','l','o']
yes (1:2:[]) = 1 -- [1,2]
yes ['h','e'] = 1

-- [a]++b -> a : b, but only if not in a chain of ++'s
yes = [x] ++ xs -- x : xs
no = "x" ++ xs
no = [x] ++ xs ++ ys
no = xs ++ [x] ++ ys
yes = [if a then b else c] ++ xs -- (if a then b else c) : xs
yes = [1] : [2] : [3] : [4] : [5] : [] -- [[1], [2], [3], [4], [5]]
yes = if x == e then l2 ++ xs else [x] ++ check_elem xs -- x : check_elem xs
data Yes = Yes (Maybe [Char]) -- Maybe String
yes = y :: [Char] -> a -- String -> a
instance C [Char]
foo = [a b] ++ xs -- a b : xs
foo = [myexpr | True, a] -- [myexpr | a]
foo = [myexpr | False] -- []
foo = map f [x + 1 | x <- [1..10]] -- [f (x + 1) | x <- [1..10]]
foo = [x + 1 | x <- [1..10], feature] -- [x + 1 | feature, x <- [1..10]]
foo = [x + 1 | x <- [1..10], even x]
foo = [x + 1 | x <- [1..10], even x, dont_reorder_guards]
foo = [x + 1 | x <- [1..10], let y = even x, y]
foo = [x + 1 | x <- [1..10], let q = even 1, q] -- [x + 1 | let q = even 1, q, x <- [1..10]]
foo = [fooValue | Foo{..} <- y, fooField]
issue619 = [pkgJobs | Pkg{pkgGpd, pkgJobs} <- pkgs, not $ null $ C.condTestSuites pkgGpd]
{-# LANGUAGE MonadComprehensions #-}\
foo = [x | False, x <- [1 .. 10]] -- []
foo = [_ | x <- _, let _ = A{x}]
issue1039 = foo (map f [1 | _ <- []]) -- [f 1 | _ <- []]
{-# LANGUAGE OverloadedLists #-} \
issue114 = True:[]
</TEST>
-}

module Hint.List(listHint, listOverloadedListsOn, listCompOne, listDeclNonExpr, useCons, useList, isAppend, mkListIdea) where

import Control.Applicative
import Data.Generics.Uniplate.DataOnly
import Data.List.NonEmpty qualified as NE
import Data.List.Extra
import Data.Maybe
import Data.Tuple.Extra (second)
import Prelude

import Hint.Type(DeclHint,ModuleEx,Idea,suggest,ignore,substVars,toRefactSrcSpan,toSSA,modComments,firstDeclComments)

import Refact.Types hiding (SrcSpan)
import Refact.Types qualified as R

import GHC.Hs
import GHC.Types.SrcLoc
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader
import GHC.Data.FastString
import GHC.Builtin.Types

import GHC.Util
import GHC.Util.Traverse
import Language.Haskell.GhclibParserEx.GHC.Hs.Pat
import Language.Haskell.GhclibParserEx.GHC.Hs.Expr
import Language.Haskell.GhclibParserEx.GHC.Hs.Type
import Language.Haskell.GhclibParserEx.GHC.Hs.ExtendInstances
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader


listOverloadedListsOn :: ModuleEx -> Bool
listOverloadedListsOn modu =
  -- Comments appearing without a line-break before the first
  -- declaration in a module are now associated with the declaration
  -- not the module so to be safe, look also at `firstDeclComments
  -- modu` (https://gitlab.haskell.org/ghc/ghc/-/merge_requests/9517).
  "OverloadedLists" `elem` concatMap snd (languagePragmas (pragmas (modComments modu) ++ pragmas (firstDeclComments modu)))

listHint :: DeclHint
listHint _ modu = listDecl (listOverloadedListsOn modu)

listDecl :: Bool -> LHsDecl GhcPs -> [Idea]
listDecl overloadedListsOn x =
  revFast $
    let !acc1 = foldl' (listExpAndComp overloadedListsOn True False) [] (declTopExprs x)
     in listDeclNonExpr x acc1
  where
    revFast [] = []
    revFast [a] = [a]
    revFast xs = reverse xs

listDeclNonExpr :: LHsDecl GhcPs -> [Idea] -> [Idea]
listDeclNonExpr x !acc0 =
  let !acc1 = foldl' (flip (:)) acc0 (stringType x)
   in foldl' listPatL acc1 (declTopPats x)

plusPlusFS, colonFS, emptyListFS, mapFS, charFS :: FastString
plusPlusFS = fsLit "++"
colonFS = fsLit ":"
emptyListFS = fsLit "[]"
mapFS = fsLit "map"
charFS = fsLit "Char"

isUnqualVarFS :: FastString -> LHsExpr GhcPs -> Bool
isUnqualVarFS fs (L _ (HsVar _ (L _ (Unqual occ)))) = occNameFS occ == fs
isUnqualVarFS fs (L _ (HsVar _ (L _ (Exact nm)))) = occNameFS (nameOccName nm) == fs
isUnqualVarFS _ _ = False
{-# INLINE isUnqualVarFS #-}

-- Refer to https://github.com/ndmitchell/hlint/issues/775 for the
-- structure of 'listComp'.

listCompOne :: [Idea] -> LHsExpr GhcPs -> [Idea]
listCompOne !acc o@(L _ (HsDo _ ListComp (L _ stmts))) =
  foldl' (flip (:)) acc (listCompCheckGuards o ListComp stmts)
listCompOne !acc o@(L _ (HsDo _ MonadComp (L _ stmts))) =
  foldl' (flip (:)) acc (listCompCheckGuards o MonadComp stmts)
listCompOne !acc o@(L _ (HsApp _ (L _ (HsApp _ mp f)) (L _ (HsDo _ ctx (L _ stmts)))))
  | isCompCtx ctx, isUnqualVarFS mapFS mp = foldl' (flip (:)) acc (listCompCheckMap o mp f ctx stmts)
listCompOne !acc o@(L _ (OpApp _ f mp (L _ (HsDo _ ctx (L _ stmts)))))
  | isCompCtx ctx, isUnqualVarFS mapFS mp = foldl' (flip (:)) acc (listCompCheckMap o mp f ctx stmts)
listCompOne !acc _ = acc

isCompCtx :: HsDoFlavour -> Bool
isCompCtx ListComp = True
isCompCtx MonadComp = True
isCompCtx _ = False
{-# INLINE isCompCtx #-}

listCompCheckGuards :: LHsExpr GhcPs -> HsDoFlavour -> [ExprLStmt GhcPs] -> [Idea]
listCompCheckGuards o ctx stmts =
  let revs = NE.reverse $ NE.fromList stmts
      e@(L _ LastStmt{}) = NE.head revs -- In a ListComp, this is always last.
      xs = reverse (NE.tail revs) in
  list_comp_aux e xs
  where
    list_comp_aux e xs
      | "False" `elem` cons = [suggest "Short-circuited list comprehension" (reLoc o) (reLoc o') (suggestExpr o o')]
      | "True" `elem` cons = [suggest "Redundant True guards" (reLoc o) (reLoc o2) (suggestExpr o o2)]
      | moved, not (astListEq xs ys) = [suggest "Move guards forward" (reLoc o) (reLoc o3) (suggestExpr o o3)]
      | otherwise = []
      where
        (moved, ys) = moveGuardsForward xs
        o' = noLocA $ ExplicitList noAnn []
        remaining = filter ((/= Just "True") . qualCon) xs
        o2 = noLocA $ HsDo noAnn ctx (noLocA (remaining ++ [e]))
        o3 = noLocA $ HsDo noAnn ctx (noLocA $ ys ++ [e])
        cons = mapMaybe qualCon xs
        qualCon :: ExprLStmt GhcPs -> Maybe String
        qualCon (L _ (BodyStmt _ (L _ (HsVar _ (L _ x))) _ _)) = Just (occNameStr x)
        qualCon _ = Nothing

listCompCheckMap ::
  LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs -> HsDoFlavour -> [ExprLStmt GhcPs] -> [Idea]
listCompCheckMap o mp f ctx stmts  | varToStr mp == "map" =
    [suggest "Move map inside list comprehension" (reLoc o) (reLoc o2) (suggestExpr o o2)]
    where
      revs = NE.reverse $ NE.fromList stmts
      L _ (LastStmt _ body b s) = NE.head revs -- In a ListComp, this is always last.
      last = noLocA $ LastStmt noExtField (noLocA $ HsApp noExtField (paren f) (paren body)) b s
      o2 =noLocA $ HsDo noAnn ctx (noLocA $ reverse (NE.tail revs) ++ [last])

listCompCheckMap _ _ _ _ _ = []

suggestExpr :: LHsExpr GhcPs -> LHsExpr GhcPs -> [Refactoring R.SrcSpan]
suggestExpr o o2 = [Replace Expr (toSSA o) [] (unsafePrettyPrint o2)]

-- | Move guards forward past bindings that do not bind any variable they use.
--   Returns @(moved, result)@ where @moved@ is 'True' only if at least one
--   guard actually moved, avoiding expensive 'astListEq' pretty-printing when
--   nothing changed.
moveGuardsForward :: [ExprLStmt GhcPs] -> (Bool, [ExprLStmt GhcPs])
moveGuardsForward = second reverse . f False [] . reverse
  where
    f !moved guards (x@(L _ (BindStmt _ p _)) : xs)
      | null guards = second (x :) (f moved [] xs)
      | otherwise =
          let (move, stop) =
                if stmtHasWildcard x
                  then ([], guards)
                  else
                    let pvs = pvars p
                        -- See this code from 'RdrHsSyn.hs' (8.10.1):
                        --   plus_RDR, pun_RDR :: RdrName
                        --   plus_RDR = mkUnqual varName (fsLit "+") -- Hack
                        --   pun_RDR  = mkUnqual varName (fsLit "pun-right-hand-side")
                        ok = "pun-right-hand-side" `notElem` pvs
                     in if not ok
                          then ([], guards)
                          else span (\g -> pvs `disjoint` varss g) guards
              !moved' = moved || not (null move)
           in second ((reverse stop ++) . (x :)) (f moved' move xs)
    f !moved guards (x@(L _ BodyStmt{}):xs) = f moved (x:guards) xs
    f !moved guards (x@(L _ LetStmt{}):xs) = f moved (x:guards) xs
    f !moved guards xs = (moved, reverse guards ++ xs)

    stmtHasWildcard :: ExprLStmt GhcPs -> Bool
    stmtHasWildcard x = any hasPFieldsDotDot (universeBi x) || any isPFieldWildcard (universeBi x)

-- | Single strict pass checking both 'listExp' (use ':' / use list literal)
--   and 'listComp' across every expression in the tree.
listExpAndComp :: Bool -> Bool -> Bool -> [Idea] -> LHsExpr GhcPs -> [Idea]
listExpAndComp overloadedListsOn checkList b !acc orig =
  let !acc1 = listCompOne acc orig
   in if not checkList
        then foldlExprChildren (listExpAndComp overloadedListsOn False False) acc1 orig
        else case orig of
          L _ (HsPar _ inner) -> listExpAndComp overloadedListsOn True b acc1 inner
          _ ->
            case useCons b orig of
              Just (x2, subts, temp) ->
                let !acc2 = mkListIdea orig "Use :" x2 subts temp : acc1
                 in foldlExprChildren (listExpAndComp overloadedListsOn False False) acc2 orig
              Nothing
                | not overloadedListsOn
                , Just (x2, subts, temp) <- useList orig ->
                    let !acc2 = mkListIdea orig "Use list literal" x2 subts temp : acc1
                     in foldlExprChildren (listExpAndComp overloadedListsOn False False) acc2 orig
                | otherwise ->
                    let !b' = isAppend orig
                     in foldlExprChildren (listExpAndComp overloadedListsOn True b') acc1 orig

mkListIdea :: LHsExpr GhcPs -> String -> LHsExpr GhcPs -> [(String, R.SrcSpan)] -> String -> Idea
mkListIdea x name x2 subts temp = suggest name (reLoc x) (reLoc x2) [Replace Expr (toSSA x) subts temp]
{-# INLINE mkListIdea #-}

listPatL :: [Idea] -> LPat GhcPs -> [Idea]
listPatL !acc x =
  case usePList x of
    Just (x2, subts, temp) -> suggest "Use list literal pattern" (reLoc x) (reLoc x2) [Replace Pattern (toSSA x) subts temp] : acc
    Nothing -> foldlPatChildren listPatL acc x

isAppend :: LHsExpr GhcPs -> Bool
isAppend (fromParen -> L _ (OpApp _ _ op _)) = isUnqualVarFS plusPlusFS op
isAppend (fromParen -> L _ (HsApp _ (L _ (HsApp _ op _)) _)) = isUnqualVarFS plusPlusFS op
isAppend _ = False
{-# INLINE isAppend #-}

usePList :: LPat GhcPs -> Maybe (LPat GhcPs, [(String, R.SrcSpan)], String)
usePList p0 = case stripPPar p0 of
  L _ (ConPat _ (L _ r) (InfixCon a b))
    | occNameFS (rdrNameOcc r) == colonFS -> finish (a, b)
  L _ (ConPat _ (L _ r) (PrefixCon _ [a, b]))
    | occNameFS (rdrNameOcc r) == colonFS -> finish (a, b)
  _ -> Nothing
  where
    stripPPar (L _ (ParPat _ x)) = stripPPar x
    stripPPar x = x

    finish (a0, b0) = case substVars of
      ident : cs ->
        fmap
          ((\(e, s) ->
              (noLocA (ListPat noAnn e)
              , map (fmap toRefactSrcSpan . fst) s
              , unsafePrettyPrint (noLocA $ ListPat noAnn (map snd s) :: LPat GhcPs))
           ) . unzip)
          (((a0, g ident a0) :) <$> f cs b0)
      [] -> Nothing

    f _ (stripPPar -> L _ (ListPat _ [])) = Just []
    f _ x | patToStr x == "[]" = Just []
    f (ident:cs) (stripPPar -> L _ (ConPat _ (L _ r) (InfixCon a b)))
      | occNameFS (rdrNameOcc r) == colonFS = ((a, g ident a) :) <$> f cs b
    f (ident:cs) (stripPPar -> L _ (ConPat _ (L _ r) (PrefixCon _ [a, b])))
      | occNameFS (rdrNameOcc r) == colonFS = ((a, g ident a) :) <$> f cs b
    f _ _ = Nothing

    g :: String -> LPat GhcPs -> ((String, SrcSpan), LPat GhcPs)
    g s (locA . getLoc -> loc) = ((s, loc), noLocA $ VarPat noExtField (noLocA $ mkVarUnqual (fsLit s)))

useList :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs, [(String, R.SrcSpan)], String)
useList e0 = case e0 of
  L _ (OpApp _ a op b) | isUnqualVarFS colonFS op -> finish (a, b)
  L _ (HsApp _ (L _ (HsApp _ op a)) b) | isUnqualVarFS colonFS op -> finish (a, b)
  _ -> Nothing
  where
    finish (a0, b0) = case substVars of
      ident : cs ->
        fmap
          ((\(e, s) ->
              (noLocA (ExplicitList noAnn e)
              , map (fmap toSSA) s
              , unsafePrettyPrint (noLocA $ ExplicitList noAnn (map snd s) :: LHsExpr GhcPs))
           ) . unzip)
          (((a0, g ident a0) :) <$> f cs b0)
      [] -> Nothing

    f _ x | isUnqualVarFS emptyListFS x = Just []
    f (ident:cs) (fromParen -> L _ (OpApp _ a op b))
      | isUnqualVarFS colonFS op = ((a, g ident a) :) <$> f cs b
    f (ident:cs) (fromParen -> L _ (HsApp _ (L _ (HsApp _ op a)) b))
      | isUnqualVarFS colonFS op = ((a, g ident a) :) <$> f cs b
    f _ _ = Nothing

    g :: String -> LHsExpr GhcPs -> (String, LHsExpr GhcPs)
    g s p = (s, L (getLoc p) (unLoc $ strToVar s))

useCons :: Bool -> LHsExpr GhcPs -> Maybe (LHsExpr GhcPs, [(String, R.SrcSpan)], String)
useCons False e = case e of
  L _ (OpApp _ x op y) | isUnqualVarFS plusPlusFS op -> check x y
  L _ (HsApp _ (L _ (HsApp _ op x)) y) | isUnqualVarFS plusPlusFS op -> check x y
  _ -> Nothing
  where
    check x y
      | Just (newX, tplX, spanX) <- f x
      , not (isAppend y) =
          Just (gen newX y
               , [("x", spanX), ("xs", toSSA y)]
               , unsafePrettyPrint $ gen tplX (strToVar "xs")
               )
      | otherwise = Nothing

    f :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs, LHsExpr GhcPs, R.SrcSpan)
    f (L _ (ExplicitList _ [x]))
      | isAtom x || isApp x = Just (x, strToVar "x", toSSA x)
      | otherwise = Just (addParen x, addParen (strToVar "x"), toSSA x)
    f _ = Nothing

    gen :: LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs
    gen x = noLocA . OpApp noExtField x (noLocA (HsVar noExtField (noLocA consDataCon_RDR)))
useCons _ _ = Nothing

typeString :: LHsType GhcPs
typeString =
  noLocA $ HsTyVar noAnn NotPromoted (noLocA (mkVarUnqual (fsLit "String")))

stringType :: LHsDecl GhcPs -> [Idea]
stringType d@(L _ x) = case x of
  InstD _ ClsInstD{cid_inst = ci} -> concatMap g (clsInstBodyTypes ci)
  _ -> concatMap g (declTopTypes d)
  where
    g :: LHsType GhcPs -> [Idea]
    g (fromTyParen -> ty)
      | not (hasListChar ty) = []
      | otherwise =
          let rs = [Replace Type (toSSA t) [] "String" | t <- typeUniverse ty, isListChar t]
           in [ignore "Use String" (reLoc ty) (reLoc (transform f ty)) rs]
      where
        f t = if isListChar t then typeString else t

    hasListChar :: LHsType GhcPs -> Bool
    hasListChar t
      | isListChar t = True
      | otherwise = foldlTypeChildren (\acc c -> acc || hasListChar c) False t

-- | Whether a type is @[Char]@. This is what comparing with 'astEq' against
--   @[Char]@ finds, without rendering both types: 'astEq' ignores locations
--   and annotations, and shows a name by its text alone.
isListChar :: LHsType GhcPs -> Bool
isListChar (L _ (HsListTy _ (L _ (HsTyVar _ NotPromoted (L _ (Unqual name)))))) = occNameFS name == charFS
isListChar _ = False
