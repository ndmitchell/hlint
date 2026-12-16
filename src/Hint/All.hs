{-# LANGUAGE BangPatterns #-}

module Hint.All(
    Hint(..), ModuHint,
    resolveHints, hintRules, builtinHints, builtinHintsWith, allBuiltinHints, allBuiltinHintsWith
    ) where

import Data.Monoid
import Config.Type
import Data.Either
import Data.List.Extra
import Data.Maybe (fromMaybe)
import GHC.Hs
import GHC.Types.SrcLoc (GenLocated(..))
import GHC.Util.HsDecl (declName)
import GHC.Util.Traverse (declTopExprs, foldlExprChildren)
import Hint.Type
import Timing
import Util
import Prelude

import Hint.Match
import Hint.List
import Hint.ListRec
import Hint.Monad
import Hint.Lambda
import Hint.Bracket
import Hint.Fixities
import Hint.Naming
import Hint.Negation
import Hint.Pattern
import Hint.Import
import Hint.Export
import Hint.Pragma
import Hint.Restrict
import Hint.Extensions
import Hint.Duplicate
import Hint.Comment
import Hint.Unsafe
import Hint.NewType
import Hint.Smell
import Hint.NumLiteral
import Hint.Stutter

-- | A list of the builtin hints wired into HLint.
--   This list is likely to grow over time.
data HintBuiltin =
    HintList | HintListRec | HintMonad | HintLambda | HintFixities | HintNegation |
    HintBracket | HintNaming | HintPattern | HintImport | HintExport |
    HintPragma | HintExtensions | HintUnsafe | HintDuplicate | HintRestrict |
    HintComment | HintNewType | HintSmell | HintNumLiteral | HintStutter
    deriving (Show,Eq,Ord,Bounded,Enum)

-- See https://github.com/ndmitchell/hlint/issues/1150 - Duplicate is too slow
-- and doesn't provide much value anyway.
issue1150 = True

builtin :: HintBuiltin -> Hint
builtin x = case x of
    HintLambda     -> decl lambdaHint
    HintImport     -> modu importHint
    HintExport     -> modu exportHint
    HintComment    -> modu commentHint
    HintPragma     -> modu pragmaHint
    HintDuplicate  -> if issue1150 then mempty else mods duplicateHint
    HintRestrict   -> mempty{hintModule=restrictHint}
    HintList       -> decl listHint
    HintNewType    -> decl newtypeHint
    HintUnsafe     -> decl unsafeHint
    HintListRec    -> decl listRecHint
    HintNaming     -> decl namingHint
    HintBracket    -> decl bracketHint
    HintFixities   -> mempty{hintDecl=fixitiesHint}
    HintNegation   -> decl negationParensHint
    HintSmell      -> mempty{hintDecl=smellHint,hintModule=smellModuleHint}
    HintPattern    -> decl patternHint
    HintMonad      -> decl monadHint
    HintExtensions -> modu extensionsHint
    HintNumLiteral -> decl numLiteralHint
    HintStutter    -> decl stutterHint
    where
        wrap = timed "Hint" (drop 4 $ show x) . forceList
        decl f = mempty{hintDecl=const $ \a b -> let g = f a b in wrap . g}
        modu f = mempty{hintModule=const $ \a b -> wrap $ f a b}
        mods f = mempty{hintModules=const $ wrap . f}

-- | A list of builtin hints, currently including entries such as @\"List\"@ and @\"Bracket\"@.
-- | Like 'builtin', with the run's settings already applied to hints that
--   index settings (restrict, fixities, smell) so that index is shared across
--   all modules in a run.
builtinWith :: [Setting] -> HintBuiltin -> Hint
builtinWith settings x = case x of
    HintRestrict -> let f = restrictHint settings in mempty{hintModule = const f}
    HintFixities -> let f = fixitiesHint settings in mempty{hintDecl = const f}
    HintSmell    -> let fd = smellHint settings; fm = smellModuleHint settings in mempty{hintDecl = const fd, hintModule = const fm}
    _            -> builtin x

builtinHints :: [(String, Hint)]
builtinHints = [(drop 4 $ show h, builtin h) | h <- enumerate]

-- | Like 'builtinHints', with the run's settings pre-applied.
builtinHintsWith :: [Setting] -> [(String, Hint)]
builtinHintsWith settings = [(drop 4 $ show h, builtinWith settings h) | h <- enumerate]

fusedBuiltinNames :: [String]
fusedBuiltinNames = ["List", "Monad", "Lambda", "Negation", "Bracket", "NumLiteral"]

allBuiltinHints :: [String] -> [Hint]
allBuiltinHints = allBuiltinHintsWith []

-- | Resolve a list of requested builtin hint names with settings pre-applied.
--   When all six expression-walking builtins (@List@, @Monad@, @Lambda@,
--   @Negation@, @Bracket@, @NumLiteral@) are enabled, runs them in a single
--   fused AST traversal per declaration instead of six separate traversals.
allBuiltinHintsWith :: [Setting] -> [String] -> [Hint]
allBuiltinHintsWith settings names
  | all (`elem` names) fusedBuiltinNames =
      fusedHint : [resolveOne n | n <- names, n `notElem` fusedBuiltinNames]
  | otherwise = map resolveOne names
  where
    builtins = builtinHintsWith settings
    resolveOne x = fromMaybe (error $ "Unknown builtin hints: HLint.Builtin." ++ x) $ lookup x builtins
    fusedHint = mempty{hintDecl = const $ \scope modu ->
      let g = fusedExprDeclHint scope modu
       in timed "Hint" "Expr hints (fused)" . forceList . g}

-- | Single-pass fused declaration hint combining the expression traversals of
--   'Hint.List', 'Hint.Monad', 'Hint.Lambda', 'Hint.Negation', 'Hint.Bracket',
--   and 'Hint.NumLiteral' into one 'declTopExprs' + 'foldlExprChildren' walk.
fusedExprDeclHint :: DeclHint
fusedExprDeclHint scope modu =
  let overloadedListsOn = listOverloadedListsOn modu
      numLitOn = numLiteralEnabled modu
   in \d ->
        let !dName = declName d
            !annOrSplice = isAnnOrSpliceDecl d
            !topEs = declTopExprs d
            !accExpr =
              foldl'
                (\acc e -> walkExpr overloadedListsOn numLitOn (not annOrSplice) dName Nothing False 0 e Nothing True False 0 acc e)
                []
                topEs
            !accBrAnn =
              if annOrSplice
                then foldl' (flip (:)) accExpr (bracketHint scope modu d)
                else bracketDeclNonExpr d accExpr
            !accList = listDeclNonExpr d accBrAnn
            !accAll = foldl' (flip (:)) accList (lambdaDeclBinds d)
         in revFast accAll
  where
    revFast [] = []
    revFast [a] = [a]
    revFast xs = reverse xs

    walkExpr
      :: Bool -- overloadedListsOn
      -> Bool -- numLitOn
      -> Bool -- bracketOn
      -> Maybe String -- declName (for Monad)
      -> Maybe (LHsExpr GhcPs) -- parentDo (for Monad)
      -> Bool -- hasParent
      -> Int -- parentIdx
      -> LHsExpr GhcPs -- parentExpr (valid when hasParent)
      -> Maybe (LHsExpr GhcPs) -- lambdaParent
      -> Bool -- listCheck
      -> Bool -- listB (in append)
      -> Int -- skipBrDepth (HsPar layers already stripped by Bracket)
      -> [Idea]
      -> LHsExpr GhcPs
      -> [Idea]
    walkExpr overloadedListsOn numLitOn !bracketOn declNm parentDo !hasParent !pIdx pExpr lamParent !listCheck !listB !skipBr !acc orig@(L _ e) =
      case e of
        -- Fast leaves with zero children and zero hints:
        HsVar{} -> acc
        HsLit{} -> acc
        HsUnboundVar{} -> acc
        HsOverLabel{} -> acc
        HsIPVar{} -> acc
        HsProjection{} -> acc

        -- Numeric literals: only NumLiteral, zero children.
        HsOverLit{} ->
          if numLitOn then suggestUnderscore acc orig else acc

        -- Parenthesized expressions: Lambda (Use section), Bracket, transparent to List.
        HsPar _ inner ->
          let !acc1 = pushList acc (lambdaExp lamParent orig)
              (!acc2, !nextSkipBr)
                | not bracketOn = (acc1, 0)
                | skipBr > 0 = (acc1, skipBr - 1)
                | otherwise = case bracketExprParCheck True hasParent pIdx pExpr orig of
                    Just (depth, i) -> (i : acc1, depth - 1)
                    Nothing -> (acc1, 0)
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) listCheck listB nextSkipBr acc2 inner

        -- Unary negation: only Negation, single child.
        NegApp _ inner _ ->
          let !acc1 = negatedOp acc orig
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) listCheck False 0 acc1 inner

        -- Function application: List, Monad, Bracket (Redundant section).
        HsApp _ a b ->
          let !acc1 = listCompOne acc orig
              (!acc2, !nextListCheck, !nextListB) = checkListNode acc1 orig
              !acc3 = pushList acc2 (monadExp declNm parentDo mParent orig)
              !acc4 = if bracketOn then dollarOne orig acc3 else acc3
              !acc5 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) nextListCheck nextListB 0 acc4 a
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 1 orig (Just orig) nextListCheck nextListB 0 acc5 b

        -- Operator application: List, Monad, Bracket (dollarOne).
        OpApp _ a op b ->
          let !acc1 = listCompOne acc orig
              (!acc2, !nextListCheck, !nextListB) = checkListNode acc1 orig
              !acc3 = pushList acc2 (monadExp declNm parentDo mParent orig)
              !acc4 = if bracketOn then dollarOne orig acc3 else acc3
              !acc5 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) nextListCheck nextListB 0 acc4 a
              !acc6 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 1 orig (Just orig) nextListCheck nextListB 0 acc5 op
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 2 orig (Just orig) nextListCheck nextListB 0 acc6 b

        -- Lambda: only Lambda on node, then recurse children.
        HsLam{} ->
          let !acc1 = pushList acc (lambdaExp lamParent orig)
           in walkKids parentDo listCheck False acc1 orig

        -- Do / MDo / ListComp / MonadComp: List (comp), Monad (do).
        HsDo{} ->
          let !acc1 = listCompOne acc orig
              !acc2 = pushList acc1 (monadExp declNm parentDo mParent orig)
           in walkKids (Just orig) listCheck False acc2 orig

        -- Common multi-child expressions with zero node-level hints:
        HsIf _ c t f ->
          let !acc1 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) listCheck False 0 acc c
              !acc2 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 1 orig (Just orig) listCheck False 0 acc1 t
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 2 orig (Just orig) listCheck False 0 acc2 f

        SectionL _ a b ->
          let !acc1 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) listCheck False 0 acc a
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 1 orig (Just orig) listCheck False 0 acc1 b

        SectionR _ a b ->
          let !acc1 = walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) listCheck False 0 acc a
           in walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 1 orig (Just orig) listCheck False 0 acc1 b

        HsGetField _ a _ ->
          walkExpr overloadedListsOn numLitOn bracketOn declNm parentDo True 0 orig (Just orig) listCheck False 0 acc a

        -- All other constructors: zero node-level hints, walk children once.
        _ -> walkKids parentDo listCheck False acc orig
      where
        mParent = if hasParent then Just (pIdx, pExpr) else Nothing

        pushList a [] = a
        pushList a xs = foldl' (flip (:)) a xs
        {-# INLINE pushList #-}

        checkListNode a o
          | not listCheck = (a, False, False)
          | Just (x2, subts, temp) <- useCons listB o =
              (mkListIdea o "Use :" x2 subts temp : a, False, False)
          | not overloadedListsOn
          , Just (x2, subts, temp) <- useList o =
              (mkListIdea o "Use list literal" x2 subts temp : a, False, False)
          | otherwise = (a, True, isAppend o)
        {-# INLINE checkListNode #-}

        walkKids nextDo nextLC nextLB a0 o =
          snd $
            foldlExprChildren
              (\(!i, !a) c -> (i + 1, walkExpr overloadedListsOn numLitOn bracketOn declNm nextDo True i o (Just o) nextLC nextLB 0 a c))
              (0 :: Int, a0)
              o
        {-# INLINE walkKids #-}

-- | Transform a list of 'HintBuiltin' or 'HintRule' into a 'Hint'.
resolveHints :: [Either HintBuiltin HintRule] -> Hint
resolveHints xs =
  mconcat $ mempty{hintDecl=const $ readMatch rights} : map builtin (nubOrd lefts)
  where (lefts,rights) = partitionEithers xs

-- | Transform a list of 'HintRule' into a 'Hint'.
hintRules :: [HintRule] -> Hint
hintRules = resolveHints . map Right
