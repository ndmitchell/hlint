{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase, ScopedTypeVariables #-}

{-
    Suggest removal of unnecessary extensions
    i.e. They have {-# LANGUAGE RecursiveDo #-} but no mdo keywords
<TEST>
{-# LANGUAGE Arrows #-} \
f = id --
{-# LANGUAGE RebindableSyntax #-} \
f = id
{-# LANGUAGE RebindableSyntax, ParallelListComp, ImplicitParams #-} \
f = [(a,c) | a <- b | c <- d] -- {-# LANGUAGE RebindableSyntax, ParallelListComp #-}
{-# LANGUAGE EmptyDataDecls #-} \
data Foo
{-# LANGUAGE TemplateHaskell #-} \
$(deriveNewtypes typeInfo)
{-# LANGUAGE TemplateHaskell #-} \
main = foo ''Bar --
{-# LANGUAGE QuasiQuotes, TemplateHaskell #-} \
f x = x + [e| x + 1 |] + [foo| x + 1 |] -- {-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE PatternGuards #-} \
test = case x of _ | y <- z -> w
{-# LANGUAGE TemplateHaskell,EmptyDataDecls #-} \
$(fmap return $ dataD (return []) (mkName "Void") [] [] [])
{-# LANGUAGE RecursiveDo #-} \
main = mdo x <- y; return y
{-# LANGUAGE RecursiveDo #-} \
main = do {rec {x <- return 1}; print x}
{-# LANGUAGE ImplicitParams, BangPatterns #-} \
sort :: (?cmp :: a -> a -> Bool) => [a] -> [a] \
sort !f = undefined
{-# LANGUAGE KindSignatures #-} \
data Set (cxt :: * -> *) a = Set [a]
{-# LANGUAGE BangPatterns #-} \
foo x = let !y = x in y
{-# LANGUAGE BangPatterns #-} \
data Foo = Foo !Int --
{-# LANGUAGE TypeOperators #-} \
data (<+>) a b = Foo a b
{-# LANGUAGE TypeOperators #-} \
data Foo a b = a :+ b --
{-# LANGUAGE TypeOperators #-} \
type (<+>) a b = Foo a b
{-# LANGUAGE TypeOperators #-} \
type Foo a b = a :+ b
{-# LANGUAGE TypeOperators, TypeFamilies #-} \
type family Foo a b :: Type where Foo a b = a :+ b
{-# LANGUAGE TypeOperators, TypeFamilies #-} \
type family Foo a b :: Type where Foo a b = (<+>) a b -- {-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators, TypeFamilies #-} \
class Foo a where data (<+>) a
{-# LANGUAGE TypeOperators, TypeFamilies #-} \
class Foo a where foo :: a -> Int <+> Bool
{-# LANGUAGE TypeOperators #-} \
class (<+>) a where
{-# LANGUAGE TypeOperators #-} \
foo :: Int -> Double <+> Bool \
foo x = y
{-# LANGUAGE TypeOperators #-} \
foo :: Int -> (<+>) Double Bool \
foo x = y --
{-# LANGUAGE TypeOperators #-} \
(<+>) :: Int -> Int -> Int \
x <+> y = x + y --
{-# LANGUAGE RecordWildCards #-} \
record field = Record{..}
{-# LANGUAGE RecordWildCards #-} \
record = 1 -- @Note may require `{-# LANGUAGE DisambiguateRecordFields #-}` adding to the top of the file
{-# LANGUAGE RecordWildCards #-} \
{-# LANGUAGE DisambiguateRecordFields #-} \
record = 1 -- @NoNote
{-# LANGUAGE UnboxedTuples #-} \
record = 1 --
{-# LANGUAGE TemplateHaskell #-} \
foo
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveDataTypeable #-} \
record = 1 --
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveDataTypeable #-} \
newtype Foo = Foo Int deriving Data -- {-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveDataTypeable #-} \
data Foo = Foo Int deriving Data -- {-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveDataTypeable #-} \
newtype Foo = Foo Int deriving Class -- {-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE GeneralizedNewtypeDeriving, DeriveDataTypeable #-} \
data Foo = Foo Int deriving Class --
{-# LANGUAGE DeriveFunctor #-} \
data Foo = Foo Int deriving Functor
{-# LANGUAGE DeriveFunctor #-} \
newtype Foo = Foo Int deriving Functor
{-# LANGUAGE GeneralizedNewtypeDeriving #-} \
newtype Foo = Foo Int deriving Functor
{-# LANGUAGE GeneralizedNewtypeDeriving #-} \
newtype Foo = Foo Int deriving Data --
{-# LANGUAGE DeriveFunctor, GeneralizedNewtypeDeriving, StandaloneDeriving #-} \
deriving instance Functor Bar
{-# LANGUAGE DeriveFunctor, GeneralizedNewtypeDeriving, StandaloneDeriving #-} \
deriving instance Show Bar -- {-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE DeriveGeneric, GeneralizedNewtypeDeriving #-} \
newtype Micro = Micro Int deriving Generic -- {-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveGeneric, TypeFamilies #-} \
data family Bar a; data instance Bar Foo = Foo deriving Generic
{-# LANGUAGE GeneralizedNewtypeDeriving #-} \
instance Class Int where {newtype MyIO a = MyIO a deriving NewClass}
{-# LANGUAGE UnboxedTuples #-} \
f :: Int -> (# Int, Int #)
{-# LANGUAGE UnboxedTuples #-} \
f :: x -> (x, x); f x = (x, x) --
{-# LANGUAGE UnboxedTuples #-} \
f x = case x of (# a, b #) -> a
{-# LANGUAGE GeneralizedNewtypeDeriving,UnboxedTuples #-} \
newtype T m a = T (m a) deriving (PrimMonad)
{-# LANGUAGE InstanceSigs #-} \
instance Eq a => Eq (T a) where \
  (==) :: T a -> T a -> Bool \
  (==) (T x) (T y) = x==y
{-# LANGUAGE InstanceSigs #-} \
instance Eq a => Eq (T a) where \
  (==) (T x) (T y) = x==y --
{-# LANGUAGE DefaultSignatures #-} \
class Val a where; val :: a --
{-# LANGUAGE DefaultSignatures #-} \
class Val a where; val :: a; default val :: Int
{-# LANGUAGE TypeApplications #-} \
foo = id --
{-# LANGUAGE TypeApplications #-} \
foo = id @Int
{-# LANGUAGE TypeApplications #-} \
x :: Typeable b => TypeRep @Bool b
{-# LANGUAGE LambdaCase #-} \
foo = id --
{-# LANGUAGE LambdaCase #-} \
foo = \case () -> ()
{-# LANGUAGE NumDecimals #-} \
foo = 12.3e2
{-# LANGUAGE NumDecimals #-} \
foo = id --
{-# LANGUAGE NumDecimals #-} \
foo = 12.345e2 --
{-# LANGUAGE TupleSections #-} \
main = map (,1,2) xs
{-# LANGUAGE TupleSections #-} \
main = id --
{-# LANGUAGE OverloadedStrings #-} \
main = "test"
{-# LANGUAGE OverloadedStrings #-} \
main = id --
{-# LANGUAGE OverloadedLists #-} \
main = []
{-# LANGUAGE OverloadedLists #-} \
main = [1]
{-# LANGUAGE OverloadedLists #-} \
main [1] = True
{-# LANGUAGE OverloadedLists #-} \
main = id --
{-# LANGUAGE OverloadedLabels #-} \
main = #foo
{-# LANGUAGE OverloadedLabels #-} \
main = id --
{-# LANGUAGE DeriveAnyClass #-} \
main = id --
{-# LANGUAGE DeriveAnyClass #-} \
data Foo = Foo deriving Bob
{-# LANGUAGE DeriveAnyClass #-} \
data Foo a = Foo a deriving (Eq,Data,Functor) --
{-# LANGUAGE MagicHash #-} \
foo# = id
{-# LANGUAGE MagicHash #-} \
main = "foo"#
{-# LANGUAGE MagicHash #-} \
main = 5#
{-# LANGUAGE MagicHash #-} \
main = 'a'#
{-# LANGUAGE MagicHash #-} \
main = 5.6#
{-# LANGUAGE MagicHash #-} \
foo = id --
{-# LANGUAGE GeneralizedNewtypeDeriving #-} \
newtype X = X Int deriving newtype Show
{-# LANGUAGE EmptyCase #-} \
main = case () of {}
{-# LANGUAGE EmptyCase #-} \
main = case () of x -> x --
{-# LANGUAGE EmptyCase #-} \
main = case () of x -> x --
{-# LANGUAGE PolyKinds, KindSignatures #-} -- {-# LANGUAGE PolyKinds #-}
{-# LANGUAGE PolyKinds, KindSignatures #-} \
data Set (cxt :: * -> *) a = Set [a] -- @Note Extension KindSignatures is implied by PolyKinds
{-# LANGUAGE QuasiQuotes, OverloadedStrings #-} \
main = putStrLn [f|{T.intercalate "blah" []}|]
{-# LANGUAGE NamedFieldPuns #-} \
foo = x{bar}
{-# LANGUAGE PatternSynonyms #-} \
module Foo (pattern Bar) where x = 42
{-# LANGUAGE PatternSynonyms #-} \
import Foo (pattern Bar); x = 42
{-# LANGUAGE PatternSynonyms #-} \
pattern Foo s <- Bar s _ where Foo s = Bar s s
{-# LANGUAGE PatternSynonyms #-} \
x = 42 --
{-# LANGUAGE MultiWayIf #-} \
x = if | b1 -> v1 | b2 -> v2 | otherwise -> v3
{-# LANGUAGE MultiWayIf #-} \
x = if b1 then v1 else if b2 then v2 else v3 --
static = 42
{-# LANGUAGE NamedFieldPuns #-} \
foo Foo{x} = x
{-# LANGUAGE NamedFieldPuns #-} \
foo = Foo{x}
{-# LANGUAGE NamedFieldPuns #-} \
foo = bar{x}
{-# LANGUAGE NamedFieldPuns #-} --
{-# LANGUAGE NumericUnderscores #-} \
lessThanPi = (< 3.141_592_653_589_793)
{-# LANGUAGE NumericUnderscores #-} \
oneMillion = 0xf4__240
{-# LANGUAGE NumericUnderscores #-} \
avogadro = 6.022140857e+23 --
{-# LANGUAGE StaticPointers #-} \
static = 42 --
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE Trustworthy, NamedFieldPuns #-} -- {-# LANGUAGE Trustworthy #-}
{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE NoStarIsType, ExplicitNamespaces #-} \
import GHC.TypeLits(KnownNat, type (+), type (*))
{-# LANGUAGE LambdaCase, MultiWayIf, NoRebindableSyntax #-} \
foo = \case True -> 3 -- {-# LANGUAGE LambdaCase, NoRebindableSyntax #-}
{-# LANGUAGE ImportQualifiedPost #-} \
import Control.Monad qualified as CM
{-# LANGUAGE ImportQualifiedPost #-} \
import qualified Control.Monad as CM hiding (mapM) \
import Data.Foldable -- @NoRefactor: refactor only works when using GHC 8.10
{-# LANGUAGE StandaloneKindSignatures #-} \
type T :: (k -> Type) -> k -> Type \
data T m a = MkT (m a) (T Maybe (m a))
{-# LANGUAGE NoMonomorphismRestriction, NamedFieldPuns #-} \
main = 1 -- @Note Extension NamedFieldPuns is not used
{-# LANGUAGE FunctionalDependencies #-} \
class HasField x r a | x r -> a
{-# LANGUAGE OverloadedRecordDot #-} \
f x = x.foo
{-# LANGUAGE OverloadedRecordDot #-} \
f x = x . foo -- @NoRefactor: refactor requires GHC >= 9.2.1
{-# LANGUAGE OverloadedRecordDot #-} \
f = (.foo)
{-# LANGUAGE OverloadedRecordDot #-} \
f = (. foo) -- @NoRefactor: refactor requires GHC >= 9.2.1
{-# LANGUAGE TemplateHaskellQuotes #-} \
foo = [|| x ||]
{-# LANGUAGE TemplateHaskell #-} \
foo = $bar
{-# LANGUAGE TemplateHaskell #-} \
foo = $$typedExpressionSplice
{-# LANGUAGE TypeData # -} \
type data Nat = Zero | Succ Nat  -- @NoRefactor: refactor requires GHC >= 9.6.1
{-# LANGUAGE TypeData #-} \
data T = MkT -- @NoRefactor: refactor requires GHC >= 9.6.1
</TEST>
-}



module Hint.Extensions(extensionsHint) where

import Hint.Type(ModuHint,rawIdea,Severity(Warning),Note(..),toSSAnc,ghcModule,modComments,firstDeclComments)
import Extension

import Data.Bits ((.|.), (.&.), shiftL)
import Data.ByteString qualified as BS
import Data.Maybe
import Data.List.Extra
import Data.Word (Word64)
import Refact.Types hiding (Match)
import GHC.Data.BooleanFormula (BooleanFormula(..))
import Data.Set qualified as Set
import Data.Set (Set)
import Data.Map qualified as Map
import Data.Map (Map)

import GHC.Data.FastString
import GHC.Types.SrcLoc
import GHC.Types.SourceText
import GHC.Hs
import GHC.Types.Basic
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader
import GHC.Data.Strict qualified
import GHC.Types.PkgQual

import GHC.Util
import GHC.LanguageExtensions.Type

import Language.Haskell.GhclibParserEx.GHC.Hs.Expr
import Language.Haskell.GhclibParserEx.GHC.Hs.Type
import Language.Haskell.GhclibParserEx.GHC.Hs.Decls
import Language.Haskell.GhclibParserEx.GHC.Driver.Session
import Language.Haskell.GhclibParserEx.GHC.Utils.Outputable
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader

extensionsHint :: ModuHint
extensionsHint _ x
  | null langPragmas = []
  | otherwise =
    [
        rawIdea Hint.Type.Warning "Unused LANGUAGE pragma"
        (RealSrcSpan (epaLocationRealSrcSpan sl) GHC.Data.Strict.Nothing)
        (comment_ (mkLanguagePragmas sl exts))
        (Just newPragma)
        ( [RequiresExtension (show gone) | (_, Just e) <- before \\ after, gone <- Map.findWithDefault [] e disappear] ++
            [ Note $ "Extension " ++ s ++ " is " ++ reason e
            | (s, Just e) <- explainedRemovals])
        [ModifyComment (toSSAnc (mkLanguagePragmas sl exts)) newPragma]
    | (L sl _,  exts) <- langPragmas
    , let before = [(e, readExtension e) | e <- exts]
    , let after = filter (maybe True (`Set.member` keep) . snd) before
    , before /= after
    , let explainedRemovals
            | null after && not (any (`Map.member` implied) $ mapMaybe snd before) = []
            | otherwise = before \\ after
    , let newPragma =
            if null after then "" else comment_ (mkLanguagePragmas sl $ map fst after)
    ]
  where
    -- Comments appearing without an empty line before the first
    -- declaration in a module are now associated with the
    -- declaration not the module so to be safe, look also at
    -- comments associated with the first declaration.
    langPragmas = languagePragmas $ pragmas (modComments x) ++ pragmas (firstDeclComments x)

    -- All the extensions defined to be used.
    extensions :: Set Extension
    extensions = Set.fromList $ concatMap (mapMaybe readExtension . snd) langPragmas

    -- Only traverse the module AST if at least one listed (or implied) extension
    -- has an actual AST check; and stop walking declarations once every needed
    -- bit has been found (when Derives are not needed).
    !(needBits, needDerives) = neededFacts extensions
    stopMask = if needDerives then maxBound else needBits

    -- Collect extension-usage facts in a single direct pass over the module.
    !(Facts !bits !modDerives) =
      if needBits == 0 && not needDerives
        then Facts 0 mempty
        else collectFacts stopMask (ghcModule x)

    usedTH :: Bool
    usedTH = hasBit bTemplateHaskell bits
          || hasBit bTemplateHaskellQuotes bits
          || hasBit bQuasiQuotes bits
      -- If TH or QuasiQuotes is on, can use all other extensions
      -- programmatically.

    -- Those extensions we detect to be useful.
    useful :: Set Extension
    useful =
      if usedTH
        then Set.filter (\case TemplateHaskell -> hasBit bTemplateHaskell bits; _ -> True) extensions
        else Set.filter (extUsed bits modDerives) extensions
    -- Those extensions which are useful, but implied by other useful
    -- extensions.
    implied :: Map Extension Extension
    implied = Map.fromList
        [ (e, a)
        | e <- Set.toList useful
        , a:_ <- [filter (`Set.member` useful) $ extensionImpliedEnabledBy e]
        ]
    -- Those we should keep.
    keep :: Set Extension
    keep = useful `Set.difference` Map.keysSet implied
    -- The meaning of (a,b) is a used to imply b, but has gone, so
    -- suggest enabling b.
    disappear :: Map Extension [Extension]
    disappear =
        Map.fromListWith (++) $
        nubOrdOn snd -- Only keep one instance for each of a.
        [ (e, [a])
        | e <- Set.toList $ extensions `Set.difference` keep
        , a <- fst $ extensionImplies e
        , a `Set.notMember` useful
        , usedTH || extUsed bits modDerives a
        ]
    reason :: Extension -> String
    reason e =
      case Map.lookup e implied of
        Just a -> "implied by " ++ show a
        Nothing -> "not used"

deriveHaskell, deriveGenerics, deriveCategory :: [String]
deriveHaskell = ["Eq","Ord","Enum","Ix","Bounded","Read","Show"]
deriveGenerics = ["Data","Typeable","Generic","Generic1","Lift"]
deriveCategory = ["Functor","Foldable","Traversable"]

-- | Classes that can't require newtype deriving
noDeriveNewtype :: [String]
noDeriveNewtype =
    delete "Enum" deriveHaskell ++ -- Enum can't always be derived on a newtype
    deriveGenerics -- Generics stuff can't newtype derive since it has the ctor in it

-- | Classes that can appear as stock, and can't appear as anyclass
deriveStock :: [String]
deriveStock = deriveHaskell ++ deriveGenerics ++ deriveCategory

-- Bit positions for the single-pass extension facts bitmask.
bNumDecimals, bRecursiveDo, bParallelListComp, bFunDeps, bImplicitParams,
  bTypeApplications, bEmptyDataDecls, bTypeData, bEmptyCase, bKindSignatures,
  bBangPatterns, bTemplateHaskell, bTemplateHaskellQuotes, bFFI, bPatternGuards,
  bStandaloneDeriving, bTypeOperators, bRecordWildCards, bNamedFieldPuns,
  bUnboxedTuples, bPackageImports, bQuasiQuotes, bViewPatterns, bInstanceSigs,
  bDefaultSignatures, bMultiWayIf, bNumericUnderscores, bLambdaCase,
  bTupleSections, bOverloadedStrings, bOverloadedLists, bOverloadedLabels,
  bArrows, bTransformListComp, bMagicHash, bPatternSynonyms,
  bImportQualifiedPost, bStandaloneKindSignatures, bOverloadedRecordDot :: Word64
bNumDecimals              = 1 `shiftL` 0
bRecursiveDo              = 1 `shiftL` 1
bParallelListComp         = 1 `shiftL` 2
bFunDeps                  = 1 `shiftL` 3
bImplicitParams           = 1 `shiftL` 4
bTypeApplications         = 1 `shiftL` 5
bEmptyDataDecls           = 1 `shiftL` 6
bTypeData                 = 1 `shiftL` 7
bEmptyCase                = 1 `shiftL` 8
bKindSignatures           = 1 `shiftL` 9
bBangPatterns             = 1 `shiftL` 10
bTemplateHaskell          = 1 `shiftL` 11
bTemplateHaskellQuotes    = 1 `shiftL` 12
bFFI                      = 1 `shiftL` 13
bPatternGuards            = 1 `shiftL` 14
bStandaloneDeriving       = 1 `shiftL` 15
bTypeOperators            = 1 `shiftL` 16
bRecordWildCards          = 1 `shiftL` 17
bNamedFieldPuns           = 1 `shiftL` 18
bUnboxedTuples            = 1 `shiftL` 19
bPackageImports           = 1 `shiftL` 20
bQuasiQuotes              = 1 `shiftL` 21
bViewPatterns             = 1 `shiftL` 22
bInstanceSigs             = 1 `shiftL` 23
bDefaultSignatures        = 1 `shiftL` 24
bMultiWayIf               = 1 `shiftL` 25
bNumericUnderscores       = 1 `shiftL` 26
bLambdaCase               = 1 `shiftL` 27
bTupleSections            = 1 `shiftL` 28
bOverloadedStrings        = 1 `shiftL` 29
bOverloadedLists          = 1 `shiftL` 30
bOverloadedLabels         = 1 `shiftL` 31
bArrows                   = 1 `shiftL` 32
bTransformListComp        = 1 `shiftL` 33
bMagicHash                = 1 `shiftL` 34
bPatternSynonyms          = 1 `shiftL` 35
bImportQualifiedPost      = 1 `shiftL` 36
bStandaloneKindSignatures = 1 `shiftL` 37
bOverloadedRecordDot      = 1 `shiftL` 38

hasBit :: Word64 -> Word64 -> Bool
hasBit b m = (m .&. b) /= 0
{-# INLINE hasBit #-}

setIf :: Bool -> Word64 -> Word64 -> Word64
setIf True b m = m .|. b
setIf False _ m = m
{-# INLINE setIf #-}

extBit :: Extension -> Word64
extBit = \case
  NumDecimals                -> bNumDecimals
  RecursiveDo                -> bRecursiveDo
  ParallelListComp           -> bParallelListComp
  FunctionalDependencies     -> bFunDeps
  ImplicitParams             -> bImplicitParams
  TypeApplications           -> bTypeApplications
  EmptyDataDecls             -> bEmptyDataDecls
  TypeData                   -> bTypeData
  EmptyCase                  -> bEmptyCase
  KindSignatures             -> bKindSignatures
  BangPatterns               -> bBangPatterns
  TemplateHaskell            -> bTemplateHaskell
  TemplateHaskellQuotes      -> bTemplateHaskellQuotes
  ForeignFunctionInterface   -> bFFI
  PatternGuards              -> bPatternGuards
  StandaloneDeriving         -> bStandaloneDeriving
  TypeOperators              -> bTypeOperators
  RecordWildCards            -> bRecordWildCards
  NamedFieldPuns             -> bNamedFieldPuns
  UnboxedTuples              -> bUnboxedTuples
  PackageImports             -> bPackageImports
  QuasiQuotes                -> bQuasiQuotes
  ViewPatterns               -> bViewPatterns
  InstanceSigs               -> bInstanceSigs
  DefaultSignatures          -> bDefaultSignatures
  MultiWayIf                 -> bMultiWayIf
  NumericUnderscores         -> bNumericUnderscores
  LambdaCase                 -> bLambdaCase
  TupleSections              -> bTupleSections
  OverloadedStrings          -> bOverloadedStrings
  OverloadedLists            -> bOverloadedLists
  OverloadedLabels           -> bOverloadedLabels
  Arrows                     -> bArrows
  TransformListComp          -> bTransformListComp
  MagicHash                  -> bMagicHash
  PatternSynonyms            -> bPatternSynonyms
  ImportQualifiedPost        -> bImportQualifiedPost
  StandaloneKindSignatures   -> bStandaloneKindSignatures
  OverloadedRecordDot        -> bOverloadedRecordDot
  _                          -> 0

extNeedsDerives :: Extension -> Bool
extNeedsDerives = \case
  DeriveLift                 -> True
  DeriveAnyClass             -> True
  DeriveDataTypeable         -> True
  DeriveFunctor              -> True
  DeriveFoldable             -> True
  DeriveTraversable          -> True
  DeriveGeneric              -> True
  GeneralizedNewtypeDeriving -> True
  _                          -> False

neededFacts :: Set Extension -> (Word64, Bool)
neededFacts exts = foldl' step (0, False) allExts
  where
    allExts = concatMap (\e -> e : fst (extensionImplies e)) (Set.toList exts)
    step (!b, !d) e = (b .|. extBit e, d || extNeedsDerives e)

extUsed :: Word64 -> Derives -> Extension -> Bool
extUsed bits d = \case
  NumDecimals                -> hasBit bNumDecimals bits
  DeriveLift                 -> "Lift" `elem` derivesStock' d
  DeriveAnyClass             -> not (null (derivesAnyclass d))
  RecursiveDo                -> hasBit bRecursiveDo bits
  ParallelListComp           -> hasBit bParallelListComp bits
  FunctionalDependencies     -> hasBit bFunDeps bits
  ImplicitParams             -> hasBit bImplicitParams bits
  TypeApplications           -> hasBit bTypeApplications bits
  EmptyDataDecls             -> hasBit bEmptyDataDecls bits
  TypeData                   -> hasBit bTypeData bits
  EmptyCase                  -> hasBit bEmptyCase bits
  KindSignatures             -> hasBit bKindSignatures bits
  BangPatterns               -> hasBit bBangPatterns bits
  TemplateHaskell            -> hasBit bTemplateHaskell bits
  TemplateHaskellQuotes      -> hasBit bTemplateHaskellQuotes bits
  ForeignFunctionInterface   -> hasBit bFFI bits
  PatternGuards              -> hasBit bPatternGuards bits
  StandaloneDeriving         -> hasBit bStandaloneDeriving bits
  TypeOperators              -> hasBit bTypeOperators bits
  RecordWildCards            -> hasBit bRecordWildCards bits
  NamedFieldPuns             -> hasBit bNamedFieldPuns bits
  UnboxedTuples              -> hasBit bUnboxedTuples bits
  PackageImports             -> hasBit bPackageImports bits
  QuasiQuotes                -> hasBit bQuasiQuotes bits
  ViewPatterns               -> hasBit bViewPatterns bits
  InstanceSigs               -> hasBit bInstanceSigs bits
  DefaultSignatures          -> hasBit bDefaultSignatures bits
  DeriveDataTypeable         -> any (\c -> c == "Data" || c == "Typeable") (derivesStock' d)
  DeriveFunctor              -> "Functor" `elem` derivesStock' d
  DeriveFoldable             -> "Foldable" `elem` derivesStock' d
  DeriveTraversable          -> any (\c -> c == "Traversable" || c == "Foldable" || c == "Functor") (derivesStock' d)
  DeriveGeneric              -> any (\c -> c == "Generic" || c == "Generic1") (derivesStock' d)
  GeneralizedNewtypeDeriving -> not (null (derivesNewtype' d))
  MultiWayIf                 -> hasBit bMultiWayIf bits
  NumericUnderscores         -> hasBit bNumericUnderscores bits
  LambdaCase                 -> hasBit bLambdaCase bits
  TupleSections              -> hasBit bTupleSections bits
  OverloadedStrings          -> hasBit bOverloadedStrings bits
  OverloadedLists            -> hasBit bOverloadedLists bits
  OverloadedLabels           -> hasBit bOverloadedLabels bits
  Arrows                     -> hasBit bArrows bits
  TransformListComp          -> hasBit bTransformListComp bits
  MagicHash                  -> hasBit bMagicHash bits
  PatternSynonyms            -> hasBit bPatternSynonyms bits
  ImportQualifiedPost        -> hasBit bImportQualifiedPost bits
  StandaloneKindSignatures   -> hasBit bStandaloneKindSignatures bits
  OverloadedRecordDot        -> hasBit bOverloadedRecordDot bits
  _                          -> True

data Facts = Facts !Word64 !Derives

-- Derivations can be implemented using any one of 3 strategies, so for each derivation
-- add it to all the strategies that might plausibly implement it
data Derives = Derives
    {derivesStock' :: ![String]
    ,derivesAnyclass :: ![String]
    ,derivesNewtype' :: ![String]
    }
instance Semigroup Derives where
    Derives x1 x2 x3 <> Derives y1 y2 y3 =
        Derives (x1 ++ y1) (x2 ++ y2) (x3 ++ y3)
instance Monoid Derives where
    mempty = Derives [] [] []
    mappend = (<>)

addDerives :: Maybe NewOrData -> Maybe (DerivStrategy GhcPs) -> [String] -> Derives
addDerives _ (Just s) xs = case s of
    StockStrategy {} -> mempty{derivesStock' = xs}
    AnyclassStrategy {} -> mempty{derivesAnyclass = xs}
    NewtypeStrategy {} -> mempty{derivesNewtype' = xs}
    ViaStrategy {} -> mempty
addDerives nt _ xs = mempty
    {derivesStock' = stock
    ,derivesAnyclass = other
    ,derivesNewtype' = if maybe True isNewType nt then filter (`notElem` noDeriveNewtype) xs else []}
    where (stock, other) = partition (`elem` deriveStock) xs

emptyListFS :: FastString
emptyListFS = fsLit "[]"

hasMagicHash :: RdrName -> Bool
hasMagicHash r =
  let bs = bytesFS (occNameFS (rdrNameOcc r))
   in not (BS.null bs) && BS.last bs == 35
{-# INLINE hasMagicHash #-}

checkRdr :: RdrName -> Word64 -> Word64
checkRdr r !m
  | hasBit bMagicHash m = m
  | hasMagicHash r = m .|. bMagicHash
  | otherwise = m
{-# INLINE checkRdr #-}

checkLRdr :: LocatedN RdrName -> Word64 -> Word64
checkLRdr (L _ r) = checkRdr r
{-# INLINE checkLRdr #-}

checkLit :: HsLit GhcPs -> Word64 -> Word64
checkLit lit !m =
  setIf (isString lit) bOverloadedStrings $
    setIf (isPrimLiteral lit) bMagicHash m
{-# INLINE checkLit #-}

checkOverLitVal :: OverLitVal -> Word64 -> Word64
checkOverLitVal val !m = case val of
  HsIntegral (IL (SourceText t) _ _) | BS.elem 95 (bytesFS t) -> m .|. bNumericUnderscores
  HsFractional (FL (SourceText t) _ _ _ _) | BS.elem 95 (bytesFS t) -> m .|. bNumericUnderscores
  _ -> m
{-# INLINE checkOverLitVal #-}

collectFacts :: Word64 -> Located (HsModule GhcPs) -> Facts
collectFacts !stopMask (L _ modu) =
  let !m0 = maybe 0 (foldl' (flip goIE) 0 . unLoc) (hsmodExports modu)
      !m1 = foldl' (flip goImport) m0 (hsmodImports modu)
      !(m2, ds) = goDecls m1 mempty (hsmodDecls modu)
   in Facts m2 ds
  where
    goDecls !m !ds [] = (m, ds)
    goDecls !m !ds (d : rest)
      | (m .&. stopMask) == stopMask = (m, ds)
      | otherwise =
          let !(m', ds') = goDecl False d m ds
           in goDecls m' ds' rest
    goImport :: LImportDecl GhcPs -> Word64 -> Word64
    goImport (L _ imp) !m =
      let !m1 = setIf (case ideclPkgQual imp of RawPkgQual _ -> True; _ -> False) bPackageImports m
          !m2 = setIf (ideclQualified imp == QualifiedPost) bImportQualifiedPost m1
       in case ideclImportList imp of
            Nothing -> m2
            Just (_, L _ ies) -> foldl' (flip goIE) m2 ies

    goIE :: LIE GhcPs -> Word64 -> Word64
    goIE (L _ ie) !m = case ie of
      IEVar _ n _ -> goIEWrapped n m
      IEThingAbs _ n _ -> goIEWrapped n m
      IEThingAll _ n _ -> goIEWrapped n m
      IEThingWith _ n _ ns _ -> foldl' (flip goIEWrapped) (goIEWrapped n m) ns
      _ -> m

    goIEWrapped :: LIEWrappedName GhcPs -> Word64 -> Word64
    goIEWrapped (L _ w) !m = case w of
      IEName _ r -> checkLRdr r m
      IEPattern _ r -> checkLRdr r (m .|. bPatternSynonyms)
      IEType _ r -> checkLRdr r m

    goDecl :: Bool -> LHsDecl GhcPs -> Word64 -> Derives -> (Word64, Derives)
    goDecl inInst (L _ d) !m !ds = case d of
      TyClD _ td -> goTyClDecl inInst td m ds
      InstD _ ind -> goInstDecl ind m ds
      DerivD _ (DerivDecl _ (HsWC _ sig) mstrat _) ->
        let !m1 = m .|. bStandaloneDeriving .|. bUnboxedTuples
            !m2 = goSigType True sig m1
            !m3 = maybe m2 (`goDerivStrat` m2) mstrat
            !ds' = ds <> addDerives Nothing (fmap unLoc mstrat) [derivedToStr sig]
         in (m3, ds')
      ValD _ b -> goBind inInst b m ds
      SigD _ s -> (goSig inInst s m, ds)
      KindSigD _ (StandaloneKindSig _ r st) ->
        (goSigType inInst st (checkLRdr r (m .|. bStandaloneKindSignatures)), ds)
      DefD _ (DefaultDecl _ mr ts) ->
        let !m1 = maybe m (`checkLRdr` m) mr
         in (foldl' (flip (goType inInst)) m1 ts, ds)
      ForD _ fd ->
        let !m1 = m .|. bFFI
         in case fd of
              ForeignImport _ r st _ -> (goSigType inInst st (checkLRdr r m1), ds)
              ForeignExport _ r st _ -> (goSigType inInst st (checkLRdr r m1), ds)
      WarningD{} -> (m, ds)
      AnnD _ (HsAnnotation _ prov e) ->
        let !m1 = case prov of
              ValueAnnProvenance r -> checkLRdr r m
              TypeAnnProvenance r -> checkLRdr r m
              ModuleAnnProvenance -> m
         in goExpr inInst e m1 ds
      RuleD _ (HsRules _ rs) -> foldl' (\(acc, dacc) r -> goRule inInst r acc dacc) (m, ds) rs
      SpliceD _ (SpliceDecl _ (L _ sp) _) -> goSplice inInst sp m ds
      DocD{} -> (m, ds)
      RoleAnnotD _ (RoleAnnotDecl _ r _) -> (checkLRdr r m, ds)

    goRule inInst (L _ (HsRule _ _ _ mtvs tmvs lhs rhs)) !m !ds =
      let !m1 = maybe m (foldl' (flip (goTyVarBndr inInst)) m) mtvs
          !m2 = foldl' (flip (goRuleBndr inInst)) m1 tmvs
          !(m3, ds1) = goExpr inInst lhs m2 ds
       in goExpr inInst rhs m3 ds1

    goRuleBndr inInst (L _ (RuleBndr _ r)) !m = checkLRdr r m
    goRuleBndr inInst (L _ (RuleBndrSig _ r (HsPS _ ty))) !m = goType inInst ty (checkLRdr r m)

    goTyClDecl inInst td !m !ds = case td of
      FamDecl _ fd -> (goFamilyDecl inInst fd m, ds)
      SynDecl _ r qtvs _ rhs ->
        let !m1 = checkDeclOp r (checkLRdr r m)
            !m2 = goQTyVars inInst qtvs m1
         in (goType inInst rhs m2, ds)
      DataDecl _ r qtvs _ defn ->
        let !m1 = checkDeclOp r (checkLRdr r m)
            !m2 = goQTyVars inInst qtvs m1
         in goDataDefn inInst defn m2 ds
      ClassDecl _ mctx r qtvs _ fds sigs meths ats atdefs _ ->
        let !m1 = checkDeclOp r (checkLRdr r m)
            !m2 = setIf (not (null fds)) bFunDeps m1
            !m3 = maybe m2 (foldl' (flip (goType inInst)) m2 . unLoc) mctx
            !m4 = goQTyVars inInst qtvs m3
            !m5 = foldl' (\acc (L _ (FunDep _ xs ys)) -> foldl' (flip checkLRdr) (foldl' (flip checkLRdr) acc xs) ys) m4 fds
            !m6 = foldl' (\acc (L _ s) -> goSig inInst s acc) m5 sigs
            !(m7, ds1) = foldl' (\(acc, dacc) (L _ b) -> goBind inInst b acc dacc) (m6, ds) meths
            !m8 = foldl' (\acc (L _ fd) -> checkDeclOp (fdLName fd) (goFamilyDecl inInst fd acc)) m7 ats
            !m9 = foldl' (\acc (L _ tfi) -> goTyFamInstDecl inInst tfi acc) m8 atdefs
         in (m9, ds1)

    checkDeclOp :: LocatedN RdrName -> Word64 -> Word64
    checkDeclOp (L _ r) !m = setIf (isSymbolRdrName r) bTypeOperators m
    {-# INLINE checkDeclOp #-}

    goFamilyDecl inInst (FamilyDecl _ info _ r qtvs _ (L _ res) minj) !m =
      let !m1 = checkDeclOp r (checkLRdr r m)
          !m2 = goFamilyInfo inInst info m1
          !m3 = goQTyVars inInst qtvs m2
          !m4 = goFamResSig inInst res m3
       in case minj of
            Just (L _ (InjectivityAnn _ r1 rs)) -> foldl' (flip checkLRdr) (checkLRdr r1 m4) rs
            Nothing -> m4

    goFamilyInfo inInst (ClosedTypeFamily (Just eqns)) !m =
      foldl' (\acc (L _ eq) -> goFamEqn inInst (goType inInst) eq acc) m eqns
    goFamilyInfo _ _ !m = m

    goFamResSig inInst (KindSig _ k) !m = goType inInst k m
    goFamResSig inInst (TyVarSig _ tvb) !m = goTyVarBndr inInst tvb m
    goFamResSig _ NoSig{} !m = m

    goFamEqn :: Bool -> (rhs -> Word64 -> Word64) -> FamEqn GhcPs rhs -> Word64 -> Word64
    goFamEqn inInst frhs (FamEqn _ r bndrs pats _ rhs) !m =
      let !m1 = checkLRdr r m
          !m2 = goOuterBndrs inInst bndrs m1
          !m3 = foldl' (flip (goHsArg inInst)) m2 pats
       in frhs rhs m3

    goHsArg inInst (HsValArg _ ty) !m = goType inInst ty m
    goHsArg inInst (HsTypeArg _ k) !m = goType inInst k m
    goHsArg _ HsArgPar{} !m = m

    goDataDefn inInst (HsDataDefn _ mctx _ mkind cons derivs) !m !ds =
      let !m1 = case cons of
            DataTypeCons True [] -> m .|. bTypeData .|. bEmptyDataDecls
            DataTypeCons True _ -> m .|. bTypeData
            DataTypeCons False [] -> m .|. bEmptyDataDecls
            _ -> m
          !m2 = maybe m1 (foldl' (flip (goType inInst)) m1 . unLoc) mctx
          !m3 = maybe m2 (\k -> goType inInst k m2) mkind
          !m4 = case cons of
            NewTypeCon c -> goConDecl inInst c m3
            DataTypeCons _ cs -> foldl' (flip (goConDecl inInst)) m3 cs
          !m5 = foldl' (flip (goDerivingClause inInst)) m4 derivs
          !ds' = if null derivs then ds else ds <> collectDerives (dataDefnConsNewOrData cons) derivs
       in (m5, ds')

    goConDecl inInst (L _ cd) !m = case cd of
      ConDeclGADT _ nms (L _ bndrs) mctx args res _ ->
        let !m1 = foldl' (flip checkLRdr) m nms
            !m2 = goOuterBndrs inInst bndrs m1
            !m3 = maybe m2 (foldl' (flip (goType inInst)) m2 . unLoc) mctx
            !m4 = goGADTArgs inInst args m3
         in goType inInst res m4
      ConDeclH98 _ nm _ exTvs mctx args _ ->
        let !m1 = checkLRdr nm m
            !m2 = foldl' (flip (goTyVarBndr inInst)) m1 exTvs
            !m3 = maybe m2 (foldl' (flip (goType inInst)) m2 . unLoc) mctx
         in goH98Args inInst args m3

    goGADTArgs inInst (PrefixConGADT _ args) !m = foldl' (flip (goScaled inInst)) m args
    goGADTArgs inInst (RecConGADT _ (L _ flds)) !m = foldl' (flip (goConDeclField inInst)) m flds

    goH98Args inInst (PrefixCon _ args) !m = foldl' (flip (goScaled inInst)) m args
    goH98Args inInst (RecCon (L _ flds)) !m = foldl' (flip (goConDeclField inInst)) m flds
    goH98Args inInst (InfixCon a b) !m = goScaled inInst b (goScaled inInst a m)

    goScaled inInst (HsScaled arr ty) !m = goType inInst ty (goTyArrow inInst arr m)

    goConDeclField inInst (L _ (ConDeclField _ flds ty _)) !m =
      let !m1 = foldl' (\acc (L _ (FieldOcc _ r)) -> checkLRdr r acc) m flds
       in goType inInst ty m1

    goDerivingClause inInst (L _ (HsDerivingClause _ mstrat (L _ tys))) !m =
      let !m1 = m .|. bUnboxedTuples
          !m2 = maybe m1 (`goDerivStrat` m1) mstrat
       in case tys of
            DctSingle _ st -> goSigType inInst st m2
            DctMulti _ sts -> foldl' (flip (goSigType inInst)) m2 sts

    goDerivStrat (L _ (ViaStrategy (XViaStrategyPs _ st))) !m = goSigType False st m
    goDerivStrat _ !m = m

    goInstDecl ind !m !ds = case ind of
      ClsInstD _ (ClsInstDecl _ polyTy binds sigs tfis dfis _) ->
        let !m1 = goSigType True polyTy m
            !(m2, ds1) = foldl' (\(acc, dacc) (L _ b) -> goBind True b acc dacc) (m1, ds) binds
            !m3 = foldl' (\acc (L _ s) -> goSig True s acc) m2 sigs
            !m4 = foldl' (\acc (L _ tfi) -> goTyFamInstDecl True tfi acc) m3 tfis
         in foldl' (\(acc, dacc) (L _ dfi) -> goDataFamInstDecl True dfi acc dacc) (m4, ds1) dfis
      DataFamInstD _ d -> goDataFamInstDecl True d m ds
      TyFamInstD _ t -> (goTyFamInstDecl True t m, ds)

    goTyFamInstDecl inInst (TyFamInstDecl _ eqn) !m = goFamEqn inInst (goType inInst) eqn m

    goDataFamInstDecl inInst (DataFamInstDecl (FamEqn _ r bndrs pats _ defn)) !m !ds =
      let !m1 = checkLRdr r m
          !m2 = goOuterBndrs inInst bndrs m1
          !m3 = foldl' (flip (goHsArg inInst)) m2 pats
       in goDataDefn inInst defn m3 ds

    goSig :: Bool -> Sig GhcPs -> Word64 -> Word64
    goSig inInst s !m0 =
      let !m = setIf inInst bInstanceSigs m0
       in case s of
            TypeSig _ rs (HsWC _ st) -> goSigType inInst st (foldl' (flip checkLRdr) m rs)
            PatSynSig _ rs st -> goSigType inInst st (foldl' (flip checkLRdr) m rs)
            ClassOpSig _ isDef rs st ->
              goSigType inInst st (foldl' (flip checkLRdr) (setIf isDef bDefaultSignatures m) rs)
            FixSig _ (FixitySig _ rs _) -> foldl' (flip checkLRdr) m rs
            InlineSig _ r _ -> checkLRdr r m
            SpecSig _ r sts _ -> foldl' (flip (goSigType inInst)) (checkLRdr r m) sts
            SpecInstSig _ st -> goSigType inInst st m
            MinimalSig _ bf -> goBoolForm bf m
            SCCFunSig _ r _ -> checkLRdr r m
            CompleteMatchSig _ rs mr -> maybe id checkLRdr mr (foldl' (flip checkLRdr) m rs)

    goBoolForm (L _ bf) !m = case bf of
      Var r -> checkLRdr r m
      And bs -> foldl' (flip goBoolForm) m bs
      Or bs -> foldl' (flip goBoolForm) m bs
      Parens b -> goBoolForm b m

    goBind :: Bool -> HsBind GhcPs -> Word64 -> Derives -> (Word64, Derives)
    goBind inInst b !m !ds = case b of
      FunBind _ r mg -> goMG inInst mg (checkLRdr r m) ds
      PatBind _ pat mult grhss ->
        let !(m1, ds1) = goPat inInst pat m ds
            !m2 = case mult of HsMultAnn _ ty -> goType inInst ty m1; _ -> m1
         in goGRHSs inInst goExpr grhss m2 ds1
      VarBind _ r e -> goExpr inInst e (checkRdr r m) ds
      PatSynBind _ (PSB _ r args pat dir) ->
        let !m1 = checkLRdr r (m .|. bPatternSynonyms)
            !m2 = case args of
              PrefixCon _ rs -> foldl' (flip checkLRdr) m1 rs
              InfixCon r1 r2 -> checkLRdr r2 (checkLRdr r1 m1)
              RecCon flds -> foldl' (\acc (RecordPatSynField (FieldOcc _ r1) r2) -> checkLRdr r2 (checkLRdr r1 acc)) m1 flds
            !(m3, ds1) = goPat inInst pat m2 ds
         in case dir of
              ExplicitBidirectional mg -> goMG inInst mg m3 ds1
              _ -> (m3, ds1)

    goLocalBinds :: Bool -> HsLocalBinds GhcPs -> Word64 -> Derives -> (Word64, Derives)
    goLocalBinds inInst lb !m !ds = case lb of
      HsValBinds _ (ValBinds _ binds sigs) ->
        let !(m1, ds1) = foldl' (\(acc, dacc) (L _ b) -> goBind inInst b acc dacc) (m, ds) binds
            !m2 = foldl' (\acc (L _ s) -> goSig inInst s acc) m1 sigs
         in (m2, ds1)
      HsIPBinds _ (IPBinds _ binds) ->
        foldl' (\(acc, dacc) (L _ (IPBind _ _ e)) -> goExpr inInst e acc dacc) (m .|. bImplicitParams, ds) binds
      EmptyLocalBinds{} -> (m, ds)

    goMG inInst (MG _ (L _ alts)) !m !ds =
      foldl' (\(acc, dacc) a -> goMatch inInst goExpr a acc dacc) (m, ds) alts

    goMGCmd inInst (MG _ (L _ alts)) !m !ds =
      foldl' (\(acc, dacc) a -> goMatch inInst goCmd a acc dacc) (m, ds) alts

    goMatch :: Bool -> (Bool -> body -> Word64 -> Derives -> (Word64, Derives)) -> LMatch GhcPs body -> Word64 -> Derives -> (Word64, Derives)
    goMatch inInst fb (L _ (Match _ ctxt (L _ pats) grhss)) !m !ds =
      let !m1 = setIf (isStrictMatch ctxt) bBangPatterns m
          !m2 = case ctxt of FunRhs r _ _ _ -> checkLRdr r m1; _ -> m1
          !(m3, ds1) = foldl' (\(acc, dacc) p -> goPat inInst p acc dacc) (m2, ds) pats
       in goGRHSs inInst fb grhss m3 ds1

    goGRHSs :: Bool -> (Bool -> body -> Word64 -> Derives -> (Word64, Derives)) -> GRHSs GhcPs body -> Word64 -> Derives -> (Word64, Derives)
    goGRHSs inInst fb (GRHSs _ grhss binds) !m !ds =
      let !(m1, ds1) = foldl' (\(acc, dacc) g -> goGRHS inInst fb g acc dacc) (m, ds) grhss
       in goLocalBinds inInst binds m1 ds1

    goGRHS :: Bool -> (Bool -> body -> Word64 -> Derives -> (Word64, Derives)) -> LGRHS GhcPs body -> Word64 -> Derives -> (Word64, Derives)
    goGRHS inInst fb (L _ (GRHS _ stmts body)) !m !ds =
      let !isPatGuard = case stmts of
            [] -> False
            [L _ BodyStmt{}] -> False
            _ -> True
          !m1 = setIf isPatGuard bPatternGuards m
          !(m2, ds1) = foldl' (\(acc, dacc) s -> goStmt inInst goExpr s acc dacc) (m1, ds) stmts
       in fb inInst body m2 ds1

    goStmt :: Bool -> (Bool -> body -> Word64 -> Derives -> (Word64, Derives)) -> LStmtLR GhcPs GhcPs body -> Word64 -> Derives -> (Word64, Derives)
    goStmt inInst fb (L _ s) !m !ds = case s of
      LastStmt _ body _ _ -> fb inInst body m ds
      BindStmt _ pat body ->
        let !(m1, ds1) = goPat inInst pat m ds
         in fb inInst body m1 ds1
      BodyStmt _ body _ _ -> fb inInst body m ds
      LetStmt _ binds -> goLocalBinds inInst binds m ds
      ParStmt _ blocks _ _ ->
        foldl' (\(acc, dacc) (ParStmtBlock _ stmts _ _) ->
          foldl' (\(a2, d2) st -> goStmt inInst goExpr st a2 d2) (acc, dacc) stmts)
          (m .|. bParallelListComp, ds) blocks
      TransStmt _ _ stmts _ using mby _ _ _ ->
        let !(m1, ds1) = foldl' (\(acc, dacc) st -> goStmt inInst goExpr st acc dacc) (m .|. bTransformListComp, ds) stmts
            !(m2, ds2) = goExpr inInst using m1 ds1
         in case mby of
              Nothing -> (m2, ds2)
              Just by -> goExpr inInst by m2 ds2
      RecStmt _ (L _ stmts) _ _ _ _ _ ->
        foldl' (\(acc, dacc) st -> goStmt inInst fb st acc dacc) (m .|. bRecursiveDo, ds) stmts

    goExpr :: Bool -> LHsExpr GhcPs -> Word64 -> Derives -> (Word64, Derives)
    goExpr inInst le@(L _ e) !m !ds = case e of
      HsVar _ r@(L _ rn) ->
        let !m1 = checkLRdr r m
            !m2 = setIf (occNameFS (rdrNameOcc rn) == emptyListFS) bOverloadedLists m1
         in (m2, ds)
      HsUnboundVar _ r -> (checkRdr r m, ds)
      HsOverLabel{} -> (m .|. bOverloadedLabels, ds)
      HsIPVar{} -> (m .|. bImplicitParams, ds)
      HsOverLit _ (OverLit _ val) ->
        let !m1 = checkOverLitVal val m
            !m2 = setIf (isWholeFrac e) bNumDecimals m1
         in (m2, ds)
      HsLit _ lit -> (checkLit lit m, ds)
      HsLam _ v mg ->
        let !m1 = setIf (isLCase le) bLambdaCase m
            !m2 = case (v, mg) of
              (LamCase, MG _ (L _ [])) -> m1 .|. bEmptyCase
              _ -> m1
         in goMG inInst mg m2 ds
      HsApp _ e1 e2 ->
        let !(m1, ds1) = goExpr inInst e1 m ds
         in goExpr inInst e2 m1 ds1
      HsAppType _ e1 (HsWC _ ty) ->
        let !(m1, ds1) = goExpr inInst e1 (m .|. bTypeApplications) ds
         in (goType inInst ty m1, ds1)
      OpApp _ e1 e2 e3 ->
        let !(m1, ds1) = goExpr inInst e1 m ds
            !(m2, ds2) = goExpr inInst e2 m1 ds1
         in goExpr inInst e3 m2 ds2
      NegApp _ e1 _ -> goExpr inInst e1 m ds
      HsPar _ e1 -> goExpr inInst e1 m ds
      SectionL _ e1 e2 ->
        let !(m1, ds1) = goExpr inInst e1 m ds
         in goExpr inInst e2 m1 ds1
      SectionR _ e1 e2 ->
        let !(m1, ds1) = goExpr inInst e1 m ds
         in goExpr inInst e2 m1 ds1
      ExplicitTuple _ args box ->
        let !m1 = setIf (box == Unboxed) bUnboxedTuples m
         in foldl' (\(acc, dacc) a -> case a of
              Present _ e1 -> goExpr inInst e1 acc dacc
              Missing _ -> (acc .|. bTupleSections, dacc)) (m1, ds) args
      ExplicitSum _ _ _ e1 -> goExpr inInst e1 m ds
      HsCase _ e1 mg ->
        let !m1 = case mg of MG _ (L _ []) -> m .|. bEmptyCase; _ -> m
            !(m2, ds1) = goExpr inInst e1 m1 ds
         in goMG inInst mg m2 ds1
      HsIf _ e1 e2 e3 ->
        let !(m1, ds1) = goExpr inInst e1 m ds
            !(m2, ds2) = goExpr inInst e2 m1 ds1
         in goExpr inInst e3 m2 ds2
      HsMultiIf _ grhss ->
        foldl' (\(acc, dacc) g -> goGRHS inInst goExpr g acc dacc) (m .|. bMultiWayIf, ds) grhss
      HsLet _ binds e1 ->
        let !(m1, ds1) = goLocalBinds inInst binds m ds
         in goExpr inInst e1 m1 ds1
      HsDo _ fl (L _ stmts) ->
        let !m1 = setIf (isMDo fl) bRecursiveDo m
         in foldl' (\(acc, dacc) st -> goStmt inInst goExpr st acc dacc) (m1, ds) stmts
      ExplicitList _ es ->
        foldl' (\(acc, dacc) e1 -> goExpr inInst e1 acc dacc) (m .|. bOverloadedLists, ds) es
      RecordCon _ r (HsRecFields _ flds dd) ->
        let !m1 = checkLRdr r (setIf (isJust dd) bRecordWildCards m)
         in foldl' (\(acc, dacc) (L _ (HsFieldBind _ (L _ (FieldOcc _ fr)) e1 pun)) ->
              goExpr inInst e1 (checkLRdr fr (setIf pun bNamedFieldPuns acc)) dacc) (m1, ds) flds
      RecordUpd _ e1 flds ->
        let !(m1, ds1) = goExpr inInst e1 m ds
         in case flds of
              RegularRecUpdFields _ fs ->
                foldl' (\(acc, dacc) (L _ (HsFieldBind _ (L _ (FieldOcc _ fr)) e2 pun)) ->
                  goExpr inInst e2 (checkLRdr fr (setIf pun bNamedFieldPuns acc)) dacc) (m1, ds1) fs
              OverloadedRecUpdFields _ fs ->
                foldl' (\(acc, dacc) (L _ (HsFieldBind _ _ e2 _)) ->
                  goExpr inInst e2 acc dacc) (m1 .|. bOverloadedRecordDot, ds1) fs
      HsGetField _ e1 _ -> goExpr inInst e1 (m .|. bOverloadedRecordDot) ds
      HsProjection{} -> (m .|. bOverloadedRecordDot, ds)
      ExprWithTySig _ e1 (HsWC _ st) ->
        let !(m1, ds1) = goExpr inInst e1 m ds
         in (goSigType inInst st m1, ds1)
      ArithSeq _ _ info ->
        let !m1 = m .|. bOverloadedLists
         in case info of
              From e1 -> goExpr inInst e1 m1 ds
              FromThen e1 e2 -> let !(m2, ds1) = goExpr inInst e1 m1 ds in goExpr inInst e2 m2 ds1
              FromTo e1 e2 -> let !(m2, ds1) = goExpr inInst e1 m1 ds in goExpr inInst e2 m2 ds1
              FromThenTo e1 e2 e3 ->
                let !(m2, ds1) = goExpr inInst e1 m1 ds
                    !(m3, ds2) = goExpr inInst e2 m2 ds1
                 in goExpr inInst e3 m3 ds2
      HsTypedBracket _ e1 -> goExpr inInst e1 (m .|. bTemplateHaskellQuotes) ds
      HsUntypedBracket _ q -> goQuote inInst q (m .|. bTemplateHaskellQuotes) ds
      HsTypedSplice _ e1 -> goExpr inInst e1 (m .|. bTemplateHaskell) ds
      HsUntypedSplice _ sp ->
        let !m1 = case sp of
              HsQuasiQuote _ r _ -> checkRdr r (m .|. bQuasiQuotes)
              HsUntypedSpliceExpr _ _ -> m .|. bTemplateHaskell
         in case sp of
              HsUntypedSpliceExpr _ e1 -> goExpr inInst e1 m1 ds
              HsQuasiQuote{} -> (m1, ds)
      HsProc _ pat cmdTop ->
        let !(m1, ds1) = goPat inInst pat (m .|. bArrows) ds
         in goCmdTop inInst cmdTop m1 ds1
      HsStatic _ e1 -> goExpr inInst e1 m ds
      HsPragE _ _ e1 -> goExpr inInst e1 m ds
      HsEmbTy _ (HsWC _ ty) -> (goType inInst ty m, ds)
      HsForAll _ tele e1 -> goExpr inInst e1 (goTele inInst tele m) ds
      HsQual _ (L _ ctx) e1 ->
        let !(m1, ds1) = foldl' (\(acc, dacc) c -> goExpr inInst c acc dacc) (m, ds) ctx
         in goExpr inInst e1 m1 ds1
      HsFunArr _ arr e1 e2 ->
        let !(m1, ds1) = case arr of
              HsExplicitMult _ em -> goExpr inInst em m ds
              _ -> (m, ds)
            !(m2, ds2) = goExpr inInst e1 m1 ds1
         in goExpr inInst e2 m2 ds2

    goSplice inInst sp !m !ds = case sp of
      HsUntypedSpliceExpr _ e1 -> goExpr inInst e1 (m .|. bTemplateHaskell) ds
      HsQuasiQuote _ r _ -> (checkRdr r m, ds)

    goQuote inInst q !m !ds = case q of
      ExpBr _ e1 -> goExpr inInst e1 m ds
      PatBr _ p -> goPat inInst p m ds
      DecBrL _ decls -> foldl' (\(acc, dacc) d -> goDecl inInst d acc dacc) (m, ds) decls
      DecBrG _ g -> goGroup inInst g m ds
      TypBr _ ty -> (goType inInst ty m, ds)
      VarBr _ _ r -> (checkLRdr r m, ds)

    goGroup inInst (HsGroup _ (ValBinds _ binds sigs) splcds tyclds derivds fixds defds fords _ annds ruleds _) !m !ds =
      let !(m1, ds1) = foldl' (\(acc, dacc) (L _ b) -> goBind inInst b acc dacc) (m, ds) binds
          !m2 = foldl' (\acc (L _ s) -> goSig inInst s acc) m1 sigs
          !(m3, ds2) = foldl' (\(acc, dacc) (L _ (SpliceDecl _ (L _ sp) _)) -> goSplice inInst sp acc dacc) (m2, ds1) splcds
          !(m4, ds3) = foldl' (\(acc, dacc) tg -> goTyClGroup inInst tg acc dacc) (m3, ds2) tyclds
          !(m5, ds4) = foldl' (\(acc, dacc) (L _ dd) -> goDecl inInst (noLocA (DerivD noExtField dd)) acc dacc) (m4, ds3) derivds
          !m6 = foldl' (\acc (L _ (FixitySig _ rs _)) -> foldl' (flip checkLRdr) acc rs) m5 fixds
          !m7 = foldl' (\acc (L _ (DefaultDecl _ mr ts)) -> foldl' (flip (goType inInst)) (maybe acc (`checkLRdr` acc) mr) ts) m6 defds
          !m8 = foldl' (\acc (L _ fd) -> case fd of
            ForeignImport _ r st _ -> goSigType inInst st (checkLRdr r (acc .|. bFFI))
            ForeignExport _ r st _ -> goSigType inInst st (checkLRdr r (acc .|. bFFI))) m7 fords
          !(m9, ds5) = foldl' (\(acc, dacc) (L _ a) -> goDecl inInst (noLocA (AnnD noExtField a)) acc dacc) (m8, ds4) annds
       in foldl' (\(acc, dacc) (L _ (HsRules _ rs)) -> foldl' (\(a2, d2) r -> goRule inInst r a2 d2) (acc, dacc) rs) (m9, ds5) ruleds

    goTyClGroup inInst (TyClGroup _ tyclds roles kisigs instds) !m !ds =
      let !(m1, ds1) = foldl' (\(acc, dacc) (L _ td) -> goTyClDecl inInst td acc dacc) (m, ds) tyclds
          !m2 = foldl' (\acc (L _ (RoleAnnotDecl _ r _)) -> checkLRdr r acc) m1 roles
          !m3 = foldl' (\acc (L _ (StandaloneKindSig _ r st)) -> goSigType inInst st (checkLRdr r (acc .|. bStandaloneKindSignatures))) m2 kisigs
       in foldl' (\(acc, dacc) (L _ ind) -> goInstDecl ind acc dacc) (m3, ds1) instds

    goCmdTop inInst (L _ (HsCmdTop _ cmd)) !m !ds = goCmd inInst cmd m ds

    goCmd inInst (L _ c) !m !ds = case c of
      HsCmdArrApp _ e1 e2 _ _ -> let !(m1, ds1) = goExpr inInst e1 m ds in goExpr inInst e2 m1 ds1
      HsCmdArrForm _ e1 _ cmds ->
        let !(m1, ds1) = goExpr inInst e1 m ds
         in foldl' (\(acc, dacc) ct -> goCmdTop inInst ct acc dacc) (m1, ds1) cmds
      HsCmdApp _ cmd e1 -> let !(m1, ds1) = goCmd inInst cmd m ds in goExpr inInst e1 m1 ds1
      HsCmdLam _ _ mg -> goMGCmd inInst mg m ds
      HsCmdPar _ cmd -> goCmd inInst cmd m ds
      HsCmdCase _ e1 mg -> let !(m1, ds1) = goExpr inInst e1 m ds in goMGCmd inInst mg m1 ds1
      HsCmdIf _ _ e1 c1 c2 ->
        let !(m1, ds1) = goExpr inInst e1 m ds
            !(m2, ds2) = goCmd inInst c1 m1 ds1
         in goCmd inInst c2 m2 ds2
      HsCmdLet _ binds cmd -> let !(m1, ds1) = goLocalBinds inInst binds m ds in goCmd inInst cmd m1 ds1
      HsCmdDo _ (L _ stmts) -> foldl' (\(acc, dacc) st -> goStmt inInst goCmd st acc dacc) (m, ds) stmts

    goPat :: Bool -> LPat GhcPs -> Word64 -> Derives -> (Word64, Derives)
    goPat inInst (L _ p) !m !ds = case p of
      WildPat{} -> (m, ds)
      VarPat _ r -> (checkLRdr r m, ds)
      LazyPat _ p1 -> goPat inInst p1 m ds
      AsPat _ r p1 -> goPat inInst p1 (checkLRdr r m) ds
      ParPat _ p1 -> goPat inInst p1 m ds
      BangPat _ p1 -> goPat inInst p1 (m .|. bBangPatterns) ds
      ListPat _ ps -> foldl' (\(acc, dacc) p1 -> goPat inInst p1 acc dacc) (m .|. bOverloadedLists, ds) ps
      TuplePat _ ps box ->
        foldl' (\(acc, dacc) p1 -> goPat inInst p1 acc dacc) (setIf (box == Unboxed) bUnboxedTuples m, ds) ps
      OrPat _ ps -> foldl' (\(acc, dacc) p1 -> goPat inInst p1 acc dacc) (m, ds) ps
      SumPat _ p1 _ _ -> goPat inInst p1 m ds
      ConPat _ r details -> goConPatDetails inInst details (checkLRdr r m) ds
      ViewPat _ e1 p1 ->
        let !(m1, ds1) = goExpr inInst e1 (m .|. bViewPatterns) ds
         in goPat inInst p1 m1 ds1
      SplicePat _ sp -> goSplice inInst sp m ds
      LitPat _ lit -> (checkLit lit m, ds)
      NPat _ (L _ (OverLit _ val)) _ _ -> (checkOverLitVal val m, ds)
      NPlusKPat _ r (L _ (OverLit _ val1)) (OverLit _ val2) _ _ ->
        (checkOverLitVal val2 (checkOverLitVal val1 (checkLRdr r m)), ds)
      SigPat _ p1 (HsPS _ ty) ->
        let !(m1, ds1) = goPat inInst p1 m ds
         in (goType inInst ty m1, ds1)
      EmbTyPat _ (HsTP _ ty) -> (goType inInst ty m, ds)
      InvisPat _ (HsTP _ ty) -> (goType inInst ty m, ds)

    goConPatDetails inInst details !m !ds = case details of
      PrefixCon tyargs args ->
        let !m1 = foldl' (\acc (HsConPatTyArg _ (HsTP _ ty)) -> goType inInst ty acc) m tyargs
         in foldl' (\(acc, dacc) p1 -> goPat inInst p1 acc dacc) (m1, ds) args
      RecCon (HsRecFields _ flds dd) ->
        let !m1 = setIf (isJust dd) bRecordWildCards m
         in foldl' (\(acc, dacc) (L _ (HsFieldBind _ (L _ (FieldOcc _ fr)) p1 pun)) ->
              goPat inInst p1 (checkLRdr fr (setIf pun bNamedFieldPuns acc)) dacc) (m1, ds) flds
      InfixCon p1 p2 ->
        let !(m1, ds1) = goPat inInst p1 m ds
         in goPat inInst p2 m1 ds1

    goType :: Bool -> LHsType GhcPs -> Word64 -> Word64
    goType inInst (L _ t) !m0 =
      let !m = m0 .|. bKindSignatures
       in case t of
            HsForAllTy _ tele ty -> goType inInst ty (goTele inInst tele m)
            HsQualTy _ (L _ ctx) ty -> goType inInst ty (foldl' (flip (goType inInst)) m ctx)
            HsTyVar _ _ r -> checkLRdr r m
            HsAppTy _ t1 t2 -> goType inInst t2 (goType inInst t1 m)
            HsAppKindTy _ t1 k -> goType inInst k (goType inInst t1 (m .|. bTypeApplications))
            HsFunTy _ arr t1 t2 -> goType inInst t2 (goType inInst t1 (goTyArrow inInst arr m))
            HsListTy _ t1 -> goType inInst t1 m
            HsTupleTy _ sort ts ->
              foldl' (flip (goType inInst)) (setIf (isUnboxedTuple sort) bUnboxedTuples m) ts
            HsSumTy _ ts -> foldl' (flip (goType inInst)) m ts
            HsOpTy _ _ t1 r t2 -> goType inInst t2 (goType inInst t1 (checkLRdr r (m .|. bTypeOperators)))
            HsParTy _ t1 -> goType inInst t1 m
            HsIParamTy _ _ t1 -> goType inInst t1 (m .|. bImplicitParams)
            HsStarTy{} -> m
            HsKindSig _ t1 k -> goType inInst k (goType inInst t1 m)
            HsSpliceTy _ sp -> case sp of
              HsQuasiQuote _ r _ -> checkRdr r (m .|. bQuasiQuotes)
              HsUntypedSpliceExpr _ e1 -> fst (goExpr inInst e1 (m .|. bTemplateHaskell) mempty)
            HsDocTy _ t1 _ -> goType inInst t1 m
            HsBangTy _ _ t1 -> goType inInst t1 m
            HsRecTy _ flds -> foldl' (flip (goConDeclField inInst)) m flds
            HsExplicitListTy _ _ ts -> foldl' (flip (goType inInst)) m ts
            HsExplicitTupleTy _ _ ts -> foldl' (flip (goType inInst)) m ts
            HsTyLit{} -> m
            HsWildCardTy{} -> m

    goTyArrow inInst (HsExplicitMult _ ty) !m = goType inInst ty m
    goTyArrow _ _ !m = m

    goTele inInst (HsForAllVis _ tvbs) !m = foldl' (flip (goTyVarBndr inInst)) m tvbs
    goTele inInst (HsForAllInvis _ tvbs) !m = foldl' (flip (goTyVarBndr inInst)) m tvbs

    goOuterBndrs :: Bool -> HsOuterTyVarBndrs flag GhcPs -> Word64 -> Word64
    goOuterBndrs _ HsOuterImplicit{} !m = m
    goOuterBndrs inInst (HsOuterExplicit _ tvbs) !m = foldl' (flip (goTyVarBndr inInst)) m tvbs

    goQTyVars inInst (HsQTvs _ tvbs) !m = foldl' (flip (goTyVarBndr inInst)) m tvbs

    goTyVarBndr :: Bool -> LHsTyVarBndr flag GhcPs -> Word64 -> Word64
    goTyVarBndr inInst (L _ (HsTvb _ _ v k)) !m =
      let !m1 = case v of
            HsBndrVar _ r -> checkLRdr r m
            HsBndrWildCard{} -> m
       in case k of
            HsBndrKind _ kt -> goType inInst kt m1
            HsBndrNoKind{} -> m1

    goSigType inInst (L _ (HsSig _ bndrs ty)) !m =
      goType inInst ty (goOuterBndrs inInst bndrs m)

    collectDerives :: NewOrData -> [LHsDerivingClause GhcPs] -> Derives
    collectDerives dn ds = mconcat [addDerives (Just dn) (fmap unLoc strategy) $ map derivedToStr tys | (strategy, tys) <- stys]
      where
        stys =
          [(strategy, [ty]) | L _ (HsDerivingClause _ strategy (L _ (DctSingle _ ty))) <- ds] ++
          [(strategy, tys ) | L _ (HsDerivingClause _ strategy (L _ (DctMulti _ tys))) <- ds]

    derivedToStr :: LHsSigType GhcPs -> String
    derivedToStr (L _ (HsSig _ _ t)) = ih t
      where
        ih :: LHsType GhcPs -> String
        ih (L _ (HsQualTy _ _ a)) = ih a
        ih (L _ (HsParTy _ a)) = ih a
        ih (L _ (HsAppTy _ a _)) = ih a
        ih (L _ (HsTyVar _ _ a)) = unsafePrettyPrint $ unqual a
        ih (L _ a) = unsafePrettyPrint a -- I don't anticipate this case is called.
