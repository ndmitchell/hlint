{-
    Which hints are wrong under a module's extensions.

    Some extensions change what code means in ways the hints assume they do
    not (the README lists them as limitations):

    * With @Strict@, function arguments and lambda patterns are strict, so
      eta reduction and replacing a lambda by a function change when the
      arguments are evaluated (#1414).

    * With @RebindableSyntax@, @do@ and @if@ use whatever @>>=@, @>>@ and
      @ifThenElse@ are in scope, so rewriting @do@ blocks into operators, or
      @if@ chains into guards, changes which functions are called (#1559).

    These hints are not run for a module whose LANGUAGE pragmas turn the
    extension on.
-}
module Hint.Semantics
    ( strictOn
    , rebindableSyntaxOn
    , unsoundUnderStrict
    , unsoundUnderRebindableSyntax
    , usesRebindableSyntax
    ) where

import Data.List.Extra
import GHC.Hs
import GHC.Types.SrcLoc
import Data.Generics.Uniplate.DataOnly
import Language.Haskell.GhclibParserEx.GHC.Hs.ExtendInstances

import Config.Type
import GHC.All
import GHC.Util

-- | Whether the module's LANGUAGE pragmas turn an extension on: the last of
--   its name and its @No@ form wins.
pragmaOn :: String -> ModuleEx -> Bool
pragmaOn ext m = maybe False ((== ext) . snd) $ unsnoc [x | x <- exts, x == ext || x == "No" ++ ext]
    where
        -- Comments appearing without a line-break before the first
        -- declaration are associated with the declaration, so look there too.
        exts = concatMap snd $ languagePragmas $ pragmas (modComments m) ++ pragmas (firstDeclComments m)

strictOn :: ModuleEx -> Bool
strictOn = pragmaOn "Strict"

rebindableSyntaxOn :: ModuleEx -> Bool
rebindableSyntaxOn = pragmaOn "RebindableSyntax"

-- | Ideas that change when arguments are evaluated.
unsoundUnderStrict :: [String]
unsoundUnderStrict = ["Eta reduce", "Avoid lambda", "Avoid lambda using `infix`"]

-- | Builtin ideas that rewrite rebindable syntax. The Monad hint, which only
--   rewrites @do@ blocks, is not run at all.
unsoundUnderRebindableSyntax :: [String]
unsoundUnderRebindableSyntax = ["Use guards"]

-- | Whether a rule's left or right side uses syntax that RebindableSyntax
--   rebinds: @if@, multi-way @if@ or @do@.
usesRebindableSyntax :: HintRule -> Bool
usesRebindableSyntax r = any rebindable [unextendInstances $ hintRuleLHS r, unextendInstances $ hintRuleRHS r]
    where
        rebindable :: LHsExpr GhcPs -> Bool
        rebindable e = or [isRebindable x | L _ x <- universe e]

        isRebindable :: HsExpr GhcPs -> Bool
        isRebindable HsIf{} = True
        isRebindable HsMultiIf{} = True
        isRebindable HsDo{} = True
        isRebindable _ = False
