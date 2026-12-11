-- | Check that 'astEqExpr' agrees with 'astEq', which it only skips when the
-- expressions certainly differ.
module Test.AstEq(testAstEq) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Generics.Uniplate.DataOnly
import GHC.Hs
import GHC.All
import GHC.Util
import Language.Haskell.GhclibParserEx.GHC.Hs.ExtendInstances
import Test.Util

-- | Compare the two on pairs of expressions from each file, including every
--   pair of equal expressions. Files that do not parse are skipped.
testAstEq :: [FilePath] -> Test ()
testAstEq files = forM_ files $ \file -> do
    progress
    parsed <- liftIO $ parseModuleEx defaultParseFlags file Nothing
    case parsed of
        Left _ -> pure ()
        Right m -> do
            let exprs = take 60 (universeBi (ghcModule m)) :: [LHsExpr GhcPs]
                differ = [ (a, b) | a <- exprs, b <- exprs ++ map copy exprs, astEqExpr a b /= astEq a b ]
            case differ of
                [] -> passed
                (a, b) : _ -> failed ["astEqExpr differs from astEq in " ++ file, "  " ++ show (astEq a b)]
    where
        -- The same expression without sharing, so that equal pairs are compared too.
        copy :: LHsExpr GhcPs -> LHsExpr GhcPs
        copy = unextendInstances . extendInstances
