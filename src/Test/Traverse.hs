{-# LANGUAGE ImportQualifiedPost #-}

-- | Check that "GHC.Util.Traverse" returns exactly what Uniplate returns.
module Test.Traverse(testTraverse) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Data
import Data.Generics.Uniplate.DataOnly qualified as U
import GHC.All
import GHC.Hs
import GHC.Types.Name.Reader
import GHC.Types.SrcLoc
import GHC.Util.Traverse qualified as T
import Test.Util

-- | Compare direct traversals against Uniplate on each file.
testTraverse :: [FilePath] -> Test ()
testTraverse files = forM_ files $ \file -> do
    progress
    parsed <- liftIO $ parseModuleEx defaultParseFlags file Nothing
    case parsed of
        Left _ -> pure ()
        Right m -> case checkModule $ ghcModule m of
            [] -> passed
            xs -> failed $ ("GHC.Util.Traverse differs from Uniplate for " ++ file ++ ":") : map ("  " ++) xs

checkModule :: Located (HsModule GhcPs) -> [String]
checkModule m =
    [ "Traverse.moduleAnnDecls" | shape (U.universeBi m :: [AnnDecl GhcPs]) /= shape (T.moduleAnnDecls m) ] ++
    concat [exprChecks e | e <- U.childrenBi m] ++
    concat [declChecks d | d <- hsmodDecls (unLoc m)]
  where
    declChecks :: LHsDecl GhcPs -> [String]
    declChecks d =
        [ "Traverse.declTopExprs" | shape (U.childrenBi d :: [LHsExpr GhcPs]) /= shape (T.declTopExprs d) ] ++
        [ "Traverse.declTopPats" | shape (U.childrenBi d :: [LPat GhcPs]) /= shape (T.declTopPats d) ] ++
        [ "Traverse.declTopTypes" | shape (U.childrenBi d :: [LHsType GhcPs]) /= shape (T.declTopTypes d) ] ++
        [ "Traverse.declAllBinds" | shape (U.universeBi d :: [HsBind GhcPs]) /= shape (T.declAllBinds d) ] ++
        [ "Traverse.declAllRdrNames" | shape (U.universeBi d :: [LocatedN RdrName]) /= shape (T.declAllRdrNames d) ] ++
        [ "Traverse.declConDeclFields" | shape (U.childrenBi d :: [LConDeclField GhcPs]) /= shape (T.declConDeclFields d) ] ++
        [ "Traverse.patChildren" | p <- U.universeBi d :: [LPat GhcPs], shape (U.children p) /= shape (T.patChildren p) ] ++
        [ "Traverse.typeChildren" | t <- U.universeBi d :: [LHsType GhcPs], shape (U.children t) /= shape (T.typeChildren t) ]

    exprChecks :: LHsExpr GhcPs -> [String]
    exprChecks e =
        [ "Traverse.exprChildren" | shape (U.children e) /= shape (T.exprChildren e) ] ++
        [ "Traverse.exprUniverse" | shape (U.universe e) /= shape (T.exprUniverse e) ]

shape :: Data a => [a] -> [String]
shape = map shape1

shape1 :: Data a => a -> String
shape1 x = showConstr (toConstr x) ++ ":" ++ show (length (U.universeBi x :: [RdrName]))
