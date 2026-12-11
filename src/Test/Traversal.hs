{-# LANGUAGE ImportQualifiedPost, ScopedTypeVariables #-}

-- | Check that "GHC.Util.Uniplate" returns exactly what Uniplate returns.
--
-- "GHC.Util.Uniplate" skips subtrees that cannot contain the type being
-- searched for, and Uniplate does not, so this compares the two on real
-- modules for the pairs of types the hints traverse.
module Test.Traversal(testTraversal) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Data
import Data.Generics.Uniplate.DataOnly qualified as U
import GHC.Hs
import GHC.Types.Name.Reader
import GHC.Types.SrcLoc
import GHC.All
import GHC.Util.Uniplate qualified as F
import Test.Util

-- | Compare the two traversals on each file. Files that do not parse are skipped.
testTraversal :: [FilePath] -> Test ()
testTraversal files = forM_ files $ \file -> do
    progress
    parsed <- liftIO $ parseModuleEx defaultParseFlags file Nothing
    case parsed of
        Left _ -> pure ()
        Right m -> case checkModule $ ghcModule m of
            [] -> passed
            xs -> failed $ ("Traversal differs from Uniplate for " ++ file ++ ":") : map ("  " ++) xs

type Module = Located (HsModule GhcPs)

-- | The checks whose results differ.
checkModule :: Module -> [String]
checkModule m =
    [ name
    | (name, ok) <-
        [ biCheck (Proxy :: Proxy (LHsExpr GhcPs)) "module/LHsExpr"
        , biCheck (Proxy :: Proxy (HsExpr GhcPs)) "module/HsExpr"
        , biCheck (Proxy :: Proxy (LPat GhcPs)) "module/LPat"
        , biCheck (Proxy :: Proxy (LHsType GhcPs)) "module/LHsType"
        , biCheck (Proxy :: Proxy (HsType GhcPs)) "module/HsType"
        , biCheck (Proxy :: Proxy (LHsDecl GhcPs)) "module/LHsDecl"
        , biCheck (Proxy :: Proxy (HsDecl GhcPs)) "module/HsDecl"
        , biCheck (Proxy :: Proxy (LHsBind GhcPs)) "module/LHsBind"
        , biCheck (Proxy :: Proxy (AnnDecl GhcPs)) "module/AnnDecl"
        , biCheck (Proxy :: Proxy LEpaComment) "module/LEpaComment"
        , biCheck (Proxy :: Proxy (LImportDecl GhcPs)) "module/LImportDecl"
        , biCheck (Proxy :: Proxy (LIE GhcPs)) "module/LIE"
        , biCheck (Proxy :: Proxy RdrName) "module/RdrName"
        , biCheck (Proxy :: Proxy (LocatedN RdrName)) "module/LocatedN RdrName"
        , biCheck (Proxy :: Proxy SrcSpan) "module/SrcSpan"
        , biCheck (Proxy :: Proxy (Match GhcPs (LHsExpr GhcPs))) "module/Match"
        , biCheck (Proxy :: Proxy (LStmt GhcPs (LHsExpr GhcPs))) "module/LStmt"
        , biCheck (Proxy :: Proxy (HsDataDefn GhcPs)) "module/HsDataDefn"
        , ("transformBi id", transformCheck)
        ]
    , not ok
    ] ++
    concat [exprChecks e | e <- U.childrenBi m]
    where
        biCheck :: forall to . Data to => Proxy to -> String -> (String, Bool)
        biCheck _ name =
            ( name
            , shape (U.childrenBi m :: [to]) == shape (F.childrenBi m :: [to])
                && shape (U.universeBi m :: [to]) == shape (F.universeBi m :: [to])
            )

        -- Rebuilding through every node must not change the module.
        transformCheck :: Bool
        transformCheck =
            shape (U.universeBi (F.transformBi (id :: LHsExpr GhcPs -> LHsExpr GhcPs) m) :: [LHsExpr GhcPs])
                == shape (U.universeBi m :: [LHsExpr GhcPs])

-- | Per root expression: children, universe and holes agree.
exprChecks :: LHsExpr GhcPs -> [String]
exprChecks e =
    [ "expression children" | shape (U.children e) /= shape (F.children e) ] ++
    [ "expression universe" | shape (U.universe e) /= shape (F.universe e) ] ++
    [ "expression holes" | map (shape1 . fst) (U.holes e) /= map (shape1 . fst) (F.holes e) ]

-- | A cheap structural fingerprint: the constructor of each value and the
-- number of names inside it.
shape :: Data a => [a] -> [String]
shape = map shape1

shape1 :: Data a => a -> String
shape1 x = showConstr (toConstr x) ++ ":" ++ show (length (U.universeBi x :: [RdrName]))
