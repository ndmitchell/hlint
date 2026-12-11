-- | Re-associating operator applications according to fixities.
--
-- GHC's parser leaves operator applications associated to the left and the
-- renamer fixes them up with the fixities in scope. A linter has no
-- renamer, so this does the same with a table of known fixities.
--
-- This is the algorithm of @Language.Haskell.GhclibParserEx.Fixity@, which
-- walks the whole module twice with Uniplate's 'transformBi'. Here the walks
-- use "GHC.Util.Uniplate", which skips the subtrees that cannot contain an
-- expression or a pattern.
module GHC.Util.Fixity
  ( applyFixities
  , fixitiesFromModule
  ) where

import Data.Data (Data)
import Data.Maybe (fromMaybe)
import GHC.Hs
import GHC.Types.Fixity
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
import GHC.Types.SrcLoc
import Language.Haskell.GhclibParserEx.Fixity (baseFixities)

import GHC.Util.Uniplate (transformBi)

-- | Fixities by operator name. The first fixity given for a name wins.
newtype FixityTable = FixityTable [(String, Fixity)]

-- | With no fixities, the fixities of @base@ are used.
mkFixityTable :: [(String, Fixity)] -> FixityTable
mkFixityTable [] = FixityTable baseFixities
mkFixityTable fixities = FixityTable fixities

lookupFixity :: FixityTable -> String -> Fixity
lookupFixity (FixityTable table) name = fromMaybe defaultFixity $ lookup name table

-- | Re-associate every operator application in expressions and patterns.
-- With no fixities, the fixities of @base@ are used.
applyFixities :: Data a => [(String, Fixity)] -> a -> a
applyFixities fixities = transformBi (patFix table) . transformBi (expFix table)
  where
    table = mkFixityTable fixities

-- | The fixity declarations at the top level of a module.
fixitiesFromModule :: Located (HsModule GhcPs) -> [(String, Fixity)]
fixitiesFromModule (L _ m) = concatMap declFixities $ hsmodDecls m
  where
    declFixities :: LHsDecl GhcPs -> [(String, Fixity)]
    declFixities (L _ (SigD _ (FixSig _ (FixitySig _ ops fixity)))) =
      [(occName $ unLoc op, fixity) | op <- ops]
    declFixities _ = []

occName :: RdrName -> String
occName = occNameString . rdrNameOcc

-- | Applied bottom-up, so the left operand is already re-associated.
expFix :: FixityTable -> LHsExpr GhcPs -> LHsExpr GhcPs
expFix table (L loc (OpApp _ l op r)) = mkOpApp table loc l op (operatorFixity table op) r
expFix _ e = e

-- | The fixity of an operator. The parser only puts variables in operator
-- position, so the default is never used for code that parses.
operatorFixity :: FixityTable -> LHsExpr GhcPs -> Fixity
operatorFixity table (L _ (HsVar _ (L _ name))) = lookupFixity table $ occName name
operatorFixity _ _ = defaultFixity

-- | Build @e1 op2 e2@, where @e1@ is already re-associated and @e2@ is not
-- an operator application (but may be a negation). This is GHC's
-- @mkOpAppRn@ without the error reporting.
mkOpApp :: FixityTable -> SrcSpanAnnA -> LHsExpr GhcPs -> LHsExpr GhcPs -> Fixity -> LHsExpr GhcPs -> LHsExpr GhcPs
-- (e11 `op1` e12) `op2` e2
mkOpApp table loc e1@(L _ (OpApp x1 e11 op1 e12)) op2 fix2 e2
  | nofixError = L loc (OpApp noExtField e1 op2 e2)
  | associateRight = L loc (OpApp x1 e11 op1 (mkOpApp table (combineLocsA e12 e2) e12 op2 fix2 e2))
  where
    (nofixError, associateRight) = compareFixity (operatorFixity table op1) fix2
-- (- negArg) `op` e2
mkOpApp table loc e1@(L _ (NegApp _ negArg negName)) op2 fix2 e2
  | nofixError = L loc (OpApp noExtField e1 op2 e2)
  | associateRight = L loc (NegApp noAnn (mkOpApp table (combineLocsA negArg e2) negArg op2 fix2 e2) negName)
  where
    (nofixError, associateRight) = compareFixity negateFixity fix2
-- e1 `op` - negArg. Negation can appear on the right; we want right
-- association there.
mkOpApp _ loc e1 op1 fix1 e2@(L _ NegApp {})
  | not associateRight = L loc (OpApp noExtField e1 op1 e2)
  where
    (_, associateRight) = compareFixity fix1 negateFixity
mkOpApp _ loc e1 op _ e2 = L loc (OpApp noExtField e1 op e2)

patFix :: FixityTable -> LPat GhcPs -> LPat GhcPs
patFix table (L loc (ConPat _ op (InfixCon p1 p2))) =
  L loc (mkConOpPat table op (lookupFixity table . occName $ unLoc op) p1 p2)
patFix _ p = p

-- | The pattern equivalent of 'mkOpApp'.
mkConOpPat :: FixityTable -> LocatedN RdrName -> Fixity -> LPat GhcPs -> LPat GhcPs -> Pat GhcPs
mkConOpPat table op2 fix2 p1@(L loc (ConPat _ op1 (InfixCon p11 p12))) p2
  | nofixError = ConPat noAnn op2 (InfixCon p1 p2)
  | associateRight = ConPat noAnn op1 (InfixCon p11 (L loc (mkConOpPat table op2 fix2 p12 p2)))
  | otherwise = ConPat noAnn op2 (InfixCon p1 p2)
  where
    fix1 = lookupFixity table . occName $ unLoc op1
    (nofixError, associateRight) = compareFixity fix1 fix2
mkConOpPat _ op _ p1 p2 = ConPat noAnn op (InfixCon p1 p2)
