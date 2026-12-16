{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification, Rank2Types #-}

module Util(
    forceList,
    gzip, universeParentBi,
    exitMessage, exitMessageImpure,
    getContentsUTF8,
    wildcardMatch,
    WildcardMatcher(WmAny), compileWildcard, compileWildcardOrAny, matchWildcard
    ) where

import System.Exit
import System.IO
import System.IO.Unsafe
import Unsafe.Coerce
import Data.Data
import Data.Generics.Uniplate.DataOnly
import System.FilePattern
import Data.List.Extra


---------------------------------------------------------------------
-- CONTROL.DEEPSEQ

forceList :: [a] -> [a]
forceList xs = length xs `seq` xs


---------------------------------------------------------------------
-- SYSTEM.IO

exitMessage :: String -> IO a
exitMessage msg = do
    hPutStrLn stderr msg
    exitWith $ ExitFailure 1

exitMessageImpure :: String -> a
exitMessageImpure = unsafePerformIO . exitMessage


getContentsUTF8 :: IO String
getContentsUTF8 = do
    hSetEncoding stdin utf8
    getContents


---------------------------------------------------------------------
-- DATA.GENERICS

data Box = forall a . Data a => Box a

gzip :: Data a => (forall b . Data b => b -> b -> c) -> a -> a -> Maybe [c]
gzip f x y | toConstr x /= toConstr y = Nothing
           | otherwise = Just $ zipWith op (gmapQ Box x) (gmapQ Box y)
         -- unsafeCoerce is safe because gmapQ on the same constr gives the same fields
         -- in the same order
    where op (Box x) (Box y) = f x (unsafeCoerce y)


---------------------------------------------------------------------
-- DATA.GENERICS.UNIPLATE.OPERATIONS

universeParent :: Data a => a -> [(Maybe a, a)]
universeParent x = (Nothing,x) : f x
    where
        f :: Data a => a -> [(Maybe a, a)]
        f x = concat [(Just x, y) : f y | y <- children x]

universeParentBi :: (Data a, Data b) => a -> [(Maybe b, b)]
universeParentBi = concatMap universeParent . childrenBi


---------------------------------------------------------------------
-- SYSTEM.FILEPATTERN

-- | Returns true if the pattern matches the string. For example:
--
-- >>> let isSpec = wildcardMatch "**.*Spec"
-- >>> isSpec "Example"
-- False
-- >>> isSpec "ExampleSpec"
-- True
-- >>> isSpec "Namespaced.ExampleSpec"
-- True
-- >>> isSpec "Deeply.Nested.ExampleSpec"
-- True
--
-- See this issue for details: <https://github.com/ndmitchell/hlint/issues/402>.
wildcardMatch :: FilePattern -> String -> Bool
wildcardMatch p = matchWildcard (compileWildcard p)

-- | A pre-compiled matcher equivalent to 'wildcardMatch', avoiding repeated
--   string replacement and glob parsing on every match attempt.
data WildcardMatcher
    = WmAny
    | WmSingleSeg
    | WmExact !String
    | WmPrefixDot !String
    | WmSuffixDot !String
    | WmPrefixOne !String
    | WmSuffixInLastSeg !String
    | WmContainsSeg !String
    | WmFallback !(String -> Bool)

isSep :: Char -> Bool
isSep c = c == '.' || c == '/'
{-# INLINE isSep #-}

normDots :: String -> String
normDots = map (\c -> if c == '/' then '.' else c)

normSlashes :: String -> String
normSlashes = map (\c -> if c == '.' then '/' else c)

-- | Compile a 'FilePattern' where @""@ matches anything (as used in
--   @Classify@ and @Hint.Restrict@ @within@ clauses).
compileWildcardOrAny :: FilePattern -> WildcardMatcher
compileWildcardOrAny "" = WmAny
compileWildcardOrAny p = compileWildcard p

-- | Compile a 'FilePattern' with exact 'wildcardMatch' semantics.
compileWildcard :: FilePattern -> WildcardMatcher
compileWildcard p
    | norm == "**" = WmAny
    | norm == "*" = WmSingleSeg
    | '*' `notElem` norm = WmExact norm
    | Just mid <- stripPrefix "**." norm >>= stripSuffix ".**"
    , not (null mid), '*' `notElem` mid, '.' `notElem` mid = WmContainsSeg mid
    | Just pre <- stripSuffix ".**" norm
    , not (null pre), '*' `notElem` pre = WmPrefixDot pre
    | Just suf <- stripPrefix "**." norm
    , not (null suf), '*' `notElem` suf = WmSuffixDot suf
    | Just pre <- stripSuffix ".*" norm
    , not (null pre), '*' `notElem` pre = WmPrefixOne pre
    | Just suf <- stripPrefix "**.*" norm
    , '*' `notElem` suf, '.' `notElem` suf = WmSuffixInLastSeg suf
    | otherwise =
        let !pat = normSlashes p
            !fn = (pat ?==)
         in WmFallback (fn . normSlashes)
  where
    !norm = normDots p

matchWildcard :: WildcardMatcher -> String -> Bool
matchWildcard WmAny _ = True
matchWildcard WmSingleSeg m = not (any isSep m)
matchWildcard (WmExact s) m = eqNorm s m
matchWildcard (WmPrefixDot pre) m = matchPrefixDot pre m
matchWildcard (WmSuffixDot suf) m = matchSuffixDot suf m
matchWildcard (WmPrefixOne pre) m = matchPrefixOne pre m
matchWildcard (WmSuffixInLastSeg suf) m = suf `isSuffixOf` lastSeg m
matchWildcard (WmContainsSeg seg) m = containsSeg seg m
matchWildcard (WmFallback f) m = f m
{-# INLINE matchWildcard #-}

eqNorm :: String -> String -> Bool
eqNorm [] [] = True
eqNorm (a : as) (b : bs) = (a == b || (a == '.' && b == '/')) && eqNorm as bs
eqNorm _ _ = False

matchPrefixDot :: String -> String -> Bool
matchPrefixDot [] [] = True
matchPrefixDot [] (c : _) = isSep c
matchPrefixDot (a : as) (b : bs) = (a == b || (a == '.' && b == '/')) && matchPrefixDot as bs
matchPrefixDot _ _ = False

matchPrefixOne :: String -> String -> Bool
matchPrefixOne [] (c : rest) = isSep c && not (any isSep rest)
matchPrefixOne (a : as) (b : bs) = (a == b || (a == '.' && b == '/')) && matchPrefixOne as bs
matchPrefixOne _ _ = False

matchSuffixDot :: String -> String -> Bool
matchSuffixDot suf m = eqNorm suf m || go m
  where
    go [] = False
    go (c : cs)
        | isSep c && eqNorm suf cs = True
        | otherwise = go cs

lastSeg :: String -> String
lastSeg s = go s s
  where
    go best [] = best
    go best (c : cs)
        | isSep c = go cs cs
        | otherwise = go best cs

containsSeg :: String -> String -> Bool
containsSeg seg = go
  where
    go s = matchSeg seg s || skip s
    matchSeg [] [] = True
    matchSeg [] (c : _) = isSep c
    matchSeg (a : as) (b : bs) = a == b && matchSeg as bs
    matchSeg _ _ = False
    skip [] = False
    skip (c : cs)
        | isSep c = go cs
        | otherwise = skip cs
