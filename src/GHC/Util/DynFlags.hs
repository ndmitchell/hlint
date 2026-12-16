{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}

module GHC.Util.DynFlags
  ( initGlobalDynFlags
  , baseDynFlags
  , baseParserOpts
  , withExtensions
  , readPragmas
  , readPragmasSB
  , lookupXFlag
  , applyFastExt
  , applyFastExtList
  , classifyFastOption
  ) where

import Data.Char (isAlphaNum)
import Data.HashMap.Strict qualified as Map
import Data.IntMap.Strict qualified as IM
import Data.IORef
import Data.List (stripPrefix)
import GHC.Data.StringBuffer (StringBuffer, stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Session
import GHC.LanguageExtensions.Type (Extension)
import GHC.Parser.Header (getOptions)
import GHC.Parser.Lexer (ParserOpts)
import GHC.Types.SourceError (handleSourceError)
import GHC.Types.SrcLoc (unLoc)
import GHC.Utils.Panic (handleGhcException)
import Language.Haskell.GhclibParserEx.GHC.Settings.Config
import System.IO.Unsafe

-- The list of default enabled extensions is empty. This is because:
-- the extensions to enable/disable are set exclusively in
-- 'readPragmas' and 'withExtensions' based solely on the parse flags
-- (and source level annotations).
baseDynFlags :: DynFlags
baseDynFlags = defaultDynFlags fakeSettings

baseParserOpts :: ParserOpts
baseParserOpts = initParserOpts baseDynFlags

initGlobalDynFlags :: IO ()
initGlobalDynFlags = setUnsafeGlobalDynFlags baseDynFlags

-- | 'baseDynFlags' with extensions enabled and then disabled.
--
-- Building the flags sets one extension at a time, which allocates a lot
-- when done for every file and every rule expression. A run uses only a few
-- distinct lists, so the most recent results are kept.
withExtensions :: [Extension] -> [Extension] -> DynFlags
withExtensions enable disable = unsafeDupablePerformIO $ do
    cached <- readIORef extensionsCache
    case [flags | (e, d, flags) <- cached, e == enable, d == disable] of
        flags : _ -> pure flags
        [] -> do
            -- Setting and clearing extensions commute, so the order within each list does not matter.
            let flags = foldr (flip xopt_unset) (foldr (flip xopt_set) baseDynFlags enable) disable
            atomicModifyIORef' extensionsCache $ \entries -> (take cacheSize $ (enable, disable, flags) : entries, ())
            pure flags
    where
        cacheSize = 4

{-# NOINLINE extensionsCache #-}
extensionsCache :: IORef [([Extension], [Extension], DynFlags)]
extensionsCache = unsafePerformIO $ newIORef []

-- | Map from GHC extension flag names (e.g. @"CPP"@, @"OverloadedStrings"@)
--   to 'Extension', built once from GHC's own 'xFlags'.
{-# NOINLINE xFlagMap #-}
xFlagMap :: Map.HashMap String Extension
xFlagMap = Map.fromList [(flagSpecName f, flagSpecFlag f) | f <- xFlags]

lookupXFlag :: String -> Maybe Extension
lookupXFlag = (`Map.lookup` xFlagMap)

-- | Transitive implication table from GHC's 'impliedXFlags', keyed by
--   @fromEnum ext@. Mirrors GHC's @setExtensionFlag'@ (implications fire
--   when turning an extension on, not when turning it off).
{-# NOINLINE xImpliedMap #-}
xImpliedMap :: IM.IntMap [(Bool, Extension)]
xImpliedMap = IM.fromListWith (flip (++)) $ do
    (src, _, _) <- impliedXFlags
    pure (fromEnum src, expand [src] (direct src))
  where
    directMap :: IM.IntMap [(Bool, Extension)]
    directMap = IM.fromListWith (flip (++))
        [(fromEnum a, [(on, b)]) | (a, on, b) <- impliedXFlags]

    direct :: Extension -> [(Bool, Extension)]
    direct e = IM.findWithDefault [] (fromEnum e) directMap

    expand :: [Extension] -> [(Bool, Extension)] -> [(Bool, Extension)]
    expand _ [] = []
    expand seen ((on, e) : rest)
        | e `elem` seen = expand seen rest
        | on = (True, e) : expand (e : seen) (direct e ++ rest)
        | otherwise = (False, e) : expand (e : seen) rest

-- | Apply a single extension toggle @(turnOn, ext)@ to 'DynFlags', returning
--   @(changed, updatedDynFlags)@.
applyFastExt :: Bool -> Extension -> DynFlags -> (Bool, DynFlags)
applyFastExt on ext df =
    let (!c0, !df0) = setBit on ext df
    in if on
        then go c0 df0 (IM.findWithDefault [] (fromEnum ext) xImpliedMap)
        else (c0, df0)
  where
    setBit True e d
        | xopt e d = (False, d)
        | otherwise = (True, xopt_set d e)
    setBit False e d
        | xopt e d = (True, xopt_unset d e)
        | otherwise = (False, d)

    go !changed !d [] = (changed, d)
    go !changed !d ((b, e) : rest) =
        let (!c1, !d1) = setBit b e d
        in go (changed || c1) d1 rest

-- | Apply a list of extension toggles, returning @(anyChanged, updatedDynFlags)@.
applyFastExtList :: [(Bool, Extension)] -> DynFlags -> (Bool, DynFlags)
applyFastExtList exts df0 = go False df0 exts
  where
    go !changed !df [] = (changed, df)
    go !changed !df ((on, ext) : rest) =
        let (!c1, !df1) = applyFastExt on ext df
        in go (changed || c1) df1 rest

-- | Classify a single GHC pragma option token for the fast path:
--   - @Just (Just (on, ext))@: known @-X<Ext>@ / @-XNo<Ext>@
--   - @Just Nothing@: known parse-neutral option (@-O*@, @-w@, @-W*@, @-f(no-)warn-*@)
--   - @Nothing@: unrecognized or parse-affecting option; fall back to GHC.
classifyFastOption :: String -> Maybe (Maybe (Bool, Extension))
classifyFastOption opt
    | Just rest <- stripPrefix "-XNo" opt
    , Just ext <- lookupXFlag rest = Just (Just (False, ext))
    | Just rest <- stripPrefix "-X" opt
    , Just ext <- lookupXFlag rest = Just (Just (True, ext))
    | opt `elem` ["-O", "-O0", "-O1", "-O2", "-w"] = Just Nothing
    | Just rest <- stripPrefix "-W" opt
    , not (null rest)
    , all isSafeFlagChar rest = Just Nothing
    | Just rest <- stripPrefix "-fno-warn-" opt
    , not (null rest)
    , all isSafeFlagChar rest = Just Nothing
    | Just rest <- stripPrefix "-fwarn-" opt
    , not (null rest)
    , all isSafeFlagChar rest = Just Nothing
    | otherwise = Nothing
  where
    isSafeFlagChar c = isAlphaNum c || c == '-' || c == '_' || c == '='

applyFastOpts :: DynFlags -> [String] -> Maybe DynFlags
applyFastOpts = go
  where
    go !df [] = Just df
    go !df (o : os) = case classifyFastOption o of
        Nothing -> Nothing
        Just Nothing -> go df os
        Just (Just (on, ext)) ->
            let (_, !df') = applyFastExt on ext df
            in go df' os

-- | Read the @LANGUAGE@ and @OPTIONS_GHC@ pragmas of a file on top of flags
-- that already have the extensions from the parse flags. The header is
-- read with 'baseDynFlags'. This is @parsePragmasIntoDynFlags@ from
-- ghc-lib-parser-ex, with the extensions already set.
readPragmas :: DynFlags -> FilePath -> String -> IO (Either String DynFlags)
readPragmas flags file src = readPragmasSB flags file (stringToStringBuffer src)

-- | Like 'readPragmas', reading directly from a 'StringBuffer' without
--   decoding to 'String' and re-encoding back to UTF-8.
readPragmasSB :: DynFlags -> FilePath -> StringBuffer -> IO (Either String DynFlags)
readPragmasSB flags file sb = handleGhcException report $ handleSourceError report $ do
    let (_, opts) = getOptions baseParserOpts sb file
    if null opts
      then pure $ Right $ flags `gopt_set` Opt_KeepRawTokenStream
      else case applyFastOpts flags (map unLoc opts) of
        Just df -> pure $ Right $ df `gopt_set` Opt_KeepRawTokenStream
        Nothing -> do
            (withPragmas, _, _) <- parseDynamicFilePragma flags opts
            pure $ Right $ withPragmas `gopt_set` Opt_KeepRawTokenStream
    where
        report :: Show e => e -> IO (Either String DynFlags)
        report = pure . Left . show
