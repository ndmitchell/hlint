module GHC.Util.DynFlags (initGlobalDynFlags, baseDynFlags, baseParserOpts, withExtensions, readPragmas, readPragmasSB) where

import Data.IORef
import GHC.Data.StringBuffer (StringBuffer, stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Session
import GHC.LanguageExtensions.Type (Extension)
import GHC.Parser.Header (getOptions)
import GHC.Parser.Lexer (ParserOpts)
import GHC.Types.SourceError (handleSourceError)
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
      else do
        (withPragmas, _, _) <- parseDynamicFilePragma flags opts
        pure $ Right $ withPragmas `gopt_set` Opt_KeepRawTokenStream
    where
        report :: Show e => e -> IO (Either String DynFlags)
        report = pure . Left . show
