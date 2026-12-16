{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ViewPatterns #-}

module GHC.All(
    CppFlags(..), ParseFlags(..), defaultParseFlags,
    PreparedParseFlags, prepareParseFlags, configPreparedParseFlags,
    parseFlagsAddFixities, parseFlagsSetLanguage,
    ParseError(..), ModuleEx(..),
    parseModuleEx, parseModuleExPrepared, createModuleEx, createModuleExWithFixities,
    modComments, firstDeclComments,
    parseExpGhcWithMode, parseImportDeclGhcWithMode, parseDeclGhcWithMode,
    parseExpPrepared, parseImportDeclPrepared, parseDeclPrepared,
    ) where

import GHC.Driver.Ppr
import Control.Monad.Trans.Except
import Control.Monad.IO.Class
import Data.Bits ((.|.), (.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Unsafe qualified as BSU
import Data.Char
import Data.List
import Data.List.NonEmpty qualified as NE
import Data.List.Extra
import Data.HashSet qualified as Set
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Word (Word8, Word64)
import Foreign.Ptr (plusPtr)
import Foreign.Storable (peek)
import System.FilePath (takeExtension)
import System.IO.Extra
import System.IO.Unsafe (unsafeDupablePerformIO)
import Util
import Timing
import Language.Preprocessor.Cpphs
import Language.Preprocessor.Unlit (unlit)
import Fixity
import Extension
import GHC.Data.FastString
import GHC.Data.Strict qualified as Strict
import GHC.Data.StringBuffer (StringBuffer, stringBufferFromByteString, stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Parser qualified
import GHC.Parser.PostProcess (runPV, unECP)

import GHC.Hs hiding (comments)
import GHC.Types.SrcLoc
import GHC.Types.Fixity
import GHC.Types.Error
import GHC.Driver.Errors.Types

import GHC.Utils.Error
import GHC.Parser.Lexer hiding (context)
import GHC.LanguageExtensions.Type
import GHC.Driver.Session hiding (extensions)
import GHC.Data.Bag
import Data.Generics.Uniplate.DataOnly

import GHC.Util.Fixity (FixityTable, applyFixitiesDeclWith, applyFixitiesExprWith, applyFixitiesModuleWith, extendFixityTable, fixitiesFromModule, mkFixityTable)
import Language.Haskell.GhclibParserEx.GHC.Driver.Session

import GHC.Util

-- | What C pre processor should be used.
data CppFlags
    = CppSimple -- ^ Lines prefixed with @#@ are stripped.
    | Cpphs CpphsOptions -- ^ The @cpphs@ library is used.

-- | Created with 'defaultParseFlags', used by 'parseModuleEx'.
data ParseFlags = ParseFlags
    {cppFlags :: CppFlags -- ^ How the file is preprocessed (defaults to 'NoCpp').
    ,baseLanguage :: Maybe Language -- ^ Base language (e.g. Haskell98, Haskell2010), defaults to 'Nothing'.
    ,enabledExtensions :: [Extension] -- ^ List of extensions enabled for parsing, defaults to many non-conflicting extensions.
    ,disabledExtensions :: [Extension] -- ^ List of extensions disabled for parsing, usually empty.
    ,fixities :: [FixityInfo] -- ^ List of fixities to be aware of, defaults to those defined in @base@.
    }

-- | Default value for 'ParseFlags'.
defaultParseFlags :: ParseFlags
defaultParseFlags = ParseFlags CppSimple Nothing defaultExtensions [] defaultFixities

-- | Given some fixities, add them to the existing fixities in 'ParseFlags'.
parseFlagsAddFixities :: [FixityInfo] -> ParseFlags -> ParseFlags
parseFlagsAddFixities fx x = x{fixities = fx ++ fixities x}

parseFlagsSetLanguage :: (Maybe Language, ([Extension], [Extension])) -> ParseFlags -> ParseFlags
parseFlagsSetLanguage (l, (es, ds)) x = x{baseLanguage = l, enabledExtensions = es, disabledExtensions = ds}


runCpp :: CppFlags -> FilePath -> String -> IO String
runCpp CppSimple _ x = pure $ unlines [if "#" `isPrefixOf` trimStart x then "" else x | x <- lines x]
runCpp (Cpphs o) file x = dropLine <$> runCpphs o file x
    where
        -- LINE pragmas always inserted when locations=True
        dropLine (line1 -> (a,b)) | "{-# LINE " `isPrefixOf` a = b
        dropLine x = x

---------------------------------------------------------------------
-- PARSING

-- | A parse error.
data ParseError = ParseError
    { parseErrorLocation :: SrcSpan -- ^ Location of the error.
    , parseErrorMessage :: String  -- ^ Message about the cause of the error.
    , parseErrorContents :: String -- ^ Snippet of several lines (typically 5) including a @>@ character pointing at the faulty line.
    }

-- | Result of 'parseModuleEx', representing a parsed module.
data ModuleEx = ModuleEx {
    ghcModule :: Located (HsModule GhcPs),
    -- | All comments in the module, computed lazily on first demand.
    ghcComments :: [LEpaComment],
    -- | Conservative flag indicating whether the module's source may contain
    --   an @HLINT@ comment pragma or a malformed GHC directive comment.
    --   When 'False', both @Apply@'s comment pragma reader and @Hint.Comment@
    --   can skip walking all 'EpAnn's in the AST.
    hasInterestingComments :: !Bool,
    -- | Conservative flag indicating whether the module's source may contain
    --   a Template Haskell declaration quote (@[d| ... |]@). When 'False',
    --   no nested 'HsDecl' or 'AnnDecl' can exist inside expressions.
    hasDecBracket :: !Bool,
    -- | Cached header + first-decl @LANGUAGE@ pragmas, computed lazily once.
    modLangPragmas :: [(LEpaComment, [String])],
    -- | Cached header + first-decl @OPTIONS_GHC@ / @OPTIONS@ pragmas.
    modOptFlags :: [(LEpaComment, [String])],
    -- | Cached flat list of extension names from 'modLangPragmas'.
    modLangExts :: [String],
    -- | Cached set of extension names from 'modLangPragmas'.
    modLangExtSet :: Set.HashSet String,
    -- | Cached parsed 'Extension' values from 'modLangPragmas'.
    modParsedExts :: [Extension]
}

mkModuleEx :: Bool -> Bool -> Located (HsModule GhcPs) -> ModuleEx
mkModuleEx = mkModuleExWithPragmas Nothing

mkModuleExWithPragmas :: Maybe [(LEpaComment, String)] -> Bool -> Bool -> Located (HsModule GhcPs) -> ModuleEx
mkModuleExWithPragmas mHdrPragmas interesting decBr ast = ModuleEx
    { ghcModule = ast
    , ghcComments = universeBi ast
    , hasInterestingComments = interesting
    , hasDecBracket = decBr
    , modLangPragmas = lp
    , modOptFlags = flags allPs
    , modLangExts = flatExts
    , modLangExtSet = Set.fromList flatExts
    , modParsedExts = mapMaybe readExtension flatExts
    }
  where
    allPs = case mHdrPragmas of
        Just ps -> ps
        Nothing -> pragmas (comments (hsmodAnn (hsmodExt (unLoc ast)))) ++ pragmas firstDeclAnns
    firstDeclAnns = case hsmodDecls (unLoc ast) of
        [] -> EpaCommentsBalanced [] []
        L ann _ : _ -> comments ann
    lp = languagePragmas allPs
    flatExts = concatMap snd lp

-- | Extract just the list of a modules' leading comments (pragmas).
modComments :: ModuleEx -> EpAnnComments
modComments = comments . hsmodAnn . hsmodExt . unLoc . ghcModule

-- | Extract comments associated with the first declaration of a module.
firstDeclComments :: ModuleEx -> EpAnnComments
firstDeclComments m =
  case hsmodDecls . unLoc . ghcModule $ m of
        [] -> EpaCommentsBalanced [] []
        L ann _ : _ -> comments ann

-- | The error handler invoked when GHC parsing has failed.
ghcFailOpParseModuleEx :: String
                       -> FilePath
                       -> String
                       -> (SrcSpan, SDoc)
                       -> IO (Either ParseError ModuleEx)
ghcFailOpParseModuleEx ppstr file str (loc, err) = do
   let pe = case loc of
            RealSrcSpan r _ -> context (srcSpanStartLine r) ppstr
            _ -> ""
       msg = GHC.Driver.Ppr.showSDoc baseDynFlags err
   pure $ Left $ ParseError loc msg pe

-- GHC extensions to enable/disable given HSE parse flags.
ghcExtensionsFromParseFlags :: ParseFlags -> ([Extension], [Extension])
ghcExtensionsFromParseFlags ParseFlags{enabledExtensions=es, disabledExtensions=ds}= (es, ds)

-- GHC fixities given HSE parse flags.
ghcFixitiesFromParseFlags :: ParseFlags -> [(String, GHC.Types.Fixity.Fixity)]
ghcFixitiesFromParseFlags = map toFixity . fixities

{-# NOINLINE defaultFixityTable #-}
defaultFixityTable :: FixityTable
defaultFixityTable = mkFixityTable (map toFixity defaultFixities)

fixityTableFromParseFlags :: ParseFlags -> FixityTable
fixityTableFromParseFlags parseMode
  | fixities parseMode == defaultFixities = defaultFixityTable
  | otherwise = mkFixityTable (ghcFixitiesFromParseFlags parseMode)

-- These next two functions get called from 'Config/Yaml.hs' for user
-- defined hint rules.

-- | Pre-built parse environment for YAML hint configuration expressions,
--   declarations, and imports (built once per process).
{-# NOINLINE configPreparedParseFlags #-}
configPreparedParseFlags :: PreparedParseFlags
configPreparedParseFlags =
  prepareParseFlags defaultParseFlags{enabledExtensions = configExtensions, disabledExtensions = []}

configFakeLoc :: RealSrcLoc
configFakeLoc = mkRealSrcLoc (fsLit "<interactive>") 1 1

parseExpPrepared :: PreparedParseFlags -> String -> ParseResult (LHsExpr GhcPs)
parseExpPrepared PreparedParseFlags{ppfExactParserOpts = popts, ppfFixityTable = table} s =
  case unP (GHC.Parser.parseExpression >>= runPV . unECP) (initParserState popts (stringToStringBuffer s) configFakeLoc) of
    POk pst a -> POk pst $ applyFixitiesExprWith table a
    f@PFailed{} -> f

parseImportDeclPrepared :: PreparedParseFlags -> String -> ParseResult (LImportDecl GhcPs)
parseImportDeclPrepared PreparedParseFlags{ppfExactParserOpts = popts} s =
  unP GHC.Parser.parseImport (initParserState popts (stringToStringBuffer s) configFakeLoc)

parseDeclPrepared :: PreparedParseFlags -> String -> ParseResult (LHsDecl GhcPs)
parseDeclPrepared PreparedParseFlags{ppfExactParserOpts = popts, ppfFixityTable = table} s =
  case unP GHC.Parser.parseDeclaration (initParserState popts (stringToStringBuffer s) configFakeLoc) of
    POk pst a -> POk pst $ applyFixitiesDeclWith table a
    f@PFailed{} -> f

parseExpGhcWithMode :: ParseFlags -> String -> ParseResult (LHsExpr GhcPs)
parseExpGhcWithMode parseMode = parseExpPrepared (prepareParseFlags parseMode)

parseImportDeclGhcWithMode :: ParseFlags -> String -> ParseResult (LImportDecl GhcPs)
parseImportDeclGhcWithMode parseMode = parseImportDeclPrepared (prepareParseFlags parseMode)

parseDeclGhcWithMode :: ParseFlags -> String -> ParseResult (LHsDecl GhcPs)
parseDeclGhcWithMode parseMode = parseDeclPrepared (prepareParseFlags parseMode)

-- | Create a 'ModuleEx' from a GHC module. It is assumed the incoming
-- parsed module has not been adjusted to account for operator
-- fixities (it uses the HLint default fixities).
createModuleEx :: Located (HsModule GhcPs) -> ModuleEx
createModuleEx ast =
  mkModuleEx True True (applyFixitiesModuleWith (extendFixityTable (fixitiesFromModule ast) defaultFixityTable) ast)

createModuleExWithFixities :: [(String, Fixity)] -> Located (HsModule GhcPs) -> ModuleEx
createModuleExWithFixities fixities ast =
  mkModuleEx True True (applyFixitiesModuleWith (mkFixityTable (fixitiesFromModule ast ++ fixities)) ast)

impliedEnables :: Extension -> [Extension]
impliedEnables ext = ext : fst (extensionImplies ext)

impliedDisables :: Extension -> [Extension]
impliedDisables ext = ext : snd (extensionImplies ext)

parseFileWithOpts :: FilePath -> ParserOpts -> StringBuffer -> ParseResult (Located (HsModule GhcPs))
parseFileWithOpts filename popts sb =
  unP GHC.Parser.parseModule (initParserState popts sb loc)
  where
    loc = mkRealSrcLoc (mkFastString filename) 1 1

utf8Bom :: BS.ByteString
utf8Bom = BS.pack [0xEF, 0xBB, 0xBF]

decBracketBS :: BS.ByteString
decBracketBS = BS8.pack "[d|"

hasDecBracketBS :: BS.ByteString -> Bool
hasDecBracketBS = BS.isInfixOf decBracketBS

hasDecBracketStr :: String -> Bool
hasDecBracketStr ('[':'d':'|':_) = True
hasDecBracketStr (_:xs) = hasDecBracketStr xs
hasDecBracketStr [] = False

-- | Pre-computed parse environment shared across all files in a run, avoiding
--   re-expanding extension implications and rebuilding the base 'FixityTable'
--   for every file.
data PreparedParseFlags = PreparedParseFlags
  { ppfFlags :: !ParseFlags
  , ppfFlagsWithExts :: DynFlags
  , ppfParserOptsWithComments :: ParserOpts
  , ppfParserOptsNoComments :: ParserOpts
  , ppfExactParserOpts :: ParserOpts
  , ppfFixityTable :: FixityTable
  , ppfCppCheck :: !(BS.ByteString -> Bool)
  }

prepareParseFlags :: ParseFlags -> PreparedParseFlags
prepareParseFlags flags = PreparedParseFlags
  { ppfFlags = flags
  , ppfFlagsWithExts = flagsWithExts
  , ppfParserOptsWithComments = initParserOpts (flagsWithLang `gopt_set` Opt_KeepRawTokenStream)
  , ppfParserOptsNoComments = initParserOpts flagsWithLang
  , ppfExactParserOpts = initParserOpts (lang_set (withExtensions enable disable) (baseLanguage flags))
  , ppfFixityTable = fixityTableFromParseFlags flags
  , ppfCppCheck = mkNeedsCppBS (cppFlags flags)
  }
  where
    (enable, disable) = ghcExtensionsFromParseFlags flags
    impliedEnabled = concatMap impliedEnables enable
    impliedDisabled = concatMap impliedDisables disable
    flagsWithExts = withExtensions impliedEnabled impliedDisabled
    flagsWithLang = lang_set flagsWithExts (baseLanguage flags)

-- | Conservative, sound byte check for whether preprocessing can possibly
--   change the input bytes. When 'False', 'runCpp' is guaranteed to return
--   the input unchanged (after stripping cpphs's leading @{-# LINE 1 ... #-}@),
--   so we can parse directly from the UTF-8 'ByteString' without unpacking to
--   'String', running @cpphs@, or re-reading pragmas.
mkNeedsCppBS :: CppFlags -> BS.ByteString -> Bool
mkNeedsCppBS CppSimple = hasHashLine
mkNeedsCppBS (Cpphs o)
  | not (null (preInclude o)) = const True
  | otherwise = \bs ->
      hasHashLine bs
        || (checkC89 && hasTwoBytes 47 42 bs)    -- "/*"
        || (checkEol && hasTwoBytes 47 47 bs)    -- "//"
        || (checkAnsi && (hasBackslashNL bs || hasTwoBytes 35 35 bs)) -- "\\\n" / "##"
        || (checkMacros && (hasDunderMacro bs || any (`BS.isInfixOf` bs) otherMacros))
  where
    !bo = boolopts o
    !checkC89 = stripC89 bo
    !checkEol = stripEol bo
    !checkAnsi = ansi bo
    !checkMacros = macros bo
    allMacros =
      map (BS8.pack . fst) (defines o)
        ++ [BS8.pack "__FILE__", BS8.pack "__LINE__", BS8.pack "__DATE__", BS8.pack "__TIME__"]
    (dunderMacros, otherMacros) = partition (BS.isPrefixOf dunderBS) allMacros
    dunderBS = BS8.pack "__"

    hasDunderMacro bs = scan 0
      where
        !len = BS.length bs
        scan !pos
          | pos + 2 >= len = False
          | otherwise = case BS.elemIndex 95 (BSU.unsafeDrop pos bs) of -- '_'
              Nothing -> False
              Just rel ->
                let !i = pos + rel
                 in if i + 1 < len && BSU.unsafeIndex bs (i + 1) == 95
                      then any (\m -> BS.isPrefixOf m (BSU.unsafeDrop i bs)) dunderMacros || scan (i + 2)
                      else scan (i + 1)

-- | Whether any line starts with optional horizontal/vertical whitespace followed by @#@.
hasHashLine :: BS.ByteString -> Bool
hasHashLine bs = checkLineStart 0
  where
    !len = BS.length bs
    checkLineStart !i
      | i >= len = False
      | otherwise =
          let !b = BSU.unsafeIndex bs i
           in (b == 35) -- '#'
                || if b == 32 || b == 9 || b == 13 || b == 12 || b == 11
                     then checkLineStart (i + 1)
                     else nextLine i
    nextLine !i = case BS.elemIndex 10 (BSU.unsafeDrop i bs) of -- '\n'
      Nothing -> False
      Just rel -> checkLineStart (i + rel + 1)

hasTwoBytes :: Word8 -> Word8 -> BS.ByteString -> Bool
hasTwoBytes !b0 !b1 bs = scan 0
  where
    !len = BS.length bs
    scan !pos
      | pos + 1 >= len = False
      | otherwise = case BS.elemIndex b0 (BSU.unsafeDrop pos bs) of
          Nothing -> False
          Just rel ->
            let !i = pos + rel
             in (i + 1 < len && BSU.unsafeIndex bs (i + 1) == b1) || scan (i + 1)

hasBackslashNL :: BS.ByteString -> Bool
hasBackslashNL bs = scan 0
  where
    !len = BS.length bs
    scan !pos
      | pos + 1 >= len = False
      | otherwise = case BS.elemIndex 92 (BSU.unsafeDrop pos bs) of -- '\\'
          Nothing -> False
          Just rel ->
            let !i = pos + rel
             in (i + 1 < len && let !c = BSU.unsafeIndex bs (i + 1) in c == 10 || c == 13) || scan (i + 1)

-- | Parse a Haskell module. Applies the C pre processor, and uses
-- best-guess fixity resolution if there are ambiguities.  The
-- filename @-@ is treated as @stdin@. Requires some flags (often
-- 'defaultParseFlags'), the filename, and optionally the contents of
-- that file.
--
-- Note that certain programs, e.g. @main = do@ successfully parse
-- with GHC, but then fail with an error in the renamer. These
-- programs will return a successful parse.
parseModuleEx :: ParseFlags -> FilePath -> Maybe String -> IO (Either ParseError ModuleEx)
parseModuleEx flags = parseModuleExPrepared (prepareParseFlags flags)

-- | Like 'parseModuleEx', reusing pre-computed 'DynFlags' and 'FixityTable'.
parseModuleExPrepared :: PreparedParseFlags -> FilePath -> Maybe String -> IO (Either ParseError ModuleEx)
parseModuleExPrepared PreparedParseFlags{ppfFlags = flags, ppfFlagsWithExts = flagsWithExts, ppfParserOptsWithComments = poptsWithComments, ppfParserOptsNoComments = poptsNoComments, ppfFixityTable = baseFixTable, ppfCppCheck = needsCpp} file mstr = timedIO "Parse" file $ runExceptT $ do
  case mstr of
    Nothing | nativeNewline /= CRLF -> do
      rawBytes <- liftIO (if file == "-" then BS.getContents else BS.readFile file)
      if not (isValidUtf8 rawBytes)
        then do
          -- Fall back to text decoding so invalid UTF-8 raises the same error as before.
          str <- liftIO (if file == "-" then pure (T.unpack (T.decodeUtf8 rawBytes)) else readFileUTF8' file)
          parseFromString str
        else do
          let !bytes = fromMaybe rawBytes (BS.stripPrefix utf8Bom rawBytes)
              !sb0 = stringBufferFromByteString bytes
              lazyStr = T.unpack (T.decodeUtf8 bytes)
              !interesting = hasCandidateBlockComment bytes
              !decBr = hasDecBracketBS bytes
          -- Fast path for standard .hs files with simple ASCII header pragmas:
          -- extracts LANGUAGE/OPTIONS_GHC pragmas directly, skips getOptions and
          -- parseDynamicFilePragma, reuses prebuilt ParserOpts when extensionFlags
          -- are unchanged, and disables Opt_KeepRawTokenStream when no other
          -- comments are needed.
          case if isLhs then Nothing else scanHeaderPragmasBS file bytes of
            Just (hdrPragmas, extChanges) -> do
              let (!extChanged, !df1) = applyFastExtList extChanges flagsWithExts
                  !dynFlags = if isNothing (baseLanguage flags) then df1 else lang_set df1 (baseLanguage flags)
                  !runCppHere = xopt Cpp dynFlags && needsCpp bytes
              if not runCppHere
                then do
                  let !popts
                        | not extChanged = if interesting then poptsWithComments else poptsNoComments
                        | otherwise = initParserOpts (if interesting then dynFlags `gopt_set` Opt_KeepRawTokenStream else dynFlags)
                      !mPragmas = if interesting then Nothing else Just hdrPragmas
                  finishParseWithOpts mPragmas popts sb0 lazyStr interesting decBr
                else do
                  str <- liftIO $ runCpp (cppFlags flags) file lazyStr
                  let !sb1 = stringToStringBuffer str
                  df <- withExceptT (parsePragmasErr str) $ ExceptT (readPragmasSB flagsWithExts file sb1)
                  let !dynFlags' = lang_set df $ baseLanguage flags
                  finishParse dynFlags' sb1 str (hasCandidateBlockCommentStr str) (hasDecBracketStr str)
            Nothing -> do
              -- Fallback: read pragmas via GHC and parse with Opt_KeepRawTokenStream.
              dynFlags <- withExceptT (parsePragmasErr lazyStr) $ ExceptT (readPragmasSB flagsWithExts file sb0)
              dynFlags <- pure $ lang_set dynFlags $ baseLanguage flags
              let !runCppHere = xopt Cpp dynFlags && needsCpp bytes
              if not runCppHere && not isLhs
                then finishParse dynFlags sb0 lazyStr interesting decBr
                else do
                  str <- if not runCppHere then pure lazyStr else liftIO $ runCpp (cppFlags flags) file lazyStr
                  let !sb1 = stringToStringBuffer (if isLhs then unlit file str else str)
                  dynFlags' <-
                    if not runCppHere
                      then pure dynFlags
                      else do
                        df <- withExceptT (parsePragmasErr str) $ ExceptT (readPragmasSB flagsWithExts file (if isLhs then stringToStringBuffer str else sb1))
                        pure $ lang_set df $ baseLanguage flags
                  finishParse dynFlags' sb1 str (hasCandidateBlockCommentStr str) (hasDecBracketStr str)
    _ -> do
      str <- case mstr of
        Just x -> pure x
        Nothing | file == "-" -> liftIO getContentsUTF8
                | otherwise -> liftIO $ readFileUTF8' file
      parseFromString str
  where
    isLhs = takeExtension file == ".lhs"

    parseFromString str0 = do
      let str1 = dropPrefix "\65279" str0 -- Remove the BOM if it exists, see #130.
          !sb0 = stringToStringBuffer str1
      dynFlags <- withExceptT (parsePragmasErr str1) $ ExceptT (readPragmasSB flagsWithExts file sb0)
      dynFlags <- pure $ lang_set dynFlags $ baseLanguage flags
      str <- if not (xopt Cpp dynFlags) then pure str1 else liftIO $ runCpp (cppFlags flags) file str1
      let !sb1 = if not (xopt Cpp dynFlags) && not isLhs then sb0 else stringToStringBuffer (if isLhs then unlit file str else str)
      dynFlags <- if not (xopt Cpp dynFlags) then pure dynFlags
                  else withExceptT (parsePragmasErr str) $ ExceptT (readPragmasSB flagsWithExts file (if isLhs then stringToStringBuffer str else sb1))
      dynFlags <- pure $ lang_set dynFlags $ baseLanguage flags
      finishParse dynFlags sb1 str (hasCandidateBlockCommentStr str) (hasDecBracketStr str)

    finishParse dynFlags =
      finishParseWithOpts Nothing (initParserOpts dynFlags)

    finishParseWithOpts mHdrPragmas popts sb errStr interesting decBr =
      case parseFileWithOpts file popts sb of
        POk s a -> do
          let errs = bagToList . getMessages $ GhcPsMessage <$> snd (getPsMessages s)
          if not $ null errs then
            ExceptT $ parseFailureErr errStr $ NE.fromList errs
          else do
            let !table = extendFixityTable (fixitiesFromModule a) baseFixTable
            pure $ mkModuleExWithPragmas mHdrPragmas interesting decBr (applyFixitiesModuleWith table a)
        PFailed s ->
          ExceptT $ parseFailureErr errStr $ NE.fromList . bagToList . getMessages $ GhcPsMessage <$> snd (getPsMessages s)

    -- If parsing pragmas fails, synthesize a parse error from the
    -- error message.
    parsePragmasErr src msg =
      let loc = mkSrcLoc (mkFastString file) (1 :: Int) (1 :: Int)
      in ParseError (mkSrcSpan loc loc) msg src

    parseFailureErr ppstr errs =
      let errMsg = NE.head errs
          loc = errMsgSpan errMsg
          doc = pprLocMsgEnvelopeDefault errMsg
      in ghcFailOpParseModuleEx ppstr file ppstr (loc, doc)

-- | Strict RFC 3629 UTF-8 validation with zero heap allocation and an
--   8-byte-at-a-time ASCII fast path.
isValidUtf8 :: BS.ByteString -> Bool
isValidUtf8 bs = unsafeDupablePerformIO $ BSU.unsafeUseAsCStringLen bs $ \(ptr, len) ->
  let go !i
        | i + 8 <= len = do
            w <- peek (ptr `plusPtr` i) :: IO Word64
            if (w .&. 0x8080808080808080) == 0
              then go (i + 8)
              else pure (checkBytes i)
        | otherwise = pure (checkBytes i)
   in go 0
  where
    !n = BS.length bs
    isCont b = b >= 0x80 && b <= 0xBF
    {-# INLINE isCont #-}
    checkBytes !i
      | i >= n = True
      | otherwise =
          let !b0 = BSU.unsafeIndex bs i
           in if b0 < 0x80
                then checkBytes (i + 1)
                else if b0 >= 0xC2 && b0 <= 0xDF
                  then i + 1 < n && isCont (BSU.unsafeIndex bs (i + 1)) && checkBytes (i + 2)
                  else if b0 == 0xE0
                    then i + 2 < n
                      && let !b1 = BSU.unsafeIndex bs (i + 1) in b1 >= 0xA0 && b1 <= 0xBF
                      && isCont (BSU.unsafeIndex bs (i + 2))
                      && checkBytes (i + 3)
                    else if (b0 >= 0xE1 && b0 <= 0xEC) || (b0 >= 0xEE && b0 <= 0xEF)
                      then i + 2 < n
                        && isCont (BSU.unsafeIndex bs (i + 1))
                        && isCont (BSU.unsafeIndex bs (i + 2))
                        && checkBytes (i + 3)
                      else if b0 == 0xED
                        then i + 2 < n
                          && let !b1 = BSU.unsafeIndex bs (i + 1) in b1 >= 0x80 && b1 <= 0x9F
                          && isCont (BSU.unsafeIndex bs (i + 2))
                          && checkBytes (i + 3)
                        else if b0 == 0xF0
                          then i + 3 < n
                            && let !b1 = BSU.unsafeIndex bs (i + 1) in b1 >= 0x90 && b1 <= 0xBF
                            && isCont (BSU.unsafeIndex bs (i + 2))
                            && isCont (BSU.unsafeIndex bs (i + 3))
                            && checkBytes (i + 4)
                          else if b0 >= 0xF1 && b0 <= 0xF3
                            then i + 3 < n
                              && isCont (BSU.unsafeIndex bs (i + 1))
                              && isCont (BSU.unsafeIndex bs (i + 2))
                              && isCont (BSU.unsafeIndex bs (i + 3))
                              && checkBytes (i + 4)
                            else b0 == 0xF4
                                && i + 3 < n
                                && let !b1 = BSU.unsafeIndex bs (i + 1) in b1 >= 0x80 && b1 <= 0x8F
                                && isCont (BSU.unsafeIndex bs (i + 2))
                                && isCont (BSU.unsafeIndex bs (i + 3))
                                && checkBytes (i + 4)

-- | Conservative, sound byte scan for whether a source file could contain
--   any block comment that matches @Config.Haskell.readComment@ (@HLINT@
--   pragmas) or @Hint.Comment.commentHint@ (malformed pragmas ending in
--   @#-}@ without @{-#@, or block comments starting with a GHC directive).
--   Never returns 'False' when a match is possible; returns 'True' on any
--   potential match or ambiguity so the caller falls back to 'ghcComments'.
hasCandidateBlockComment :: BS.ByteString -> Bool
hasCandidateBlockComment bs = scan 0
  where
    !len = BS.length bs

    scan :: Int -> Bool
    scan !pos
      | pos + 3 >= len = False
      | otherwise = case BS.elemIndex 123 (BSU.unsafeDrop pos bs) of -- '{'
          Nothing -> False
          Just rel ->
            let !i = pos + rel
             in if i + 1 < len && BSU.unsafeIndex bs (i + 1) == 45 -- '-'
                  then checkAt (i + 2) || scan (i + 2)
                  else scan (i + 1)

    checkAt :: Int -> Bool
    checkAt !p
      | p >= len = True
      | BSU.unsafeIndex bs p == 35 = -- '#' -> "{-#"
          let !q = skipAsciiSpace (p + 1)
           in (q < len && BSU.unsafeIndex bs q >= 0x80)
                || matchHlintCI q
      | otherwise =
          let !q = skipAsciiSpace p
           in (q < len && BSU.unsafeIndex bs q >= 0x80)
                || matchHlintCI q
                || matchDirective q
                || endsWithHashClose p 1

    skipAsciiSpace :: Int -> Int
    skipAsciiSpace !i
      | i < len && BSU.unsafeIndex bs i <= 32 = skipAsciiSpace (i + 1)
      | otherwise = i

    -- Match "hlint" case-insensitively at index i, followed by space, '#', '-', or EOF.
    matchHlintCI :: Int -> Bool
    matchHlintCI !i
      | i + 5 > len = False
      | (BSU.unsafeIndex bs i .|. 0x20) == 104       -- h
      , (BSU.unsafeIndex bs (i + 1) .|. 0x20) == 108 -- l
      , (BSU.unsafeIndex bs (i + 2) .|. 0x20) == 105 -- i
      , (BSU.unsafeIndex bs (i + 3) .|. 0x20) == 110 -- n
      , (BSU.unsafeIndex bs (i + 4) .|. 0x20) == 116 -- t
      = i + 5 == len || let b = BSU.unsafeIndex bs (i + 5) in b <= 32 || b >= 0x80 || b == 45 || b == 35
      | otherwise = False

    -- Match any of Hint.Comment's 16 directives followed by a non-ident byte.
    matchDirective :: Int -> Bool
    matchDirective !i
      | i >= len = False
      | otherwise =
          let !b = BSU.unsafeIndex bs i
           in b >= 65 && b <= 90 && any (matchWord i) directiveBS

    matchWord :: Int -> BS.ByteString -> Bool
    matchWord !i w =
      let !wl = BS.length w
       in i + wl <= len
            && BS.isPrefixOf w (BSU.unsafeDrop i bs)
            && (i + wl == len || not (isIdentByte (BSU.unsafeIndex bs (i + wl))))

    isIdentByte :: Word8 -> Bool
    isIdentByte b =
      (b >= 65 && b <= 90)
        || (b >= 97 && b <= 122)
        || (b >= 48 && b <= 57)
        || b == 95
        || b >= 0x80

    -- Scan to the matching "-}" of a non-pragma "{-" comment and check whether
    -- the byte immediately preceding "-}" is '#'. Returns True conservatively
    -- if EOF is reached before closing.
    endsWithHashClose :: Int -> Int -> Bool
    endsWithHashClose !i !depth
      | i + 1 >= len = True
      | otherwise =
          let !b0 = BSU.unsafeIndex bs i
              !b1 = BSU.unsafeIndex bs (i + 1)
           in if b0 == 123 && b1 == 45 -- "{-"
                then endsWithHashClose (i + 2) (depth + 1)
                else if b0 == 45 && b1 == 125 -- "-}"
                  then if depth == 1
                         then i > 0 && BSU.unsafeIndex bs (i - 1) == 35 -- '#'
                         else endsWithHashClose (i + 2) (depth - 1)
                  else endsWithHashClose (i + 1) depth

directiveBS :: [BS.ByteString]
directiveBS = map BS8.pack directiveStrings

directiveStrings :: [String]
directiveStrings =
  [ "LANGUAGE", "OPTIONS_GHC", "INCLUDE", "WARNING", "DEPRECATED", "MINIMAL"
  , "INLINE", "NOINLINE", "INLINABLE", "CONLIKE", "LINE", "SPECIALIZE"
  , "SPECIALISE", "UNPACK", "NOUNPACK", "SOURCE"
  ]

-- | String variant of 'hasCandidateBlockComment', avoiding @T.pack@ / @T.encodeUtf8@
--   on CPP-preprocessed or in-memory sources.
hasCandidateBlockCommentStr :: String -> Bool
hasCandidateBlockCommentStr = scan
  where
    scan ('{':'-':rest) = checkAt rest || scan rest
    scan (_:xs) = scan xs
    scan [] = False

    checkAt ('#':rest) = matchHlint (trimStart rest)
    checkAt rest =
      let trimmed = trimStart rest
       in matchHlint trimmed || matchDir trimmed || endsWithHash rest 1

    matchHlint (c1:c2:c3:c4:c5:rest)
      | toLower c1 == 'h', toLower c2 == 'l', toLower c3 == 'i', toLower c4 == 'n', toLower c5 == 't'
      = case rest of
          [] -> True
          (c:_) -> isSpace c || c == '-' || c == '#'
    matchHlint _ = False

    matchDir s@(c:_)
      | isAsciiUpper c =
          let w = takeWhile (\x -> isAlphaNum x || x == '_') s
           in w `elem` directiveStrings
    matchDir _ = False

    endsWithHash ('{':'-':xs) !d = endsWithHash xs (d + 1)
    endsWithHash ('#':'-':'}':_) 1 = True
    endsWithHash ('-':'}':xs) !d
      | d == 1 = False
      | otherwise = endsWithHash xs (d - 1)
    endsWithHash (_:xs) !d = endsWithHash xs d
    endsWithHash [] _ = True

-- | Conservative, exact fast-path scanner for leading @{-# LANGUAGE ... #-}@
--   and @{-# OPTIONS_GHC ... #-}@ header pragmas in a UTF-8 'BS.ByteString'.
--   Returns @Just (pragmas, extChanges)@ with exact 'RealSrcSpan' locations
--   matching GHC's 'EpaBlockComment's when all header pragmas are simple ASCII
--   and all options are handled by the fast path, or 'Nothing' to fall back to
--   GHC's 'getOptions' / 'parseDynamicFilePragma' / 'Opt_KeepRawTokenStream'.
scanHeaderPragmasBS :: FilePath -> BS.ByteString -> Maybe ([(LEpaComment, String)], [(Bool, Extension)])
scanHeaderPragmasBS file bs = scan 0 1 1 [] []
  where
    !len = BS.length bs
    fsFile = mkFastString file

    scan !i !line !col accP accE
      | i >= len = Just (accP, reverse accE)
      | otherwise = case BSU.unsafeIndex bs i of
          32 -> scan (i + 1) line (col + 1) accP accE -- ' '
          10 -> scan (i + 1) (line + 1) 1 accP accE -- '\n'
          13 -> Nothing -- '\r': fall back for CRLF line handling
          9  -> Nothing -- '\t': fall back for tab-stop columns
          45 | i + 1 < len && BSU.unsafeIndex bs (i + 1) == 45 -> -- "--"
                -- Check that "--" is a line comment (not an operator like "-->")
                if isLineCommentAt (i + 2)
                  then skipLine (i + 2) line accP accE
                  else finishAt i accP accE
          123 | i + 1 < len && BSU.unsafeIndex bs (i + 1) == 45 -> -- "{-"
                if i + 2 < len && BSU.unsafeIndex bs (i + 2) == 35 -- "{-#"
                  then scanPragma i line col (i + 3) line (col + 3) accP accE
                  else Nothing -- regular block comment in header: fall back
          35 -> Nothing -- '#' in header: fall back
          _ -> finishAt i accP accE

    isLineCommentAt !j
      | j >= len = True
      | otherwise = case BSU.unsafeIndex bs j of
          45 -> isLineCommentAt (j + 1) -- "---"
          b -> not (isAsciiSymbolByte b) && b < 0x80

    isAsciiSymbolByte b =
      b == 33 || b == 35 || b == 36 || b == 37 || b == 38 || b == 42
        || b == 43 || b == 46 || b == 47 || b == 58 || b == 60 || b == 61
        || b == 62 || b == 63 || b == 64 || b == 92 || b == 94 || b == 124 || b == 126

    skipLine !i !line accP accE =
      case BS.elemIndex 10 (BSU.unsafeDrop i bs) of
        Nothing -> Just (accP, reverse accE)
        Just rel -> scan (i + rel + 1) (line + 1) 1 accP accE

    scanPragma !startI !startL !startC !j !line !col accP accE
      | j >= len = Nothing
      | otherwise = case BSU.unsafeIndex bs j of
          10 -> scanPragma startI startL startC (j + 1) (line + 1) 1 accP accE
          13 -> Nothing
          9  -> Nothing
          35 | j + 2 < len
             , BSU.unsafeIndex bs (j + 1) == 45
             , BSU.unsafeIndex bs (j + 2) == 125 -> -- "#-}"
                let !endI = j + 3
                    !endC = col + 3
                    rawText = BS8.unpack (BSU.unsafeTake (endI - startI) (BSU.unsafeDrop startI bs))
                    body = trim (BS8.unpack (BSU.unsafeTake (j - (startI + 3)) (BSU.unsafeDrop (startI + 3) bs)))
                    !sp = mkRealSrcSpan (mkRealSrcLoc fsFile startL startC) (mkRealSrcLoc fsFile line endC)
                    !comm = L (EpaSpan (RealSrcSpan sp Strict.Nothing)) (EpaComment (EpaBlockComment rawText) sp)
                in case parseHeaderPragmaBody body of
                    Nothing -> Nothing
                    Just exts -> scan endI line endC ((comm, body) : accP) (reverse exts ++ accE)
          123 | j + 1 < len && BSU.unsafeIndex bs (j + 1) == 45 -> Nothing -- nested "{-"
          45  | j + 1 < len && BSU.unsafeIndex bs (j + 1) == 45 -> Nothing -- "--" inside pragma
          b   | b >= 0x80 -> Nothing -- non-ASCII inside pragma
              | otherwise -> scanPragma startI startL startC (j + 1) line (col + 1) accP accE

    finishAt !i accP accE
      | hasTrailingHeaderPragma i = Nothing
      | otherwise = Just (accP, reverse accE)

    -- Check if any "{-#" after offset i is a LANGUAGE or OPTIONS pragma.
    hasTrailingHeaderPragma !pos
      | pos + 10 >= len = False
      | otherwise = case BS.elemIndex 123 (BSU.unsafeDrop pos bs) of -- '{'
          Nothing -> False
          Just rel ->
            let !k = pos + rel
            in if k + 2 < len && BSU.unsafeIndex bs (k + 1) == 45 && BSU.unsafeIndex bs (k + 2) == 35
                 then
                   let !q = skipSp (k + 3)
                   in matchWordCI q "language" || matchWordCI q "options" || hasTrailingHeaderPragma (k + 3)
                 else hasTrailingHeaderPragma (k + 1)

    skipSp !k
      | k < len && BSU.unsafeIndex bs k <= 32 = skipSp (k + 1)
      | otherwise = k

    matchWordCI !k [] = k >= len || BSU.unsafeIndex bs k <= 32 || BSU.unsafeIndex bs k == 95 -- '_'
    matchWordCI !k (c : cs)
      | k >= len = False
      | (BSU.unsafeIndex bs k .|. 0x20) == fromIntegral (ord c) = matchWordCI (k + 1) cs
      | otherwise = False

    parseHeaderPragmaBody :: String -> Maybe [(Bool, Extension)]
    parseHeaderPragmaBody body
      | Just rest <- stripPrefixCIAscii "LANGUAGE " body = parseLangExts (splitOn "," rest)
      | Just rest <- stripPrefixCIAscii "OPTIONS_GHC " body = parseOptFlags rest
      | Just rest <- stripPrefixCIAscii "OPTIONS " body = parseOptFlags rest
      | otherwise = Nothing

    parseLangExts :: [String] -> Maybe [(Bool, Extension)]
    parseLangExts [] = Just []
    parseLangExts (raw : rest) = do
      let name = trim raw
      toggle <- parseLangName name
      more <- parseLangExts rest
      pure (toggle : more)

    parseLangName :: String -> Maybe (Bool, Extension)
    parseLangName name
      | Just ext <- lookupXFlag name = Just (True, ext)
      | Just base <- stripPrefix "No" name
      , Just ext <- lookupXFlag base = Just (False, ext)
      | otherwise = Nothing

    parseOptFlags :: String -> Maybe [(Bool, Extension)]
    parseOptFlags rest
      | any (\c -> c == '"' || c == '\'' || c == '\\') rest = Nothing
      | otherwise = go (words rest)
      where
        go [] = Just []
        go (w : ws) = case classifyFastOption w of
          Nothing -> Nothing
          Just Nothing -> go ws
          Just (Just toggle) -> (toggle :) <$> go ws

    stripPrefixCIAscii :: String -> String -> Maybe String
    stripPrefixCIAscii [] s = Just s
    stripPrefixCIAscii (p : ps) (c : cs)
      | p == c || toLower p == toLower c = stripPrefixCIAscii ps cs
    stripPrefixCIAscii _ _ = Nothing

-- | Given a line number, and some source code, put bird ticks around the appropriate bit.
context :: Int -> String -> String
context lineNo src =
    unlines $ dropWhileEnd (all isSpace) $ dropWhile (all isSpace) $
    zipWith (++) ticks $ take 5 $ drop (lineNo - 3) $ lines src ++ ["","","","",""]
    where ticks = drop (3 - lineNo) ["  ","  ","> ","  ","  "]
