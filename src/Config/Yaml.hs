{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings, ViewPatterns, RecordWildCards, GeneralizedNewtypeDeriving, TupleSections #-}

module Config.Yaml(
    ConfigYaml,
    ConfigYamlBuiltin (..),
    ConfigYamlUser (..),
    readFileConfigYaml,
    settingsFromConfigYaml,
    isBuiltinYaml,
    ) where

import GHC.Driver.Ppr
import GHC.Driver.Errors.Types
import GHC.Types.Error hiding (Severity)

import Config.Type
import Data.Either.Extra
import Data.Maybe
import Data.List.NonEmpty qualified as NE
import Data.List.Extra
import Data.Tuple.Extra
import Control.Applicative
import Control.Monad.Extra
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as Set
import GHC.Util.Traverse (exprUniverse)
import GHC.All
import Fixity
import GHC.Unit.Module
import Data.Monoid
import Data.Semigroup
import Timing
import Prelude

import GHC.Data.Bag
import GHC.Parser.Lexer
import GHC.Utils.Error hiding (Severity)
import GHC.Hs
import GHC.Types.SrcLoc
import GHC.Types.Name.Reader
import GHC.Types.Name.Occurrence
import GHC.Util (baseDynFlags, Scope, scopeCreate)
import Language.Haskell.GhclibParserEx.GHC.Hs.ExtendInstances
import Language.Haskell.GhclibParserEx.GHC.Types.Name.Reader
import Data.Char
import Data.Aeson (FromJSON(..), Value(..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, parseEither)
import Yamlet qualified as Y
import Yamlet.Aeson (ViaAeson(..))

type ObjectMap = KM.KeyMap Value

objLookup :: T.Text -> ObjectMap -> Maybe Value
objLookup k = KM.lookup (Key.fromText k)

objKeys :: ObjectMap -> [T.Text]
objKeys = map Key.toText . KM.keys

objToList :: ObjectMap -> [(T.Text, Value)]
objToList = map (first Key.toText) . KM.toList

objSize :: ObjectMap -> Int
objSize = KM.size

-- | Read a config file in YAML format. Takes a filename, and optionally the contents.
--   Fails if the YAML doesn't parse or isn't valid HLint YAML
readFileConfigYaml :: FilePath -> Maybe String -> IO ConfigYaml
readFileConfigYaml file contents = timedIO "Config" file $ do
    val <- case contents of
        Nothing ->
            if isBuiltinYaml file
                then mapRight getConfigYamlBuiltin <$> Y.decodeFile file
                else mapRight getConfigYamlUser <$> Y.decodeFile file
        Just src -> pure $
            if isBuiltinYaml file
                then mapRight getConfigYamlBuiltin $ Y.decodeText $ T.pack src
                else mapRight getConfigYamlUser $ Y.decodeText $ T.pack src
    case val of
        Left errs -> fail $ "Failed to read YAML configuration file " ++ file ++ "\n" ++
            intercalate "\n" (map (Y.prettyError file) $ NE.toList errs)
        Right v -> pure v

isBuiltinYaml :: FilePath -> Bool
isBuiltinYaml = (== "data/hlint.yaml")

---------------------------------------------------------------------
-- YAML DATA TYPE

newtype ConfigYaml = ConfigYaml [ConfigItem] deriving (Semigroup,Monoid,Show)

data ConfigItem
    = ConfigPackage Package
    | ConfigGroup Group
    | ConfigSetting [Setting]
      deriving Show

data Package = Package
    {packageName :: String
    ,packageModules :: [HsExtendInstances (LImportDecl GhcPs)]
    } deriving Show

data Group = Group
    {groupName :: String
    ,groupEnabled :: Bool
    ,groupImports :: [Either String (HsExtendInstances (LImportDecl GhcPs))]
    ,groupRules :: [Either HintRule Classify] -- HintRule has scope set to mempty
    -- Deferred builtin rules from disabled groups in data/hlint.yaml, parsed
    -- only if a later config enables the group.
    ,groupDeferredRules :: [Val]
    } deriving Show


---------------------------------------------------------------------
-- YAML PARSING LIBRARY

data Val = Val
    Value -- the actual value I'm focused on
    [(String, Value)] -- the path of values I followed (for error messages)
    deriving Show

newVal :: Value -> Val
newVal x = Val x [("root", x)]

getVal :: Val -> Value
getVal (Val x _) = x

addVal :: String -> Value -> Val -> Val
addVal key v (Val focus path) = Val v $ (key,v) : path

-- | Failed when parsing some value, give an informative error message.
parseFail :: Val -> String -> Parser a
parseFail (Val focus path) msg = fail $
    "Error when decoding YAML, " ++ msg ++ "\n" ++
    "Along path: " ++ unwords steps ++ "\n" ++
    "When at: " ++ fst (word1 $ show focus) ++ "\n" ++
    -- aim to show a smallish but relevant context
    dotDot (fromMaybe (Y.encodeText focus) $ listToMaybe $ dropWhile (\x -> T.length x > 250) $ map Y.encodeText contexts)
    where
        (steps, contexts) = Prelude.unzip $ reverse path
        dotDot x = let (a,b) = T.splitAt 250 x in T.unpack a ++ (if T.null b then "" else "...")

parseArray :: Val -> Parser [Val]
parseArray v@(getVal -> Array xs) = go (0 :: Int) (V.toList xs)
    where
        go _ [] = pure []
        go i (x@(Array _) : rest) = do
            a <- parseArray (addVal (show i) x v)
            let i' = i + 1
            b <- i' `seq` go i' rest
            pure (a ++ b)
        go i (x : rest) = do
            let i' = i + 1
            (addVal (show i) x v :) <$> (i' `seq` go i' rest)
parseArray v = pure [v]

parseObject :: Val -> Parser ObjectMap
parseObject (getVal -> Object x) = pure x
parseObject v = parseFail v "Expected an Object"

parseObject1 :: Val -> Parser (String, Val)
parseObject1 v = do
    mp <- parseObject v
    case objToList mp of
        [(T.unpack -> s, val)] -> pure (s, addVal s val v)
        _ -> parseFail v $ "Expected exactly one key but got " ++ show (objSize mp)

parseString :: Val -> Parser String
parseString (getVal -> String x) = pure $ T.unpack x
parseString v = parseFail v "Expected a String"

parseInt :: Val -> Parser Int
parseInt (getVal -> s@Number{}) = parseJSON s
parseInt v = parseFail v "Expected an Int"

parseArrayString :: Val -> Parser [String]
parseArrayString v@(getVal -> Array xs) = go (0 :: Int) (V.toList xs)
    where
        go _ [] = pure []
        go i (String t : rest) = do
            let i' = i + 1
            (T.unpack t :) <$> (i' `seq` go i' rest)
        go i (x : rest) = do
            a <- parseArrayString (addVal (show i) x v)
            let i' = i + 1
            b <- i' `seq` go i' rest
            pure (a ++ b)
parseArrayString v = (: []) <$> parseString v

parseWithinArray :: Val -> Parser [(String, String)]
parseWithinArray v@(getVal -> Array xs) = go (0 :: Int) (V.toList xs)
    where
        go _ [] = pure []
        go i (String t : rest) = do
            let s = T.unpack t
            ws <- case parseSimpleWithin s of
                Just res -> pure res
                Nothing -> parseWithinStr (addVal (show i) (String t) v) s
            let i' = i + 1
            (ws ++) <$> (i' `seq` go i' rest)
        go i (x : rest) = do
            a <- parseWithinArray (addVal (show i) x v)
            let i' = i + 1
            b <- i' `seq` go i' rest
            pure (a ++ b)
parseWithinArray v = parseWithin v

maybeParse :: (Val -> Parser a) -> Maybe Val -> Parser (Maybe a)
maybeParse parseValue Nothing = pure Nothing
maybeParse parseValue (Just value) = Just <$> parseValue value

maybeParseEnum :: [(T.Text, a)] -> Maybe Val -> Parser (Maybe a)
maybeParseEnum _ Nothing = pure Nothing
maybeParseEnum dict (Just val) = case getVal val of
  String str | Just x <- lookup str dict -> pure $ Just x
  _ -> parseFail val . T.unpack $ "expected '" <> T.intercalate "', '" (fst <$> dict) <> "'"

parseBool :: Val -> Parser Bool
parseBool (getVal -> Bool b) = pure b
parseBool v = parseFail v "Expected a Bool"

parseField :: String -> Val -> Parser Val
parseField s v = do
    x <- parseFieldOpt s v
    case x of
        Nothing -> parseFail v $ "Expected a field named " ++ s
        Just v -> pure v

parseFieldOpt :: String -> Val -> Parser (Maybe Val)
parseFieldOpt s v = do
    mp <- parseObject v
    case objLookup (T.pack s) mp of
        Nothing -> pure Nothing
        Just x -> pure $ Just $ addVal s x v

allowFields :: Val -> [String] -> Parser ()
allowFields v allow = do
    mp <- parseObject v
    let allowText = map T.pack allow
    unless (all (`elem` allowText) (objKeys mp)) $ do
        let bad = map T.unpack (objKeys mp) \\ allow
        parseFail v
          $ "Not allowed keys: " ++ unwords bad
          ++ ", Allowed keys: " ++ unwords allow

parseGHCWith :: (String -> ParseResult v) -> Val -> Parser v
parseGHCWith parser v = do
    x <- parseString v
    case parser x of
        POk _ x -> pure x
        PFailed ps ->
          let errMsg = NE.head . NE.fromList . bagToList . getMessages $ GhcPsMessage <$> snd (getPsMessages ps)
              msg = showSDoc baseDynFlags $ pprLocMsgEnvelopeDefault errMsg
          in parseFail v $ "Failed to parse " ++ msg ++ ", when parsing:\n " ++ x

---------------------------------------------------------------------
-- YAML TO DATA TYPE

newtype ConfigYamlBuiltin = ConfigYamlBuiltin { getConfigYamlBuiltin :: ConfigYaml }
  deriving (Semigroup, Monoid)
  deriving Y.FromYaml via ViaAeson ConfigYamlBuiltin

newtype ConfigYamlUser = ConfigYamlUser { getConfigYamlUser :: ConfigYaml }
  deriving (Semigroup, Monoid)
  deriving Y.FromYaml via ViaAeson ConfigYamlUser

instance FromJSON ConfigYamlBuiltin where
    parseJSON Null = pure mempty
    parseJSON x = ConfigYamlBuiltin <$> parseConfigYaml True (newVal x)

instance FromJSON ConfigYamlUser where
  parseJSON Null = pure mempty
  parseJSON x = ConfigYamlUser <$> parseConfigYaml False (newVal x)

parseConfigYaml :: Bool -> Val -> Parser ConfigYaml
parseConfigYaml isBuiltin v = do
    vs <- parseArray v
    fmap ConfigYaml $ forM vs $ \o -> do
        (s, v) <- parseObject1 o
        case s of
            "package" -> ConfigPackage <$> parsePackage v
            "group" -> ConfigGroup <$> parseGroup isBuiltin v
            "arguments" -> ConfigSetting . map SettingArgument <$> parseArrayString v
            "fixity" -> ConfigSetting <$> parseFixity v
            "smell" -> ConfigSetting <$> parseSmell v
            _ | isJust $ getSeverity s -> ConfigGroup . ruleToGroup <$> parseRule isBuiltin o
            _ | Just r <- getRestrictType s -> ConfigSetting . map SettingRestrict <$> (parseArray v >>= mapM (parseRestrict r))
            _ -> parseFail v "Expecting an object with a 'package' or 'group' key, a hint or a restriction"


parseImportDeclFast :: Val -> Parser (LImportDecl GhcPs)
parseImportDeclFast v = do
    x <- parseString v
    case parseSimpleImport x of
        Just imp -> pure imp
        Nothing -> parseGHCWith (parseImportDeclPrepared configPreparedParseFlags) v

isAsciiIdentChar :: Char -> Bool
isAsciiIdentChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '\''

parseSimpleImport :: String -> Maybe (LImportDecl GhcPs)
parseSimpleImport s = case word1 s of
    ("import", rest) | isSimpleModName rest ->
        Just $ noLocA $ simpleImportDecl (mkModuleName rest)
    _ -> Nothing
  where
    isSimpleModName [] = False
    isSimpleModName (c : cs) = isAsciiUpper c && goMod cs
    goMod [] = True
    goMod ('.' : c : cs) = isAsciiUpper c && goMod cs
    goMod ['.'] = False
    goMod (c : cs) = isAsciiIdentChar c && goMod cs

parsePackage :: Val -> Parser Package
parsePackage v = do
    packageName <- parseField "name" v >>= parseString
    packageModules <- parseField "modules" v >>= parseArray >>= mapM (fmap extendInstances <$> parseImportDeclFast)
    allowFields v ["name","modules"]
    pure Package{..}

parseFixity :: Val -> Parser [Setting]
parseFixity v = parseArray v >>= concatMapM (parseGHCWith (parseDeclPrepared configPreparedParseFlags) >=> f)
    where
        f (L _ (SigD _ (FixSig _ x))) = pure $ map Infix $ fromFixitySig x
        f _ = parseFail v "Expected fixity declaration"

parseSmell :: Val -> Parser [Setting]
parseSmell v = do
  smellName <- parseField "type" v >>= parseString
  smellType <- require v "Expected SmellType"  $ getSmellType smellName
  smellLimit <- parseField "limit" v >>= parseInt
  pure [SettingSmell smellType smellLimit]
    where
      require :: Val -> String -> Maybe a -> Parser a
      require _ _ (Just a) = pure a
      require val err Nothing = parseFail val err

parseGroup :: Bool -> Val -> Parser Group
parseGroup isBuiltin v = do
    groupName <- parseField "name" v >>= parseString
    groupEnabled <- parseFieldOpt "enabled" v >>= maybe (pure True) parseBool
    groupImports <- parseFieldOpt "imports" v >>= maybe (pure []) (parseArray >=> mapM parseImport)
    rawRules <- parseFieldOpt "rules" v >>= maybe (pure []) parseArray
    (groupRules, groupDeferredRules) <-
        if isBuiltin && not groupEnabled
            then pure ([], rawRules)
            else (, []) <$> concatMapM (parseRule isBuiltin) rawRules
    allowFields v ["name","enabled","imports","rules"]
    pure Group{..}
    where
        parseImport v = do
            x <- parseString v
            case word1 x of
                 ("package", x) -> pure $ Left x
                 _ -> Right . extendInstances <$> parseImportDeclFast v

ruleToGroup :: [Either HintRule Classify] -> Group
ruleToGroup rs = Group "" True [] rs []

parseRule :: Bool -> Val -> Parser [Either HintRule Classify]
parseRule isBuiltin v = do
    (severity, v) <- parseSeverityKey v
    mlhs <- parseFieldOpt "lhs" v
    case mlhs of
      Just lhsVal -> do
        hintRuleNotes <- parseFieldOpt "note" v >>= maybe (pure []) (fmap (map asNote) . parseArrayString)
        lhs <- parseGHCWith (parseExpPrepared configPreparedParseFlags) lhsVal
        rhs <- parseField "rhs" v >>= parseGHCWith (parseExpPrepared configPreparedParseFlags)
        hintRuleSide <- parseFieldOpt "side" v >>= maybe (pure Nothing) (fmap (Just . extendInstances) . parseGHCWith (parseExpPrepared configPreparedParseFlags))
        hintRuleName <- parseFieldOpt "name" v >>= maybe (pure $ guessName lhs rhs) parseString

        allowFields v ["lhs","rhs","note","name","side"]
        let hintRuleScope = mempty
        pure $
          Left HintRule {hintRuleSeverity = severity, hintRuleLHS = extendInstances lhs, hintRuleRHS = extendInstances rhs, ..}
            : [Right $ Classify severity hintRuleName "" "" | not isBuiltin]
      Nothing -> do
        names <- parseFieldOpt "name" v >>= maybe (pure []) parseArrayString
        within <- parseFieldOpt "within" v >>= maybe (pure [("","")]) parseWithinArray
        pure [Right $ Classify severity n a b | (a,b) <- within, n <- ["" | null names] ++ names]

parseRestrict :: RestrictType -> Val -> Parser Restrict
parseRestrict restrictType v = do
    def <- parseFieldOpt "default" v
    case def of
        Just def -> do
            b <- parseBool def
            allowFields v ["default"]
            pure $ Restrict restrictType b [] mempty mempty mempty mempty Nothing [] NoRestrictIdents Nothing
        Nothing -> do
            restrictName <- parseFieldOpt "name" v >>= maybe (pure []) parseArrayString
            restrictWithin <- parseFieldOpt "within" v >>= maybe (pure [("","")]) parseWithinArray
            restrictAs <- parseFieldOpt "as" v >>= maybe (pure []) parseArrayString
            restrictAsRequired <- parseFieldOpt "asRequired" v >>= fmap Alt . maybeParse parseBool
            restrictImportStyle <- parseFieldOpt "importStyle" v >>= fmap Alt . maybeParseEnum
              [ ("qualified"          , ImportStyleQualified)
              , ("unqualified"        , ImportStyleUnqualified)
              , ("explicit"           , ImportStyleExplicit)
              , ("explicitOrQualified", ImportStyleExplicitOrQualified)
              , ("unrestricted"       , ImportStyleUnrestricted)
              ]
            restrictQualifiedStyle <- parseFieldOpt "qualifiedStyle" v >>= fmap Alt . maybeParseEnum
              [ ("pre"         , QualifiedStylePre)
              , ("post"        , QualifiedStylePost)
              , ("unrestricted", QualifiedStyleUnrestricted)
              ]
            restrictTypeApp <- parseFieldOpt "typeApplications" v >>= maybe (pure Nothing) (\val ->
              let bad = parseFail val "typeApplications must be 'required', 'forbidden', or an integer >= 1" in
              case getVal val of
                -- 'parseInt' rejects a fractional number with a message of its
                -- own, which does not name the field it came from.
                Number{} -> do
                  n <- parseInt val <|> bad
                  if n < 1 then bad else pure $ Just $ TypeAppRequired n
                String "required" -> pure $ Just $ TypeAppRequired 1
                String "forbidden" -> pure $ Just TypeAppForbidden
                _ -> bad)

            restrictBadIdents <- parseFieldOpt "badidents" v
            restrictOnlyAllowedIdents <- parseFieldOpt "only" v
            restrictIdents <-
                case (restrictBadIdents, restrictOnlyAllowedIdents) of
                    (Just badIdents, Nothing) -> ForbidIdents <$> parseArrayString badIdents
                    (Nothing, Just onlyIdents) -> OnlyIdents <$> parseArrayString onlyIdents
                    (Nothing, Nothing) -> pure NoRestrictIdents
                    _ -> parseFail v "The following options are mutually exclusive: badidents, only"

            restrictMessage <- parseFieldOpt "message" v >>= maybeParse parseString
            allowFields v $
                ["name", "within", "message"] ++
                case restrictType of
                    RestrictModule -> ["as", "asRequired", "importStyle", "qualifiedStyle", "badidents", "only"]
                    RestrictFunction -> ["typeApplications"]
                    RestrictExtension -> []
                    RestrictFlag -> []
            pure Restrict{restrictDefault=True,..}

parseWithin :: Val -> Parser [(String, String)] -- (module, decl)
parseWithin v = do
    s <- parseString v
    case parseSimpleWithin s of
        Just res -> pure res
        Nothing -> parseWithinStr v s

parseWithinStr :: Val -> String -> Parser [(String, String)]
parseWithinStr v s =
    if '*' `elem` s
        then pure [(s, "")]
        else do
            x <- parseGHCWith (parseExpPrepared configPreparedParseFlags) v
            case x of
                L _ (HsVar _ (L _ (Unqual x))) -> pure $ f "" (occNameString x)
                L _ (HsVar _ (L _ (Qual mod x))) -> pure $ f (moduleNameString mod) (occNameString x)
                _ -> parseFail v "Bad classification rule"
    where
        f mod name@(c:_) | isUpper c = [(mod,name),(mod ++ ['.' | mod /= ""] ++ name, "")]
        f mod name = [(mod, name)]

-- | Single-pass fast path for simple ASCII qualified/unqualified Haskell
--   identifiers and wildcards in @within@ clauses (e.g. @Foo.Bar.Baz@,
--   @Foo.Bar.baz@, @baz@, @Foo.**@), avoiding GHC's parser on the common case.
--   Returns 'Nothing' for operators, keywords, Unicode, or invalid syntax so
--   the caller falls back to GHC's parser.
parseSimpleWithin :: String -> Maybe [(String, String)]
parseSimpleWithin [] = Nothing
parseSimpleWithin s = scanStart (0 :: Int) (-1 :: Int) s
  where
    scanStart idx lastDot cs = idx `seq` lastDot `seq` case cs of
        [] -> Nothing
        (c : rest)
            | c == '*' -> Just [(s, "")]
            | isAsciiUpper c -> scanSeg (idx + 1) lastDot True rest
            | isAsciiLower c || c == '_' -> scanSeg (idx + 1) lastDot False rest
            | otherwise -> Nothing

    scanSeg idx lastDot isUpperStart cs = idx `seq` lastDot `seq` case cs of
        [] -> finish lastDot isUpperStart
        ('.' : rest)
            | isUpperStart -> scanStart (idx + 1) idx rest
            | otherwise -> Nothing
        (c : rest)
            | c == '*' -> Just [(s, "")]
            | isAsciiIdentChar c -> scanSeg (idx + 1) lastDot isUpperStart rest
            | otherwise -> Nothing

    finish lastDot isUpperStart
        | lastDot < 0 =
            if isUpperStart
                then Just [("", s), (s, "")]
                else if s == "_" || s `Set.member` reservedKeywords
                    then Nothing
                    else Just [("", s)]
        | isUpperStart =
            let (modPrefix, rest) = splitAt lastDot s
                lastSeg = drop1 rest
            in Just [(modPrefix, lastSeg), (s, "")]
        | otherwise =
            let (modPrefix, rest) = splitAt lastDot s
                lastSeg = drop1 rest
            in if lastSeg == "_" || lastSeg `Set.member` reservedKeywords
                then Nothing
                else Just [(modPrefix, lastSeg)]

reservedKeywords :: Set.HashSet String
reservedKeywords = Set.fromList
    [ "case", "class", "data", "default", "deriving", "do", "else"
    , "forall", "foreign", "if", "import", "in", "infix", "infixl"
    , "infixr", "instance", "let", "mdo", "module", "newtype", "of"
    , "proc", "rec", "then", "type", "where"
    ]

parseSeverityKey :: Val -> Parser (Severity, Val)
parseSeverityKey v = do
    (s, v) <- parseObject1 v
    case getSeverity s of
        Just sev -> pure (sev, v)
        _ -> parseFail v $ "Key should be a severity (e.g. warn/error/suggest) but got " ++ s


guessName :: LHsExpr GhcPs -> LHsExpr GhcPs -> String
guessName lhs rhs
    | n:_ <- rs \\ ls = "Use " ++ n
    | n:_ <- ls \\ rs = "Redundant " ++ n
    | otherwise = defaultHintName
    where
        (ls, rs) = both f (lhs, rhs)
        f :: LHsExpr GhcPs -> [String]
        f x = [y | L _ (HsVar _ (L _ x)) <- exprUniverse x, let y = occNameStr x, not $ isUnifyVar y, y /= "."]


asNote :: String -> Note
asNote "IncreasesLaziness" = IncreasesLaziness
asNote "DecreasesLaziness" = DecreasesLaziness
asNote (word1 -> ("RemovesError",x)) = RemovesError x
asNote (word1 -> ("ValidInstance",x)) = uncurry ValidInstance $ word1 x
asNote (word1 -> ("RequiresExtension",x)) = RequiresExtension x
asNote x = Note x


---------------------------------------------------------------------
-- SETTINGS

settingsFromConfigYaml :: [ConfigYaml] -> [Setting]
settingsFromConfigYaml (mconcat -> ConfigYaml configs) = settings ++ concatMap f groups
    where
        packages = [x | ConfigPackage x <- configs]
        groups = [x | ConfigGroup x <- configs]
        settings = concat [x | ConfigSetting x <- configs]
        packageMap' = Map.fromListWith (++) [(packageName, fmap unextendInstances packageModules) | Package{..} <- packages]
        groupMap = Map.fromListWith (\new old -> new) [(groupName, groupEnabled) | Group{..} <- groups]

        f Group{..}
            | Map.lookup groupName groupMap == Just False = []
            | otherwise = map (either (\r -> SettingMatchExp r{hintRuleScope=scope'}) SettingClassify) allRules
            where
              allRules = groupRules ++ concatMap parseDeferred groupDeferredRules
              parseDeferred v = either error id (parseEither (parseRule True) v)
              scope'= asScope' packageMap' (map (fmap unextendInstances) groupImports)

asScope' :: Map.HashMap String [LocatedA (ImportDecl GhcPs)] -> [Either String (LocatedA (ImportDecl GhcPs))] -> Scope
asScope' packages xs = scopeCreate (HsModule (XModulePs noAnn EpNoLayout Nothing Nothing) Nothing Nothing (concatMap f xs) [])
    where
        f (Right x) = [x]
        f (Left x) | Just pkg <- Map.lookup x packages = pkg
                   | otherwise = error $ "asScope' failed to do lookup, " ++ x
