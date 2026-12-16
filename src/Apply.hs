{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}

module Apply(
    applyHints, applyHintFile,
    PreparedApply, prepareApply, applyHintFilePrepared,
    applyHintFiles
    ) where

import Control.Applicative
import Data.Monoid
import GHC.All
import Hint.All
import GHC.Util
import GHC.Util.Traverse (moduleAnnDecls)
import Idea
import Data.Tuple.Extra
import Data.Either
import Data.HashMap.Strict qualified as Map
import Data.List.Extra
import Data.Maybe
import Data.Ord
import Config.Type
import Config.Haskell
import GHC.Types.SrcLoc
import GHC.Hs hiding (comments)
import Language.Haskell.GhclibParserEx.GHC.Hs
import Data.HashSet qualified as Set
import Prelude
import Util
import Timing


-- | Pre-computed state shared across all files in a run, avoiding repeated
--   filtering of @[Setting]@, compilation of @Classify@ wildcards, and
--   reconstruction of parse flags, fixity tables, and 'allHints' per file.
data PreparedApply = PreparedApply
    { paParseFlags :: !PreparedParseFlags
    , paSettings :: ![Setting]
    , paHintsSingle :: !Hint
    -- Lazy: on single-file runs with no ideas, compiling Classify rules is
    -- skipped; on multi-file runs, built once on the first idea.
    , paClassifiers :: CompiledClassifiers
    }

prepareApply :: ParseFlags -> [Setting] -> PreparedApply
prepareApply flags s = PreparedApply
    { paParseFlags = prepareParseFlags (parseFlagsAddFixities [x | Infix x <- s] flags)
    , paSettings = s
    , paHintsSingle = singleModuleHint (allHints s)
    , paClassifiers = compileClassifiers [x | SettingClassify x <- s]
    }

-- | Apply hints to a single file, you may have the contents of the file.
applyHintFile :: ParseFlags -> [Setting] -> FilePath -> Maybe String -> IO [Idea]
applyHintFile flags s = applyHintFilePrepared (prepareApply flags s)

-- | Like 'applyHintFile', reusing pre-compiled parse flags, fixity table,
--   hints, and classifiers across all files in a run.
applyHintFilePrepared :: PreparedApply -> FilePath -> Maybe String -> IO [Idea]
applyHintFilePrepared PreparedApply{paParseFlags = pflags, paSettings = s, paHintsSingle = hints, paClassifiers = cc} file src = do
    res <- parseModuleApplyPrepared pflags cc file src
    pure $ case res of
        Left err -> [err]
        Right m -> timed "Execute hints" file (forceList $ applyHintsSingle s hints cc m)


-- | Apply hints to multiple files, allowing cross-file hints to fire.
applyHintFiles :: ParseFlags -> [Setting] -> [FilePath] -> IO [Idea]
applyHintFiles flags s files = do
    let pflags = prepareParseFlags (parseFlagsAddFixities [x | Infix x <- s] flags)
        cc = compileClassifiers [x | SettingClassify x <- s]
    (err, ms) <- partitionEithers <$> mapM (\file -> parseModuleApplyPrepared pflags cc file Nothing) files
    pure $ err ++ timed "Execute hints" "all modules" (forceList $ executeHints s ms)


-- | Given a way of classifying results, and a 'Hint', apply to a set of modules generating a list of 'Idea's.
--   The 'Idea' values will be ordered within a file.
--
--   Given a set of modules, it may be faster to pass each to 'applyHints' in a singleton list.
--   When given multiple modules at once this function attempts to find hints between modules,
--   which is slower and often pointless (by default HLint passes modules singularly, using
--   @--cross@ to pass all modules together).
applyHints {- PUBLIC -} :: [Classify] -> Hint -> [ModuleEx] -> [Idea]
applyHints cs = applyHintsReal $ map SettingClassify cs

singleModuleHint :: Hint -> Hint
singleModuleHint h = h{hintModules = \_ _ -> []} `mappend` mempty{hintModule = \s a b -> hintModules h s [(a,b)]}

applyHintsSingle :: [Setting] -> Hint -> CompiledClassifiers -> ModuleEx -> [Idea]
applyHintsSingle settings hints cc m =
    seq (length extraCls) $
    map (classifyAll . removeNotes) $
        merge (order [] (hintModule hints settings nm m))
              (concat [order (maybeToList $ declName d) $ decHints d | d <- hsmodDecls $ unLoc $ ghcModule m])
  where
    f = nubOrd . filter (/= "")
    nm = scopeCreate (unLoc $ ghcModule m)
    mname = modName (ghcModule m)
    anns = if hasDecBracket m
             then moduleAnnDecls (ghcModule m)
             else [a | L _ (AnnD _ a) <- hsmodDecls (unLoc (ghcModule m))]
    extraCls = mapMaybe readPragma anns ++ (if hasInterestingComments m then concatMap readComment (ghcComments m) else [])
    classifyAll = case extraCls of
        [] -> classifyCompiled cc
        _ -> classify extraCls . classifyCompiled cc
    decHints = hintDecl hints settings nm m
    removeNotes = removeRequiresExtensionNotes m
    setMeta n i = i{ideaModule = f $ mname : ideaModule i, ideaDecl = f $ n ++ ideaDecl i}
    order _ [] = []
    order n [i] = [setMeta n i]
    order n xs = map (setMeta n) $ sortOn (SrcSpanD . ideaSpan) xs
    merge [] ys = ys
    merge xs [] = xs
    merge xs ys = mergeBy (comparing (SrcSpanD . ideaSpan)) xs ys

applyHintsReal :: [Setting] -> Hint -> [ModuleEx] -> [Idea]
applyHintsReal settings hints_ [m] =
    applyHintsSingle settings (singleModuleHint hints_) (compileClassifiers [x | SettingClassify x <- settings]) m
applyHintsReal settings hints_ ms = concat $
    [ map (classifyAll . removeRequiresExtensionNotes m) $
        merge (order [] (hintModule hints settings nm m))
              (concat [order (maybeToList $ declName d) $ decHints d | d <- hsmodDecls $ unLoc $ ghcModule m])
    | (nm,m) <- mns
    , let anns = if hasDecBracket m
                   then moduleAnnDecls (ghcModule m)
                   else [a | L _ (AnnD _ a) <- hsmodDecls (unLoc (ghcModule m))]
    , let extraCls = mapMaybe readPragma anns ++ (if hasInterestingComments m then concatMap readComment (ghcComments m) else [])
    , seq (length extraCls) True -- to force any errors from readPragma or readComment
    , let classifyAll = case extraCls of
            [] -> classifyCompiled cc
            _ -> classify extraCls . classifyCompiled cc
    , let decHints = hintDecl hints settings nm m -- partially apply
    , let order n = map (\i -> i{ideaModule = f $ modName (ghcModule m) : ideaModule i, ideaDecl = f $ n ++ ideaDecl i}) . sortOn (SrcSpanD . ideaSpan)
    , let merge = mergeBy (comparing (SrcSpanD . ideaSpan))] ++
    [map (classifyCompiled cc) (hintModules hints settings mns)]
    where
        f = nubOrd . filter (/= "")
        cc = compileClassifiers [x | SettingClassify x <- settings]
        mns = map (\x -> (scopeCreate (unLoc $ ghcModule x), x)) ms
        hints = (if length ms <= 1 then singleModuleHint else id) hints_

-- If the hint has said you RequiresExtension Foo, but Foo is enabled, drop the note
removeRequiresExtensionNotes :: ModuleEx -> Idea -> Idea
removeRequiresExtensionNotes m = \x -> case ideaNote x of
    [] -> x
    ns -> x{ideaNote = filter keep ns}
    where
        exts = modLangExtSet m
        keep (RequiresExtension x) = not $ x `Set.member` exts
        keep _ = True

-- | Given a list of settings (a way to classify) and a list of hints, run them over a list of modules.
executeHints :: [Setting] -> [ModuleEx] -> [Idea]
executeHints s = applyHintsReal s (allHints s)


-- | Return either an idea (a parse error) or the module. In IO because might call the C pre processor.
parseModuleApplyPrepared :: PreparedParseFlags -> CompiledClassifiers -> FilePath -> Maybe String -> IO (Either Idea ModuleEx)
parseModuleApplyPrepared pflags cc file src = do
    res <- parseModuleExPrepared pflags file src
    case res of
      Right r -> pure $ Right r
      Left (ParseError sl msg ctxt) ->
            pure $ Left $ classifyCompiled cc $ rawIdeaN Error (adjustMessage msg) sl ctxt Nothing []
    where

        -- important the message has "Parse error:" as the prefix so "--ignore=Parse error" works
        -- try and tidy up things like "parse error (mismatched brackets)" to not look silly
        adjustMessage :: String -> String
        adjustMessage x = "Parse error: " ++ dropBrackets (
            case stripInfix "parse error " x of
              Nothing -> x
              Just (prefix, _) ->
                dropPrefix (prefix ++ "parse error ") x
          )

        dropBrackets ('(':xs) | Just (xs,')') <- unsnoc xs = xs
        dropBrackets xs = xs


-- | Find which hints a list of settings implies.
allHints :: [Setting] -> Hint
allHints xs = mconcat $ hintRules [x | SettingMatchExp x <- xs] : allBuiltinHintsWith xs builtin
    where builtins = builtinHintsWith xs
          builtin = nubOrd $ concat [if x == "All" then map fst builtins else [x] | Builtin x <- xs]


---------------------------------------------------------------------
-- PRE-COMPILED CLASSIFIERS

data CompiledRule = CompiledRule
    { crIndex :: !Int
    , crSeverity :: !Severity
    , crModule :: !WildcardMatcher
    , crDecl :: !WildcardMatcher
    }

data CompiledClassifiers = CompiledClassifiers
    { ccAnyHint :: ![CompiledRule]
    , ccByHint :: !(Map.HashMap String [CompiledRule])
    }

compileClassifiers :: [Classify] -> CompiledClassifiers
compileClassifiers xs = CompiledClassifiers
    { ccAnyHint = reverse anyRev
    , ccByHint = Map.map reverse byHintRev
    }
  where
    (anyRev, byHintRev) = foldl' add ([], Map.empty) (zipFrom (0 :: Int) xs)
    add (!anyAcc, !mp) (!idx, c) =
        let !rule = CompiledRule
                { crIndex = idx
                , crSeverity = classifySeverity c
                , crModule = compileWildcardOrAny (classifyModule c)
                , crDecl = compileWildcardOrAny (classifyDecl c)
                }
         in case classifyHint c of
              "" -> (rule : anyAcc, mp)
              h -> (anyAcc, Map.insertWith (++) h [rule] mp)

classifyCompiled :: CompiledClassifiers -> Idea -> Idea
classifyCompiled CompiledClassifiers{ccAnyHint = anyRules, ccByHint = byHint} i =
    let !s = foldl' applyRule (ideaSeverity i) relevant
     in i{ideaSeverity = s}
  where
    h = ideaHint i
    exactRules = Map.lookupDefault [] h byHint
    prefixRules = colonPrefixes h
    relevant = mergeMany (filter (not . null) (anyRules : exactRules : prefixRules))

    colonPrefixes = go ""
      where
        go _ [] = []
        go acc (':' : rest) =
            let pref = reverse acc
                here = Map.lookupDefault [] pref byHint
             in if null here then go (':' : acc) rest else here : go (':' : acc) rest
        go acc (c : rest) = go (c : acc) rest

    mergeMany [] = []
    mergeMany [rs] = rs
    mergeMany [r1, r2] = mergeBy (comparing crIndex) r1 r2
    mergeMany (r : rs) = mergeBy (comparing crIndex) r (mergeMany rs)

    applyRule !r CompiledRule{crSeverity = sev, crModule = mPat, crDecl = dPat}
        | matchList mPat (ideaModule i) && matchList dPat (ideaDecl i) = sev
        | otherwise = r

    matchList :: WildcardMatcher -> [String] -> Bool
    matchList WmAny _ = True
    matchList pat ys = any (matchWildcard pat) ys
    {-# INLINE matchList #-}

-- | Given some settings, make sure the severity field of the Idea is correct.
classify :: [Classify] -> Idea -> Idea
classify xs i = let s = foldl' (f i) (ideaSeverity i) xs in s `seq` i{ideaSeverity=s}
    where
        -- figure out if we need to change the severity
        f :: Idea -> Severity -> Classify -> Severity
        f i r c | classifyHint c ~~= ideaHint i && classifyModule c ~= ideaModule i && classifyDecl c ~= ideaDecl i = classifySeverity c
                | otherwise = r
        x ~= y = x == "" || any (wildcardMatch x) y
        x  ~~= y = x == "" || x == y || ((x ++ ":") `isPrefixOf` y)
