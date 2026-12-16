{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

module Hint.Restrict(restrictHint) where

{-
-- These tests rely on the .hlint.yaml file in the root
<TEST>
foo = unsafePerformIO --
foo = bar `unsafePerformIO` baz --
module Util where otherFunc = unsafePerformIO $ print 1 --
module Util where exitMessageImpure = System.IO.Unsafe.unsafePerformIO $ print 1
foo = unsafePerformOI
import Data.List.NonEmpty as NE \
foo = NE.nub (NE.fromList [1, 2, 3]) --
import Hypothetical.Module \
foo = nub s
</TEST>
-}

import Hint.Type(ModuHint,ModuleEx(..),Idea(..),Severity(..),warn,rawIdea,modComments,firstDeclComments)
import Config.Type
import Util

import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Set (Set)
import Data.Map qualified as Map
import Data.Map (Map)
import Data.List.Extra
import Data.List.NonEmpty (nonEmpty)
import Data.Either
import Data.Maybe
import Data.Monoid
import Data.Semigroup
import Data.Tuple.Extra
import Control.Monad
import Control.Monad.Extra
import Prelude

import GHC.Data.FastString (fsLit, uniqueOfFS)
import GHC.Hs
import GHC.Types.Name.Reader
import GHC.Types.SrcLoc
import GHC.Types.Name.Occurrence (occNameFS, occNameString)
import GHC.Util
import GHC.Util.Traverse (foldlDeclExprs, foldlDeclPats, foldlDeclRdrNames)
import Language.Haskell.GhclibParserEx.GHC.Hs

restrictHint :: [Setting] -> ModuHint
restrictHint settings =
    if crfDefault rFunction && IntMap.null (crfByUnique rFunction)
       && isNothing rModules && Map.null rPragmas
        then \_ _ -> []
        else \scope m ->
            let modu = modName (ghcModule m)
                ps = pragmas (modComments m) ++ pragmas (firstDeclComments m)
                opts = flags ps
                exts = languagePragmas ps in
            (if Map.null rPragmas
                then []
                else checkPragmas modu opts exts rPragmas) ++
            maybe [] (checkImports modu $ hsmodImports (unLoc (ghcModule m))) rModules ++
            checkFunctions scope modu (hsmodDecls (unLoc (ghcModule m))) rFunction
    where
        !(rFunction, rModules, rPragmas) = compileRestrictions settings

---------------------------------------------------------------------
-- UTILITIES

data RestrictItem = RestrictItem
    {riAs :: [String]
    ,riAsRequired :: Alt Maybe Bool
    ,riImportStyle :: Alt Maybe RestrictImportStyle
    ,riQualifiedStyle :: Alt Maybe QualifiedStyle
    ,riWithin :: [(String, String)]
    ,riRestrictIdents :: RestrictIdents
    ,riMessage :: Maybe String
    }

instance Semigroup RestrictItem where
    RestrictItem x1 x2 x3 x4 x5 x6 x7
      <> RestrictItem y1 y2 y3 y4 y5 y6 y7
      = RestrictItem (x1<>y1) (x2<>y2) (x3<>y3) (x4<>y4) (x5<>y5) (x6<>y6) (x7<>y7)

data CompiledRestrictIdents
    = CNoRestrictIdents
    | CForbidIdents !(Set String)
    | COnlyIdents !(Set String)

data CompiledRestrictItem = CompiledRestrictItem
    {criAs :: ![String]
    ,criAsRequired :: !(Alt Maybe Bool)
    ,criImportStyle :: !(Alt Maybe RestrictImportStyle)
    ,criQualifiedStyle :: !(Alt Maybe QualifiedStyle)
    -- Lazy: only compiled when this module/pragma restriction is actually hit.
    ,criWithin :: [(WildcardMatcher, WildcardMatcher)]
    ,criRestrictIdents :: CompiledRestrictIdents
    ,criMessage :: !(Maybe String)
    }

compileRestrictItem :: RestrictItem -> CompiledRestrictItem
compileRestrictItem RestrictItem{..} = CompiledRestrictItem
    {criAs = riAs
    ,criAsRequired = riAsRequired
    ,criImportStyle = riImportStyle
    ,criQualifiedStyle = riQualifiedStyle
    ,criWithin = map compileWithinPair riWithin
    ,criRestrictIdents = case riRestrictIdents of
        NoRestrictIdents -> CNoRestrictIdents
        ForbidIdents xs -> CForbidIdents (Set.fromList xs)
        OnlyIdents xs -> COnlyIdents (Set.fromList xs)
    ,criMessage = riMessage
    }

compileWithinPair :: (String, String) -> (WildcardMatcher, WildcardMatcher)
compileWithinPair (a, b) = (compileWildcardOrAny a, compileWildcardOrAny b)

data CompiledRestrictModules = CompiledRestrictModules
    {crmExact :: !(IntMap RestrictItem)
    ,crmExactCompiled :: !(IntMap CompiledRestrictItem)
    ,crmWildcards :: ![(WildcardMatcher, RestrictItem, CompiledRestrictItem)]
    ,crmDefaultItem :: !CompiledRestrictItem
    }

-- Contains a map from module (Nothing if the rule is unqualified) to (within, message), so that we can
-- distinguish functions with the same name.
-- For example, this allows us to have separate rules for "Data.Map.fromList" and "Data.Set.fromList".
-- Using newtype rather than type because we want to define (<>) as 'Map.unionWith (<>)'.
-- The 'Int' is the position of the rule in the settings, so that when several
-- rules restrict the type applications of one name, the last-declared one wins
-- rather than some arbitrary function of the two. Withins and messages still
-- merge, because a name can sensibly be allowed in the union of two places but
-- cannot sensibly both require and forbid a type application.
newtype RestrictFunction = RestrictFun (Map (Maybe String) ([(String, String)], Maybe String, Maybe (Max (Arg Int RestrictTypeApp))))

instance Semigroup RestrictFunction where
    RestrictFun m1 <> RestrictFun m2 = RestrictFun (Map.unionWith (<>) m1 m2)

data CompiledRestrictFunEntry = CompiledRestrictFunEntry
    {crfeModule :: !(Maybe ModuleName)
    -- Lazy: only compiled when a file actually references this restricted function.
    ,crfeWithin :: [(WildcardMatcher, WildcardMatcher)]
    ,crfeMessage :: !(Maybe String)
    ,crfeTypeApp :: !(Maybe (Max (Arg Int RestrictTypeApp)))
    }

-- | Pre-compiled entries for one restricted function name, in original Map key order.
newtype CompiledRestrictFun = CompiledRestrictFun [CompiledRestrictFunEntry]

data CompiledRestrictFunctions = CompiledRestrictFunctions
    {crfDefault :: !Bool
    ,crfByUnique :: !(IntMap CompiledRestrictFun)
    }

type CompiledPragmaRestricts = Map RestrictType (Bool, Map String CompiledRestrictItem)

compileRestrictions
    :: [Setting]
    -> (CompiledRestrictFunctions, Maybe CompiledRestrictModules, CompiledPragmaRestricts)
compileRestrictions settings = (rFunction, rModules, rPragmas)
    where
        (map snd -> rfs, ros) = partition ((== RestrictFunction) . fst) [(restrictType x, x) | SettingRestrict x <- settings]
        rfMap = Map.fromListWith (<>) [mkRf i s r | (i, r) <- zipFrom 0 rfs, s <- restrictName r]
        rFunction = CompiledRestrictFunctions
            {crfDefault = all restrictDefault rfs
            ,crfByUnique = IntMap.fromList
                [(uniqueOfFS (fsLit name), compileRF rf) | (name, rf) <- Map.toList rfMap]
            }
        compileRF (RestrictFun mp) = CompiledRestrictFun
            [ CompiledRestrictFunEntry
                {crfeModule = mkModuleName <$> m
                ,crfeWithin = map compileWithinPair ws
                ,crfeMessage = msg
                ,crfeTypeApp = ta
                }
            | (m, (ws, msg, ta)) <- Map.toList mp
            ]

        mkRf i s Restrict{..} = (name, RestrictFun $ Map.singleton modu (restrictWithin, restrictMessage, Max . Arg i <$> restrictTypeApp))
          where
            -- Parse module and name from s. module = Nothing if the rule is unqualified.
            (modu, name) = first (fmap NonEmpty.init . NonEmpty.nonEmpty) (breakEnd (== '.') s)

        rOthers = Map.map f $ Map.fromListWith (++) (map (second pure) ros)
        f rs = (all restrictDefault rs
               ,Map.fromListWith (<>)
                  [(,) s RestrictItem
                    { riAs             = restrictAs
                    , riAsRequired     = restrictAsRequired
                    , riImportStyle    = restrictImportStyle
                    , riQualifiedStyle = restrictQualifiedStyle
                    , riWithin         = restrictWithin
                    , riRestrictIdents = restrictIdents
                    , riMessage        = restrictMessage
                    }
                  | Restrict{..} <- rs, s <- restrictName])

        rModules = compileModules <$> Map.lookup RestrictModule rOthers
        compileModules (def, mp) =
            let entries = Map.toList mp
                (wilds, exacts) = partition (elem '*' . fst) entries
                -- Preserve original reverse order for wildcards.
                wildsRev = [(compileWildcard k, v, compileRestrictItem v) | (k, v) <- reverse wilds]
                exactMap = IntMap.fromList [(uniqueOfFS (moduleNameFS (mkModuleName k)), v) | (k, v) <- exacts]
                exactCompiled = IntMap.map compileRestrictItem exactMap
                defItem = compileRestrictItem (RestrictItem mempty mempty mempty mempty [("","") | def] NoRestrictIdents Nothing)
             in CompiledRestrictModules exactMap exactCompiled wildsRev defItem

        rPragmas = Map.map (second (Map.map compileRestrictItem)) (Map.delete RestrictModule rOthers)

ideaMessage :: Maybe String -> Idea -> Idea
ideaMessage (Just message) w = w{ideaNote=[Note message]}
ideaMessage Nothing w = w{ideaNote=[noteMayBreak]}

ideaNoTo :: Idea -> Idea
ideaNoTo w = w{ideaTo=Nothing}

noteMayBreak :: Note
noteMayBreak = Note "may break the code"

withinCompiled :: String -> String -> [(WildcardMatcher, WildcardMatcher)] -> Bool
withinCompiled modu func = any (\(a, b) -> matchWildcard a modu && matchWildcard b func)
{-# INLINE withinCompiled #-}

---------------------------------------------------------------------
-- CHECKS

checkPragmas :: String
              -> [(LEpaComment, [String])]
              -> [(LEpaComment, [String])]
              -> CompiledPragmaRestricts
              -> [Idea]
checkPragmas modu flags exts mps =
  f RestrictFlag "flags" flags ++ f RestrictExtension "extensions" exts
  where
   f tag name xs =
     [(if null good then ideaNoTo else id) $ notes $ rawIdea Hint.Type.Warning ("Avoid restricted " ++ name) (getAncLoc l) c Nothing [] []
     | Just (def, mp) <- [Map.lookup tag mps]
     , (l@(L _ (EpaComment (EpaBlockComment c) _)), les) <- xs
     , let (good, bad) = partition (isGood def mp) les
     , let note = maybe noteMayBreak Note . (=<<) criMessage . flip Map.lookup mp
     , let notes w = w {ideaNote=note <$> bad}
     , not $ null bad]
   isGood def mp x = maybe def (withinCompiled modu "" . criWithin) $ Map.lookup x mp


-- | Extension to GHC's 'ImportDeclQualifiedStyle', expressing @qualifiedStyle: unrestricted@,
-- i.e. the preference of "either pre- or post-, but qualified" in a rule.
data QualifiedPostOrPre = QualifiedPostOrPre deriving Eq

checkImports :: String -> [LImportDecl GhcPs] -> CompiledRestrictModules -> [Idea]
checkImports modu lImportDecls crm = mapMaybe getImportHint lImportDecls
  where
    getImportHint :: LImportDecl GhcPs -> Maybe Idea
    getImportHint i@(L _ ImportDecl{..}) =
      let CompiledRestrictItem {..} = getRestrictItem ideclName crm in
          either (Just . ideaMessage criMessage) (const Nothing) $ do
            unless (withinCompiled modu "" criWithin) $
              Left $ ideaNoTo $ warn "Avoid restricted module" (reLoc i) (reLoc i) []

            case criRestrictIdents of
              CNoRestrictIdents -> pure ()
              CForbidIdents badSet ->
                let importedIdents = Set.fromList $
                      case first (== EverythingBut) <$> ideclImportList of
                        Just (False, lxs) -> concatMap (importListToIdents . unLoc) (unLoc lxs)
                        _ -> []
                 in unless (Set.null (importedIdents `Set.intersection` badSet)) $
                      Left $ ideaNoTo $ warn "Avoid restricted identifiers" (reLoc i) (reLoc i) []
              COnlyIdents onlySet ->
                let importedIdents = Set.fromList $
                      case first (== EverythingBut) <$> ideclImportList of
                        Just (False, lxs) -> concatMap (importListToIdents . unLoc) (unLoc lxs)
                        _ -> []
                 in unless (Set.null (importedIdents `Set.difference` onlySet)) $
                      Left $ ideaNoTo $ warn "Avoid restricted identifiers" (reLoc i) (reLoc i) []

            let qualAllowed = case (criAs, ideclAs) of
                  ([], _) -> True
                  (_, Nothing) -> maybe True not $ getAlt criAsRequired
                  (_, Just (L _ modName)) -> moduleNameString modName `elem` criAs
            unless qualAllowed $ do
              let i' = noLoc $ (unLoc i){ ideclAs = noLocA . mkModuleName <$> listToMaybe criAs }
              Left $ warn "Avoid restricted alias" (reLoc i) i' []

            let (expectedQual, expectedHiding) =
                  case fromMaybe ImportStyleUnrestricted $ getAlt criImportStyle of
                    ImportStyleUnrestricted
                      | NotQualified <- ideclQualified -> (Nothing, Nothing)
                      | otherwise -> (Just $ second (<> " or unqualified") expectedQualStyle, Nothing)
                    ImportStyleQualified -> (Just expectedQualStyle, Nothing)
                    ImportStyleExplicitOrQualified
                      | Just (False, _) <- first (== EverythingBut) <$> ideclImportList -> (Nothing, Nothing)
                      | otherwise ->
                          ( Just $ second (<> " or with an explicit import list") expectedQualStyle
                          , Nothing )
                    ImportStyleExplicit
                      | Just (False, _) <- first (== EverythingBut) <$> ideclImportList -> (Nothing, Nothing)
                      | otherwise ->
                          ( Just (Right NotQualified, "unqualified")
                          , Just $ Just (Exactly, noLocA []) )
                    ImportStyleUnqualified -> (Just (Right NotQualified, "unqualified"), Nothing)
                expectedQualStyle =
                  case fromMaybe QualifiedStyleUnrestricted $ getAlt criQualifiedStyle of
                    QualifiedStyleUnrestricted -> (Left QualifiedPostOrPre, "qualified")
                    QualifiedStylePost -> (Right QualifiedPost, "post-qualified")
                    QualifiedStylePre -> (Right QualifiedPre, "pre-qualified")
                -- unless expectedQual is Nothing, it holds the Idea (hint) to ultimately emit,
                -- except in these cases when the rule's requirements are fulfilled in-source:
                qualIdea
                  -- the rule demands a particular importStyle, and the decl obeys exactly
                  | Just (Right ideclQualified) == (fst <$> expectedQual) = Nothing
                  -- the rule demands a QualifiedPostOrPre import, and the decl does either
                  | Just (Left QualifiedPostOrPre) == (fst <$> expectedQual)
                    && ideclQualified `elem` [QualifiedPost, QualifiedPre] = Nothing
                  -- otherwise, expectedQual gets converted into a warning below (or is Nothing)
                  | otherwise = expectedQual
            whenJust qualIdea $ \(qual, hint) -> do
              -- convert non-Nothing qualIdea into hlint's refactoring Idea
              let i' = noLoc $ (unLoc i){ ideclQualified = fromRight QualifiedPre qual
                                        , ideclImportList = fromMaybe ideclImportList expectedHiding }
                  msg = moduleNameString (unLoc ideclName) <> " should be imported " <> hint
              Left $ warn msg (reLoc i) i' []

getRestrictItem :: LocatedA ModuleName -> CompiledRestrictModules -> CompiledRestrictItem
getRestrictItem (L _ mn) CompiledRestrictModules{..} =
    let !u = uniqueOfFS (moduleNameFS mn)
        mexact = IntMap.lookup u crmExact
        modStr = moduleNameString mn
        wildHits = [(raw, comp) | (pat, raw, comp) <- crmWildcards, matchWildcard pat modStr]
     in case (mexact, wildHits) of
          (Nothing, []) -> crmDefaultItem
          (Nothing, [(_, comp)]) -> comp
          (Nothing, (r, _) : rs) -> compileRestrictItem (sconcat (r NonEmpty.:| map fst rs))
          (Just _, []) -> crmExactCompiled IntMap.! u
          (Just exact, ws) -> compileRestrictItem (sconcat (exact NonEmpty.:| map fst ws))

importListToIdents :: IE GhcPs -> [String]
importListToIdents =
  catMaybes .
  \case (IEVar _ n _)              -> [fromName n]
        (IEThingAbs _ n _)         -> [fromName n]
        (IEThingAll _ n _)         -> [fromName n]
        (IEThingWith _ n _ ns _)   -> fromName n : map fromName ns
        _                        -> []
  where
    fromName :: LIEWrappedName GhcPs -> Maybe String
    fromName wrapped =
      case unLoc wrapped of
        IEName    _ n -> fromId (unLoc n)
        IEPattern _ n -> ("pattern " ++) <$> fromId (unLoc n)
        IEType    _ n -> ("type " ++) <$> fromId (unLoc n)

    fromId :: IdP GhcPs -> Maybe String
    fromId (Unqual n) = Just $ occNameString n
    fromId (Qual _ n) = Just $ occNameString n
    fromId (Orig _ n) = Just $ occNameString n
    fromId (Exact _)  = Nothing

checkFunctions :: Scope -> String -> [LHsDecl GhcPs] -> CompiledRestrictFunctions -> [Idea]
checkFunctions _ _ _ (CompiledRestrictFunctions True mp) | IntMap.null mp = []
checkFunctions scope modu decls (CompiledRestrictFunctions def mp) =
    revFast $ foldl' checkDecl [] decls
  where
    revFast [] = []
    revFast [a] = [a]
    revFast xs = reverse xs

    defaultWithins = [(WmAny, WmAny) | def]

    checkDecl !acc d =
      let dname = fromMaybe "" (declName d)
       in foldlDeclRdrNames (checkName dname) acc d

    checkName dname !acc x =
      let !u = uniqueOfFS (occNameFS (rdrNameOcc (unLoc x)))
       in case IntMap.lookup u mp of
            Nothing
              | def -> acc
              | otherwise ->
                  case restrictFunctionHint modu dname defaultWithins Nothing typeAppCounts typeAppSites x of
                    Nothing -> acc
                    Just hint -> (ideaMessage Nothing $ ideaNoTo $ warn hint (reLoc x) (reLoc x) []){ideaDecl = [dname]} : acc
            Just rf ->
              let xMods = possModules scope x
                  (withins, message, typeApp) = fromMaybe (defaultWithins, Nothing, Nothing) (findCompiledFunction rf xMods)
               in case restrictFunctionHint modu dname withins typeApp typeAppCounts typeAppSites x of
                    Nothing -> acc
                    Just hint -> (ideaMessage message $ ideaNoTo $ warn hint (reLoc x) (reLoc x) []){ideaDecl = [dname]} : acc

    typeAppCounts = typeApplicationCounts decls
    typeAppSites = typeApplicationSites decls

-- | How many visible type applications a name carries. A wildcard argument is
-- still a visible type application, but it fixes nothing, so the two numbers
-- differ for @fromIntegral \@_ \@_@ and the two restrictions ask about
-- different ones.
data TypeAppCount = TypeAppCount
    {typeAppWritten :: !Int -- ^ every @\@T@, wildcards included
    ,typeAppFixed :: !Int -- ^ only those that actually fix a type
    }

noTypeApps :: TypeAppCount
noTypeApps = TypeAppCount {typeAppWritten = 0, typeAppFixed = 0}

addTypeAppCounts :: TypeAppCount -> TypeAppCount -> TypeAppCount
addTypeAppCounts c1 c2 = TypeAppCount
    {typeAppWritten = typeAppWritten c1 + typeAppWritten c2
    ,typeAppFixed = typeAppFixed c1 + typeAppFixed c2
    }

-- | The hint to emit for a use of a (possibly) restricted function, or
-- 'Nothing' if the use is allowed. A 'within' violation takes precedence over a
-- visible type application violation.
restrictFunctionHint
    :: String -> String -> [(WildcardMatcher, WildcardMatcher)] -> Maybe RestrictTypeApp
    -> Map SrcSpanD TypeAppCount -> Set SrcSpanD -> LocatedN RdrName -> Maybe String
restrictFunctionHint modu dname withins typeApp typeAppCounts typeAppSites x
    | not $ withinCompiled modu dname withins = Just "Avoid restricted function"
    | otherwise = case typeApp of
        Nothing -> Nothing
        Just (TypeAppRequired n)
            | sp `Set.member` typeAppSites, typeAppFixed count < n -> Just "Use visible type application"
            | otherwise -> Nothing
        Just TypeAppForbidden
            | sp `Set.member` typeAppSites, typeAppWritten count > 0 -> Just "Avoid visible type application"
            | otherwise -> Nothing
  where
    sp = SrcSpanD (locA (getLoc x))
    count = Map.findWithDefault noTypeApps sp typeAppCounts

-- | Source spans of the names that can carry a visible type application: the
-- head of an expression, and a constructor in a prefix pattern.
typeApplicationSites :: [LHsDecl GhcPs] -> Set SrcSpanD
typeApplicationSites decls = Set.difference sites infixOperators
  where
    !(sites, infixOperators) = foldl' goDecl (Set.empty, Set.empty) decls

    goDecl !acc d =
      let !acc1 = foldlDeclExprs goExpr acc d
       in foldlDeclPats goPat acc1 d

    goExpr (!s, !ops) = \case
      L _ (HsVar _ name) -> (Set.insert (SrcSpanD (locA (getLoc name))) s, ops)
      L _ (OpApp _ _ (L _ (HsVar _ name)) _) -> (s, Set.insert (SrcSpanD (locA (getLoc name))) ops)
      L _ (SectionL _ _ (L _ (HsVar _ name))) -> (s, Set.insert (SrcSpanD (locA (getLoc name))) ops)
      L _ (SectionR _ (L _ (HsVar _ name)) _) -> (s, Set.insert (SrcSpanD (locA (getLoc name))) ops)
      _ -> (s, ops)

    goPat (!s, !ops) = \case
      L _ (ConPat _ name PrefixCon{}) -> (Set.insert (SrcSpanD (locA (getLoc name))) s, ops)
      _ -> (s, ops)

-- | A map from the source span of a name to the visible type applications
-- attached to it.
typeApplicationCounts :: [LHsDecl GhcPs] -> Map SrcSpanD TypeAppCount
typeApplicationCounts = foldl' goDecl Map.empty
  where
    goDecl !acc d =
      let !acc1 = foldlDeclExprs goExpr acc d
       in foldlDeclPats goPat acc1 d

    goExpr !acc = \case
      L _ (HsAppType _ fun (HsWC _ ty))
        | Just h <- typeAppHead fun ->
            Map.insertWith addTypeAppCounts (SrcSpanD (locA (getLoc h))) (countTypeApps [ty]) acc
      _ -> acc

    goPat !acc = \case
      L _ (ConPat _ name (PrefixCon tyArgs _))
        | not (null tyArgs) ->
            Map.insertWith addTypeAppCounts (SrcSpanD (locA (getLoc name))) (countTypeApps [t | HsConPatTyArg _ (HsTP _ t) <- tyArgs]) acc
      _ -> acc

-- | A wildcard argument, as in @fromIntegral \@_ \@_@, leaves the type just as
-- inferred as writing no type argument at all, so it is written but fixes
-- nothing.
countTypeApps :: [LHsType GhcPs] -> TypeAppCount
countTypeApps tys = TypeAppCount
    {typeAppWritten = length tys
    ,typeAppFixed = length $ filter (not . isWildcardTy) tys
    }
  where
    isWildcardTy :: LHsType GhcPs -> Bool
    isWildcardTy = \case
        L _ HsWildCardTy{} -> True
        _ -> False

-- | The head name of an application chain, looking through value and type
-- applications and parentheses. Only walks the function spine, never into
-- arguments, so applications of distinct functions don't interfere.
typeAppHead :: LHsExpr GhcPs -> Maybe (LocatedN RdrName)
typeAppHead = \case
    L _ (HsVar _ name)      -> Just name
    L _ (HsApp _ fun _)     -> typeAppHead fun
    L _ (HsAppType _ fun _) -> typeAppHead fun
    L _ (HsPar _ fun)       -> typeAppHead fun
    _                       -> Nothing

-- Returns Just iff there are rules for x, which are either unqualified, or qualified with a module that is
-- one of x's possible modules.
findCompiledFunction
    :: CompiledRestrictFun
    -> [ModuleName]
    -> Maybe ([(WildcardMatcher, WildcardMatcher)], Maybe String, Maybe RestrictTypeApp)
findCompiledFunction (CompiledRestrictFun entries) possMods = do
    n <- nonEmpty [(crfeWithin e, crfeMessage e, crfeTypeApp e) | e <- entries, maybe True (`elem` possMods) (crfeModule e)]
    let (withins, message, typeApp) = sconcat n
    pure (withins, message, (\(Max (Arg _ restrictTypeApp)) -> restrictTypeApp) <$> typeApp)
