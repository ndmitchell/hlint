{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Generic traversals over 'Data' values with the same operations and
-- results as "Data.Generics.Uniplate.DataOnly", but able to skip subtrees.
--
-- Uniplate decides whether to enter a subtree with an oracle built from the
-- 'Data' type graph. It discovers the fields of a constructor with
-- 'fromConstr', which builds a value whose fields are errors. On GHC's syntax
-- tree that throws for every type with a strict field, so Uniplate builds no
-- oracle and walks every node, including every exact-print annotation,
-- source span and token. (Run HLint with @UNIPLATE_VERBOSE=1@ to see each
-- lookup fail.)
--
-- This module finds the field types of a constructor with 'gunfold' and an
-- accumulator that never builds a value, so strict fields do no harm. A
-- subtree is skipped only when its type provably cannot contain the target
-- type. Types it cannot analyse (a 'gunfold' that fails, or a 'NoRep' type
-- not known to be a leaf) are assumed to contain anything, so the result is
-- never smaller than a full traversal, only faster.
module GHC.Util.Uniplate
  ( -- * Operations on one type
    universe
  , children
  , transform
  , transformM
  , rewrite
  , descend
  , descendM
  , holes
  , contexts
  , para
    -- * Operations between two types
  , universeBi
  , childrenBi
  , transformBi
  , transformBiM
  , descendBi
  , descendBiM
    -- * Diagnostics
  , opaqueTypes
  ) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Control.Monad.ST (runST)
import Control.Monad.Trans.State.Strict (evalState, state)
import Data.Bits ((.&.))
import Data.Data
import Data.IORef
import Data.Either.Extra (fromRight)
import Data.IORef.Extra (atomicModifyIORef'_)
import Data.List.Extra (drop1, zipFrom)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Primitive.PrimArray
import Data.Set qualified as Set
import Data.Word (Word64, Word8)
import GHC.Fingerprint (Fingerprint (..))
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)
import Type.Reflection qualified as R
import Type.Reflection.Unsafe qualified as RU

---------------------------------------------------------------------
-- OPERATIONS

-- | The value and all its substructures of the same type, in pre-order.
universe :: forall a. Data a => a -> [a]
universe x = reverse $ go x []
  where
    tf = targetFollow @a @a
    go :: a -> [a] -> [a]
    go y acc = collectFields tf go y (y : acc)

-- | The maximal substructures of the same type, excluding the value itself.
children :: forall a. Data a => a -> [a]
children x = reverse $ collectFields (targetFollow @a @a) (:) x []

-- | Apply a function to each child.
descend :: forall a. Data a => (a -> a) -> a -> a
descend f = gmapT (mapTargets (targetFollow @a @a) f)

descendM :: forall a m. (Data a, Monad m) => (a -> m a) -> a -> m a
descendM f = gmapM (mapTargetsM (targetFollow @a @a) f)

-- | Apply a function bottom-up to every substructure.
transform :: Data a => (a -> a) -> a -> a
transform f = g
  where
    g = f . descend g

transformM :: (Data a, Monad m) => (a -> m a) -> a -> m a
transformM f = g
  where
    g x = f =<< descendM g x

-- | Rewrite bottom-up until a fixed point.
rewrite :: Data a => (a -> Maybe a) -> a -> a
rewrite f = transform g
  where
    g x = maybe x (rewrite f) (f x)

-- | Each child with a function to replace it.
holes :: forall a. Data a => a -> [(a, a -> a)]
holes x =
  [ (c, \c' -> rebuild $ before <> (c' : drop1 after))
  | (i, c) <- zipFrom (0 :: Int) cs
  , let (before, after) = splitAt i cs
  ]
  where
    cs = children x
    rebuild :: [a] -> a
    rebuild = evalState $ gmapM (mapTargetsM (targetFollow @a @a) (const next)) x
    next = state $ \case
      y : ys -> (y, ys)
      [] -> error "GHC.Util.Uniplate.holes: too few children"

-- | Every substructure with a function to replace it in the whole value.
contexts :: Data a => a -> [(a, a -> a)]
contexts x =
  (x, id) : [(y, ctx . context) | (child, ctx) <- holes x, (y, context) <- contexts child]

para :: Data a => (a -> [r] -> r) -> a -> r
para op x = op x $ fmap (para op) (children x)

-- | All substructures of type @to@, in pre-order.
universeBi :: forall from to. (Data from, Data to) => from -> [to]
universeBi x = reverse $ collectTargets (targetFollow @from @to) go x []
  where
    tf = targetFollow @to @to
    go :: to -> [to] -> [to]
    go y acc = collectFields tf go y (y : acc)

-- | The maximal substructures of type @to@. A value of type @to@ is its own
-- only result.
childrenBi :: forall from to. (Data from, Data to) => from -> [to]
childrenBi x = reverse $ collectTargets (targetFollow @from @to) (:) x []

descendBi :: forall from to. (Data from, Data to) => (to -> to) -> from -> from
descendBi = mapTargets (targetFollow @from @to)

descendBiM :: forall from to m. (Data from, Data to, Monad m) => (to -> m to) -> from -> m from
descendBiM = mapTargetsM (targetFollow @from @to)

transformBi :: (Data from, Data to) => (to -> to) -> from -> from
transformBi f = descendBi (transform f)

transformBiM :: (Data from, Data to, Monad m) => (to -> m to) -> from -> m from
transformBiM f = descendBiM (transformM f)

---------------------------------------------------------------------
-- TRAVERSAL WORKERS

-- | What to look for and which types may contain it.
data TargetFollow to = TargetFollow !(R.TypeRep to) !Follow

-- | Collect from the maximal substructures of type @to@, strictly and in
-- reverse: the result of the last one ends up first. The list operations
-- reverse the result once at the end.
--
-- Folding with a @newtype@ accumulator allocates nothing per field visited,
-- where a lazy right fold ('gmapQr') allocates a closure for every field,
-- including the many exact-print annotations that are skipped straight away.
collectTargets :: forall to r d. Data d => TargetFollow to -> (to -> r -> r) -> d -> r -> r
collectTargets (TargetFollow tr follow) f = go
  where
    go :: forall e. Data e => e -> r -> r
    go x !acc = case R.eqTypeRep (R.typeOf x) tr of
      Just R.HRefl -> f x acc
      Nothing
        | follows follow (typedFingerprint $ R.typeOf x) -> unAcc $ gfoldl (step go) (const $ Acc acc) x
        | otherwise -> acc

-- | 'collectTargets' over the fields of a value, without looking at the
-- value itself.
collectFields :: forall to r d. Data d => TargetFollow to -> (to -> r -> r) -> d -> r -> r
collectFields tf f x acc = unAcc $ gfoldl (step $ collectTargets tf f) (const $ Acc acc) x

newtype Acc r a = Acc {unAcc :: r}

step :: Data d => (forall e. Data e => e -> r -> r) -> Acc r (d -> b) -> d -> Acc r b
step go (Acc acc) y = let !acc' = go y acc in Acc acc'
{-# INLINE step #-}

-- | Replace the maximal substructures of type @to@.
mapTargets :: forall to d. Data d => TargetFollow to -> (to -> to) -> d -> d
mapTargets (TargetFollow tr follow) f = go
  where
    go :: forall e. Data e => e -> e
    go x = case R.eqTypeRep (R.typeOf x) tr of
      Just R.HRefl -> f x
      Nothing
        | follows follow (typedFingerprint $ R.typeOf x) -> gmapT go x
        | otherwise -> x

mapTargetsM :: forall to d m. (Data d, Monad m) => TargetFollow to -> (to -> m to) -> d -> m d
mapTargetsM (TargetFollow tr follow) f = go
  where
    go :: forall e. Data e => e -> m e
    go x = case R.eqTypeRep (R.typeOf x) tr of
      Just R.HRefl -> f x
      Nothing
        | follows follow (typedFingerprint $ R.typeOf x) -> gmapM go x
        | otherwise -> pure x

---------------------------------------------------------------------
-- THE TYPE GRAPH

-- | A type with its 'Data' dictionary, without a value.
data DataBox where
  DataBox :: Data a => Proxy a -> DataBox

boxKey :: DataBox -> TypeRep
boxKey (DataBox p) = typeRep p

-- | The immediate field types of every constructor of a type, or 'Opaque'
-- when they cannot be determined.
data Node
  = Fields [DataBox]
  | Opaque

-- | Which types to enter when looking for one type: for every explored
-- type, whether it may contain the target. Types that the graph does not
-- know, which can only appear inside opaque values, are entered.
--
-- This is consulted for every child of every node visited, so it is an
-- open-addressing hash table on the type's fingerprint: usually one or two
-- reads from flat arrays.
--
-- The fields are the mask for slot numbers, the two words of each slot's
-- fingerprint, and each slot's value: 0 when empty, 1 to enter, 2 to skip.
data Follow = Follow !Int !(PrimArray Word64) !(PrimArray Word8)

mkFollow :: Set TypeRep -> Set TypeRep -> Follow
mkFollow known enter = runST $ do
  keys <- newPrimArray (2 * size)
  values <- newPrimArray size
  setPrimArray keys 0 (2 * size) 0
  setPrimArray values 0 size 0
  forM_ (Set.toList known) $ \t -> do
    let Fingerprint hi lo = typeRepFingerprint t
    slot <- freeSlot values (fromIntegral hi .&. mask)
    writePrimArray keys (2 * slot) hi
    writePrimArray keys (2 * slot + 1) lo
    writePrimArray values slot (if t `Set.member` enter then 1 else 2)
  Follow mask <$> unsafeFreezePrimArray keys <*> unsafeFreezePrimArray values
  where
    -- A power of two with at least half the slots empty.
    size = until (>= 2 * max 1 (Set.size known)) (* 2) 16
    mask = size - 1

    freeSlot :: PrimMonad m => MutablePrimArray (PrimState m) Word8 -> Int -> m Int
    freeSlot values i = do
      v <- readPrimArray values i
      if v == 0 then pure i else freeSlot values ((i + 1) .&. mask)

-- | Whether to enter a value whose type has this fingerprint.
follows :: Follow -> Fingerprint -> Bool
follows (Follow mask keys values) (Fingerprint hi lo) = probe (fromIntegral hi .&. mask)
  where
    probe i = case indexPrimArray values i of
      0 -> True
      v
        | indexPrimArray keys (2 * i) == hi && indexPrimArray keys (2 * i + 1) == lo -> v == 1
        | otherwise -> probe ((i + 1) .&. mask)
{-# INLINE follows #-}

typedFingerprint :: R.TypeRep a -> Fingerprint
typedFingerprint = RU.typeRepFingerprint
{-# INLINE typedFingerprint #-}

nodeOf :: forall a. Data a => Proxy a -> Node
nodeOf p = unsafeDupablePerformIO $ do
  res <- try @SomeException . evaluate $ analyse
  pure $ fromRight Opaque res
  where
    analyse :: Node
    analyse = case dataTypeRep $ dataTypeOf (undefined :: a) of
      AlgRep constrs -> let fs = concatMap (fieldsOf p) constrs in length fs `seq` Fields fs
      NoRep
        | isLeaf (typeRep p) -> Fields []
        | otherwise -> Opaque
      _ -> Fields []

-- | The field types of one constructor, found by running 'gunfold' with an
-- accumulator in place of the constructor.
fieldsOf :: forall a. Data a => Proxy a -> Constr -> [DataBox]
fieldsOf _ c = case gunfold k z c :: Collect a of Collect xs -> reverse xs
  where
    k :: forall b r. Data b => Collect (b -> r) -> Collect r
    k (Collect xs) = Collect (DataBox (Proxy :: Proxy b) : xs)
    z :: forall r. r -> Collect r
    z _ = Collect []

newtype Collect a = Collect [DataBox]

-- | 'NoRep' types whose 'gfoldl' never shows any children. Treating them as
-- leaves is what makes pruning possible: almost every node of the syntax
-- tree contains a source span or a name.
isLeaf :: TypeRep -> Bool
isLeaf k = tyConName (typeRepTyCon k) `Set.member` leafTyCons

leafTyCons :: Set String
leafTyCons =
  Set.fromList
    [ "FastString"
    , "RealSrcSpan"
    , "SrcSpan"
    , "UnhelpfulSpanReason"
    , "BufSpan"
    , "BufPos"
    , "OccName"
    , "ModuleName"
    , "Name"
    , "Module"
    , "GenModule"
    , "Unit"
    , "GenUnit"
    , "UnitId"
    , "Unique"
    , "Var"
    , "DataCon"
    , "TyCon"
    , "CoercionHole"
    , "CoAxiomRule"
    , "ByteString"
    , "ShortByteString"
    , "Text"
    ]

-- | The explored types, and for each type the types with a field of that
-- type. Kept together so that each oracle only walks the ancestors of its
-- target.
data Graph = Graph !(Map TypeRep Node) !(Map TypeRep (Set TypeRep))

emptyGraph :: Graph
emptyGraph = Graph Map.empty Map.empty

unionGraph :: Graph -> Graph -> Graph
unionGraph (Graph n1 p1) (Graph n2 p2) = Graph (Map.union n1 n2) (Map.unionWith Set.union p1 p2)

-- | All types reachable from the given ones.
explore :: [DataBox] -> Graph
explore = exploreFrom emptyGraph

-- | Extend a graph with the types reachable from the given ones.
exploreFrom :: Graph -> [DataBox] -> Graph
exploreFrom = go
  where
    go graph [] = graph
    go graph@(Graph nodes parents) (b@(DataBox p) : rest)
      | key `Map.member` nodes = go graph rest
      | otherwise =
          let node = nodeOf p
              next = case node of
                Fields fs -> fs
                Opaque -> []
              parents' = foldr (\f -> Map.insertWith Set.union (boxKey f) (Set.singleton key)) parents next
           in go (Graph (Map.insert key node nodes) parents') (next <> rest)
      where
        key = boxKey b

-- | The types from which a value of the target type, or an opaque type, can
-- be reached.
buildFollow :: TypeRep -> Graph -> Follow
buildFollow target (Graph nodes parentsOf) = mkFollow (Map.keysSet nodes) (closure Set.empty starts)
  where
    starts :: [TypeRep]
    starts = target : [t | (t, Opaque) <- Map.toList nodes]

    -- Every type with a path to a start, excluding a start that only
    -- reaches itself through no edges.
    closure :: Set TypeRep -> [TypeRep] -> Set TypeRep
    closure seen [] = seen
    closure seen (t : ts) =
      let parents = maybe [] Set.toList $ Map.lookup t parentsOf
          new = filter (`Set.notMember` seen) parents
          seen' = foldr Set.insert seen new
          opaqueSelf = case Map.lookup t nodes of
            Just Opaque -> Set.insert t
            _ -> id
       in closure (opaqueSelf seen') (new <> ts)

---------------------------------------------------------------------
-- THE ORACLE CACHE

{-# NOINLINE followCache #-}
followCache :: IORef (Map (TypeRep, TypeRep) Follow)
followCache = unsafePerformIO $ newIORef Map.empty

-- | The type graph explored so far, shared by all oracles. Whether a type
-- may contain another does not depend on where the traversal started, so
-- the graph only grows.
{-# NOINLINE graphCache #-}
graphCache :: IORef Graph
graphCache = unsafePerformIO $ newIORef emptyGraph

-- | The oracle for finding @to@ inside @from@. Built once per pair of types
-- and shared by all threads.
targetFollow :: forall from to. (Data from, Data to) => TargetFollow to
targetFollow = TargetFollow (R.typeRep @to) follow
  where
    key = (typeRep (Proxy :: Proxy from), typeRep (Proxy :: Proxy to))
    follow = unsafeDupablePerformIO $ do
      cached <- Map.lookup key <$> readIORef followCache
      case cached of
        Just f -> pure f
        Nothing -> do
          known <- readIORef graphCache
          let graph = exploreFrom known [DataBox (Proxy :: Proxy from), DataBox (Proxy :: Proxy to)]
              f = buildFollow (snd key) graph
          _ <- evaluate f
          atomicModifyIORef'_ graphCache (`unionGraph` graph)
          atomicModifyIORef'_ followCache $ Map.insert key f
          pure f

-- | The types reachable from @a@ that cannot be analysed and so are always
-- entered. Used to check that no common type defeats the pruning.
opaqueTypes :: forall a. Data a => Proxy a -> [String]
opaqueTypes p = case explore [DataBox p] of
  Graph nodes _ -> [show t | (t, Opaque) <- Map.toList nodes]
