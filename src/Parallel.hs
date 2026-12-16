{-# LANGUAGE ImportQualifiedPost #-}

{-
The parallel function (specialised to lists) is equivalent to:

parallel = pure . withStrategy (parList $ seqList r0) . map unsafePerformIO

However, this version performs about 10% slower with 2 processors in GHC 6.12.1
-}

module Parallel(parallel, parallelPrioritised) where

import System.IO.Unsafe
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
import Data.List (sortOn)
import Data.Ord (Down(..))
import Data.Vector qualified as V


parallel :: Int -> [IO a] -> IO [a]
parallel j = if j <= 1 then parallel1 else parallelN j


-- | Like 'parallel', running higher-priority tasks first when @j > 1@ while
--   returning results in the original input order.
parallelPrioritised :: Ord p => Int -> [(p, IO a)] -> IO [a]
parallelPrioritised j xs
  | j <= 1 = parallel1 (map snd xs)
  | otherwise = do
      ms <- mapM (const newEmptyMVar) xs
      let ordered = V.fromList [(m, act) | (m, (_, act)) <- sortOn (Down . fst . snd) (zip ms xs)]
      runPool j ordered ms


parallel1 :: [IO a] -> IO [a]
parallel1 [] = pure []
parallel1 (x:xs) = do
    x2 <- x
    xs2 <- unsafeInterleaveIO $ parallel1 xs
    pure $ x2:xs2


parallelN :: Int -> [IO a] -> IO [a]
parallelN j xs = do
    ms <- mapM (const newEmptyMVar) xs
    let tasks = V.fromList (zip ms xs)
    runPool j tasks ms


runPool :: Int -> V.Vector (MVar (Either SomeException a), IO a) -> [MVar (Either SomeException a)] -> IO [a]
runPool j tasks ms = do
    let n = V.length tasks
    nextRef <- newIORef (0 :: Int)
    forM_ [0 .. j - 1] $ \cap ->
        forkOn cap (worker nextRef n)
    let throwE x = throw (x :: SomeException)
    parallel1 $ map (fmap (either throwE id) . takeMVar) ms
  where
    worker nextRef n = do
        i <- atomicModifyIORef' nextRef (\k -> let k' = k + 1 in k' `seq` (k', k))
        when (i < n) $ do
            let (m, act) = tasks V.! i
            putMVar m =<< try act
            worker nextRef n
