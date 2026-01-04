{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE PartialTypeSignatures #-}

module Main (main) where

import Control.Monad (forM_)
import Control.Monad.IO.Class (MonadIO)
import Data.ByteString.Char8 qualified as BS
import Data.Char (isDigit)
import Data.Function (on)
import Data.List (sortBy)
import GHC.Generics (Generic)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Fold qualified as Fold
import Streamly.Internal.Data.Array qualified as Array
import Streamly.Internal.Data.MutArray qualified as MutArray
import Streamly.Internal.Data.Unfold qualified as Unfold
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : (read -> nPairs) : _) <- getArgs
  inputBS <- BS.readFile inputPath
  input <- Unfold.fold (Fold.lmap bsReadInt $ oneV3 `Fold.many` Array.create) Unfold.fromList $ BS.splitWith (not . isDigit) inputBS
  (,) <$> part1 input nPairs <*> part2 input

type Input = Array.Array (V3 Int)

part1 :: Input -> Int -> IO Int
part1 vs nPairs = do
  dsu <- newDsu (Array.length vs)
  forM_ (take nPairs $ sortedPairs vs) $ uncurry (dsuUnion dsu)
  sizes <- Unfold.fold Fold.toList dsuSizes dsu
  pure $ product $ take 3 $ sortBy (flip compare) sizes

part2 :: Input -> IO Int
part2 vs = do
  dsu <- newDsu (Array.length vs)
  Just ((vs !) -> MkV3 x _ _, (vs !) -> MkV3 x' _ _) <- Unfold.fold (Fold.filterM (uncurry (dsuUnion dsu)) Fold.latest) Unfold.fromList (sortedPairs vs)
  pure $ x * x'

sortedPairs :: Input -> [(Int, Int)]
sortedPairs vs = sortBy (compare `on` (\(i, j) -> sqDist (vs ! i) (vs ! j))) [(i, j) | i <- [0 .. Array.length vs - 1], j <- [i + 1 .. Array.length vs - 1]]

infixl 9 !
(!) :: (Array.Unbox a) => Array.Array a -> Int -> a
(!) = flip Array.unsafeGetIndex

data V3 a = MkV3 a a a
  deriving stock (Generic, Show, Ord, Eq, Functor, Foldable)
  deriving anyclass (Array.Unbox)

instance Applicative V3 where
  pure a = MkV3 a a a
  MkV3 f1 f2 f3 <*> MkV3 a1 a2 a3 = MkV3 (f1 a1) (f2 a2) (f3 a3)

oneV3 :: (Monad m) => Fold.Fold m a (V3 a)
oneV3 = (\(Just a) (Just b) (Just c) -> MkV3 a b c) <$> Fold.one <*> Fold.one <*> Fold.one

sqDist :: V3 Int -> V3 Int -> Int
sqDist a b = sum $ fmap (^ (2 :: Int)) $ subtract <$> a <*> b

bsReadInt :: BS.ByteString -> Int
bsReadInt bs = case BS.readInt bs of
  Just (n, _) -> n
  Nothing -> error "Invalid integer"

newtype Dsu = MkDsu {parent :: MutArray.MutArray Int}

newDsu :: (MonadIO m) => Int -> m Dsu
newDsu n = MkDsu <$> Unfold.fold (MutArray.createOf n) Unfold.repeat ((-1) :: Int)

dsuFind :: (MonadFail m, MonadIO m) => Dsu -> Int -> m Int
dsuFind dsu = go
  where
    go x = do
      Just p <- MutArray.getIndex x dsu.parent
      if p < 0
        then pure x
        else do
          root <- go p
          MutArray.putIndex x dsu.parent root
          pure root

dsuUnion :: (MonadIO m, MonadFail m) => Dsu -> Int -> Int -> m Bool
dsuUnion dsu x y = do
  rx <- dsuFind dsu x
  ry <- dsuFind dsu y
  if rx == ry
    then pure False
    else do
      Just sx <- MutArray.getIndex rx dsu.parent
      Just sy <- MutArray.getIndex ry dsu.parent
      if sx < sy
        then do
          MutArray.putIndex rx dsu.parent (sx + sy)
          MutArray.putIndex ry dsu.parent rx
        else do
          MutArray.putIndex ry dsu.parent (sx + sy)
          MutArray.putIndex rx dsu.parent ry
      pure True

dsuSizes :: (MonadIO m) => Unfold.Unfold m Dsu Int
dsuSizes = fmap negate $ Unfold.filter (< 0) $ Unfold.lmap (.parent) MutArray.reader