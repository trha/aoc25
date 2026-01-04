{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Control.Monad (forM_, when)
import Data.ByteString.Char8 qualified as BS
import Data.Functor ((<&>))
import Data.Maybe (fromJust, isJust)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Fold qualified as Fold
import Streamly.Internal.Data.MutArray qualified as MutArray
import Streamly.Internal.Data.Unfold qualified as Unfold
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  input <- pInput <$> BS.readFile inputPath
  (,) <$> part1 input <*> part2 input

part1 :: Input -> IO Int
part1 input =
  Unfold.fold
    (Fold.foldlM' traceBeam (pure $ Array.fromList [input.startX]) <&> \fin -> Array.length fin - 1)
    Unfold.enumerateFromToIntegral
    (2, cy input - 1)
  where
    traceBeam :: Array.Array Int -> Int -> IO (Array.Array Int)
    traceBeam prevTachyons y =
      Unfold.fold Array.create (splitTachyons input.cx (Unfold.supply (input, y) ithRowSplitters) (Unfold.supply prevTachyons Array.reader)) ()

part2 :: Input -> IO Int
part2 input = do
  dp <- Unfold.fold (MutArray.createOf input.cx) Unfold.repeat (0 :: Int)
  MutArray.putIndex input.startX dp 1
  forM_ [2 .. cy input - 1] \y -> do
    (\f -> Unfold.fold (Fold.drainMapM f) ithRowSplitters (input, y)) \splitterIx -> do
      top <- MutArray.modifyIndex splitterIx dp (0,)
      when (splitterIx > 0) $ MutArray.modifyIndex (splitterIx - 1) dp (\x -> (x + top, ()))
      when (splitterIx + 1 < input.cx) $ MutArray.modifyIndex (splitterIx + 1) dp (\x -> (x + top, ()))
  Unfold.fold Fold.sum MutArray.reader dp

pInput :: BS.ByteString -> Input
pInput str =
  MkInput
    { grid = str
    , startX = fromJust $ BS.elemIndex 'S' str
    , cx = fromJust $ BS.elemIndex '\n' str
    }

data Input = MkInput
  { grid :: BS.ByteString
  , startX :: Int
  , cx :: Int
  }
  deriving (Show)

cy :: Input -> Int
cy input = (BS.length input.grid + 1) `quot` (input.cx + 1)

ithRowRange :: Input -> Int -> (Int, Int)
ithRowRange input y =
  let rowStart = y * (input.cx + 1)
      rowEnd = rowStart + input.cx - 1
   in (rowStart, rowEnd)

ithRowSplitters :: (Monad m) => Unfold.Unfold m (Input, Int) Int
ithRowSplitters =
  fmap fromJust
    . Unfold.filter isJust
    $ Unfold.zipWith
      (\i c -> if c == '^' then Just i else Nothing)
      (Unfold.lmap (const 0) Unfold.enumerateFromIntegral)
      (Unfold.lmap (\(input, y) -> let (start, end) = ithRowRange input y in (input.grid, start, end)) unfoldSubBS)

splitTachyons
  :: (Monad m)
  => Int
  -- ^ Row length
  -> Unfold.Unfold m a Int
  -- ^ Splitter positions on the current row
  -> Unfold.Unfold m a Int
  -- ^ Tachyon positions on the previous row
  -> Unfold.Unfold m a Int
  -- ^ Tachyon positions on the current row
splitTachyons n splitters tachyons =
  Unfold.lmap
    ( \case
        ISLeft _ -> []
        ISRight i -> [i]
        ISBoth i -> [i - 1 | i > 0] ++ [i + 1 | i < n - 1]
    )
    Unfold.fromList
    `Unfold.unfoldEach` mergeJoin splitters tachyons

data ItemSource a
  = ISLeft a
  | ISRight a
  | ISBoth a

data MergeJoinState l r a
  = Drain l r
  | HeldLeft l r a
  | HeldRight l r a
  | DrainLeft l
  | DrainRight r

mergeJoin :: (Ord b, Monad m) => Unfold.Unfold m a b -> Unfold.Unfold m a b -> Unfold.Unfold m a (ItemSource b)
mergeJoin (Unfold.Unfold lstep linject) (Unfold.Unfold rstep rinject) = Unfold.Unfold step inject
  where
    inject seed = Drain <$> linject seed <*> rinject seed

    step (Drain lstate rstate) =
      lstep lstate
        <&> Unfold.Skip . \case
          Unfold.Yield lv lstate -> HeldLeft lstate rstate lv
          Unfold.Skip lstate -> Drain lstate rstate
          Unfold.Stop -> DrainRight rstate
    step (HeldLeft lstate rstate lv) =
      rstep rstate <&> \case
        Unfold.Yield rv rstate -> case compare lv rv of
          LT -> Unfold.Yield (ISLeft lv) (HeldRight lstate rstate rv)
          EQ -> Unfold.Yield (ISBoth lv) (Drain lstate rstate)
          GT -> Unfold.Yield (ISRight rv) (HeldLeft lstate rstate lv)
        Unfold.Skip rstate -> Unfold.Skip (HeldLeft lstate rstate lv)
        Unfold.Stop -> Unfold.Yield (ISLeft lv) (DrainLeft lstate)
    step (HeldRight lstate rstate rv) =
      lstep lstate <&> \case
        Unfold.Yield lv lstate -> case compare lv rv of
          LT -> Unfold.Yield (ISLeft lv) (HeldRight lstate rstate rv)
          EQ -> Unfold.Yield (ISBoth lv) (Drain lstate rstate)
          GT -> Unfold.Yield (ISRight rv) (HeldLeft lstate rstate lv)
        Unfold.Skip lstate -> Unfold.Skip (HeldRight lstate rstate rv)
        Unfold.Stop -> Unfold.Yield (ISRight rv) (DrainRight rstate)
    step (DrainLeft lstate) =
      lstep lstate <&> \case
        Unfold.Yield lv lstate -> Unfold.Yield (ISLeft lv) (DrainLeft lstate)
        Unfold.Skip lstate -> Unfold.Skip (DrainLeft lstate)
        Unfold.Stop -> Unfold.Stop
    step (DrainRight rstate) =
      rstep rstate <&> \case
        Unfold.Yield rv rstate -> Unfold.Yield (ISRight rv) (DrainRight rstate)
        Unfold.Skip rstate -> Unfold.Skip (DrainRight rstate)
        Unfold.Stop -> Unfold.Stop

unfoldSubBS :: (Applicative m) => Unfold.Unfold m (BS.ByteString, Int, Int) Char
unfoldSubBS = Unfold.lmap (\(bs, start, end) -> BS.take (end - start + 1) $ BS.drop start bs) unfoldBS

unfoldBS :: (Applicative m) => Unfold.Unfold m BS.ByteString Char
unfoldBS = Unfold.lmap BS.unpack Unfold.fromList
