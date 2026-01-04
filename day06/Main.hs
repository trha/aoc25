{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Main (main) where

import Control.Applicative ((<|>))
import Data.ByteString.Char8 qualified as BS
import Data.Char (isDigit)
import Data.Functor (($>))
import Data.Functor.Identity (Identity (..))
import Data.Maybe (fromJust)
import GHC.Generics (Generic)
import Streamly.Data.Array (Array)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Stream qualified as Stream
import Streamly.Internal.Data.Fold qualified as Fold
import Streamly.Internal.Data.Parser as P
import Streamly.Internal.Data.Unfold qualified as Unfold
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  inputBS <- BS.readFile inputPath
  Right input <- Stream.parse (pInput inputBS) (Stream.fromList [0 .. BS.length inputBS - 1])
  pure (part1 input, part2 input)

part1 :: Input -> Int
part1 input =
  foldPure
    Fold.sum
    ( Unfold.zipWith
        ( \ix op ->
            foldPure
              (decimal `Unfold.foldMany` Unfold.lmap (input.raw,) unfoldSubBS `Fold.unfoldMany` opFold op)
              (Unfold.lmap (,ix) probAt)
              input
        )
        (Unfold.lmap (const 0) Unfold.enumerateFrom)
        (Unfold.lmap (.ops) Array.reader)
    )
    input

part2 :: Input -> Int
part2 input = foldPure (Fold.lmap (part2_single input) Fold.sum) Unfold.enumerateFromTo (0, Array.length input.ops - 1)

part2_single input probIx =
  let
    prevNls :: (Monad m) => Unfold.Unfold m (Array Int) Int
    prevNls = Unfold.consM (const $ pure (-1)) Array.reader

    MkRange{start = Just colStart, end = Just colEnd} =
      foldPure
        (Fold.teeWith MkRange (Fold.lmap (.start) Fold.minimum) (Fold.lmap (.end) Fold.maximum))
        ( Unfold.zipWith
            (\MkRange{start, end} prevNl -> MkRange (start - prevNl - 1) (end - prevNl - 1))
            (Unfold.lmap (,probIx) probAt)
            (Unfold.lmap (.newlines) prevNls)
        )
        input
   in
    foldPure
      ( decimal
          `Unfold.foldMany` Unfold.zipWith
            (\a b -> input.raw `BS.index` (a + b + 1))
            (Unfold.lmap (const input.newlines) prevNls)
            (Unfold.take (Array.length input.newlines) Unfold.repeat)
          `Fold.unfoldMany` opFold (fromJust $ Array.getIndex probIx input.ops)
      )
      Unfold.enumerateFromTo
      (colStart, colEnd)

data Input = MkInput
  { raw :: BS.ByteString
  , grid :: Array (Range Int)
  , newlines :: Array Int
  , ops :: Array Op
  }
  deriving (Show)

pInput :: BS.ByteString -> Parser Int IO Input
pInput str = do
  (newlines, grid) <-
    P.some
      ( Left <$> P.satisfy (\i -> str `BS.index` i == '\n')
          <|> P.dropWhile (\i -> str `BS.index` i == ' ')
            *> P.takeWhile1
              (\i -> isDigit $ str `BS.index` i)
              (Fold.teeWith (\(Just start) (Just end) -> Right $ MkRange start end) Fold.one Fold.latest)
            <* P.dropWhile (\i -> str `BS.index` i == ' ')
      )
      (Fold.partition Array.create Array.create)
  ops <- P.sepBy1 (pOp str) (P.takeWhile1 (\i -> str `BS.index` i == ' ') Fold.drain) Array.create
  pure MkInput{raw = str, grid, ops, newlines}

pOp :: (Monad m) => BS.ByteString -> Parser Int m Op
pOp str = (P.satisfy (\i -> str `BS.index` i == '+') $> Add) <|> (P.satisfy (\i -> str `BS.index` i == '*') $> Mul)

probAt :: (Applicative m) => Unfold.Unfold m (Input, Int) (Range Int)
probAt = Unfold.unfoldr (\(inp, ix) -> (,(inp, ix + Array.length inp.ops)) <$> Array.getIndex ix inp.grid)

unfoldSubBS :: (Applicative m) => Unfold.Unfold m (BS.ByteString, Range Int) Char
unfoldSubBS = Unfold.lmap (\(bs, MkRange{start, end}) -> BS.take (end - start + 1) $ BS.drop start bs) unfoldBS

unfoldBS :: (Applicative m) => Unfold.Unfold m BS.ByteString Char
unfoldBS = Unfold.lmap BS.unpack Unfold.fromList

decimal :: (Monad m) => Fold.Fold m Char Int
decimal = Fold.foldl' (\acc c -> if isDigit c then acc * 10 + (fromEnum c - fromEnum '0') else acc) 0

data Range a = MkRange {start :: a, end :: a}
  deriving stock (Generic, Show, Ord, Eq, Functor)
  deriving anyclass (Array.Unbox)

data Op = Add | Mul
  deriving stock (Show, Generic)
  deriving anyclass (Array.Unbox)

opFold :: (Monad m) => Op -> Fold.Fold m Int Int
opFold Add = Fold.sum
opFold Mul = Fold.foldl' (*) 1

foldPure :: Fold.Fold Identity a b -> Unfold.Unfold Identity s a -> s -> b
foldPure f u s = runIdentity $ Unfold.fold f u s