{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Main (main) where

import Data.ByteString.Char8 qualified as BS
import Data.Functor ((<&>))
import Data.Functor.Identity (Identity (runIdentity))
import GHC.Generics (Generic)
import Streamly.Data.Array (Array)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Fold qualified as Fold
import Streamly.Data.Stream qualified as Stream
import Streamly.Internal.Data.Array qualified as Array
import Streamly.Internal.Data.MutArray qualified as MutArray
import Streamly.Internal.Data.Parser as P
import Streamly.Internal.Data.Unfold qualified as Unfold
import Streamly.Internal.Unicode.Parser as P
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  inputBS <- BS.readFile inputPath
  Right input <- Stream.parse pInput $ Stream.fromList $ BS.unpack inputBS
  pure (part1 input, part2 input)

part1 :: Input -> Int
part1 input =
  runIdentity $
    Unfold.fold
      (Fold.filter (\id -> runIdentity $ Unfold.fold (Fold.any (`rangeContains` id)) Array.reader input.ranges) Fold.length)
      Array.reader
      input.ids

part2 :: Input -> Int
part2 input = runIdentity $ Unfold.fold (Fold.lmap rangeLen Fold.sum) (mergeRanges Array.reader) input.ranges

pInput :: P.Parser Char IO Input
pInput = do
  ranges <- P.sepBy1 pRange (P.char '\n') MutArray.create
  _ <- P.string "\n\n"
  ids <- P.sepBy1 P.decimal (P.char '\n') Array.create
  P.fromEffect $ sort ranges
  pure $ MkInput{ranges = Array.unsafeFreeze ranges, ids = ids}

pRange :: (Monad m) => P.Parser Char m Range
pRange = MkRange <$> P.decimal <* P.char '-' <*> P.decimal

data Input = MkInput
  { ranges :: Array Range
  , ids :: Array Int
  }
  deriving (Show)

data Range = MkRange {start :: Int, end :: Int}
  deriving stock (Generic, Show, Ord, Eq)
  deriving anyclass (Array.Unbox)

rangeContains :: Range -> Int -> Bool
rangeContains (MkRange a b) x = a <= x && x <= b

rangeLen :: Range -> Int
rangeLen (MkRange a b) = b - a + 1

mergeRanges :: (Applicative m) => Unfold.Unfold m a Range -> Unfold.Unfold m a Range
mergeRanges (Unfold.Unfold step0 initial0) = Unfold.Unfold step (fmap Initial . initial0)
  where
    step (Initial inner) =
      step0 inner <&> \case
        Unfold.Yield r inner -> Unfold.Skip (Held inner r)
        Unfold.Skip s -> Unfold.Skip (Initial s)
        Unfold.Stop -> Unfold.Stop
    step (Held inner prev) =
      step0 inner <&> \case
        Unfold.Yield r inner ->
          if prev.end < r.start
            then Unfold.Yield prev (Held inner r)
            else Unfold.Skip $ Held inner $ prev{end = max prev.end r.end}
        Unfold.Skip s -> Unfold.Skip (Held s prev)
        Unfold.Stop -> Unfold.Yield prev MergeDone
    step MergeDone = pure Unfold.Stop

data MergeState s
  = Initial s
  | Held s Range
  | MergeDone

sort :: (Ord a, Array.Unbox a) => MutArray.MutArray a -> IO ()
sort xs = do
  let len = MutArray.length xs
  let go i
        | i >= len = pure ()
        | otherwise = do
            x <- MutArray.unsafeGetIndex i xs
            let insert j
                  | j <= 0 = MutArray.putIndex 0 xs x
                  | otherwise = do
                      y <- MutArray.unsafeGetIndex (j - 1) xs
                      if y > x
                        then do
                          MutArray.putIndex j xs y
                          insert (j - 1)
                        else MutArray.putIndex j xs x
            insert i
            go (i + 1)
  go 1