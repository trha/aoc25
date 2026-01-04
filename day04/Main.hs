module Main (main) where

import Control.Monad (guard)
import Data.ByteString.Char8 qualified as BS
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Tuple (swap)
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  inputBS <- BS.readFile inputPath
  let cy = BS.length $ BS.takeWhile (/= '\n') inputBS
      grid = IntSet.fromList do
        (ix, cell) <- zip [0 ..] (BS.unpack $ BS.filter (/= '\n') inputBS)
        guard $ cell == '@'
        pure ix
      input = MkInput{grid, cy, cx = (BS.length inputBS + 1) `quot` (cy + 1)}
  pure (part1 input, part2 input)

data Input = MkInput
  { grid :: IntSet
  , cx :: Int
  , cy :: Int
  }

part1 :: Input -> Int
part1 input = length do
  ix <- IntSet.toList input.grid
  guard $ isAccessible input ix

part2 = go 0
  where
    go !acc input
      | diff == 0 = acc
      | otherwise = go (acc + diff) input'
      where
        input' = deleteAccessibles input
        diff = IntSet.size input.grid - IntSet.size input'.grid

deleteAccessibles :: Input -> Input
deleteAccessibles input =
  input
    { grid =
        IntSet.filter
          ( not . isAccessible input
          )
          input.grid
    }

isAccessible :: Input -> Int -> Bool
isAccessible input ix = length (filter (`IntSet.member` input.grid) (adjs (input.cx, input.cy) ix)) < 4

toXY :: Int -> Int -> (Int, Int)
toXY cy ix = swap $ ix `quotRem` cy

fromXY :: Int -> (Int, Int) -> Int
fromXY cy (x, y) = y * cy + x

adjs :: (Int, Int) -> Int -> [Int]
adjs (cx, cy) ix = do
  let (x, y) = toXY cy ix
  dx <- [-1 .. 1]
  dy <- [-1 .. 1]
  guard $ (dx /= 0 || dy /= 0)
  let dx' = x + dx
      dy' = y + dy
  guard $ 0 <= dx' && dx' < cx && 0 <= dy' && dy' < cy
  pure $ fromXY cy (x + dx, y + dy)
