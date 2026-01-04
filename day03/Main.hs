module Main (main) where

import Data.ByteString.Char8 qualified as BS
import Data.Function (fix)
import Data.MemoTrie (memo2)
import Data.Word (Word8)
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  inputBS <- BS.readFile inputPath
  let bankLen = BS.length $ BS.takeWhile (/= '\n') inputBS
      input = MkInput inputBS bankLen
  pure (part1 input, part2 input)

data Input = MkInput
  { banks :: BS.ByteString
  , bankLen :: Int
  }

part1 :: Input -> Int
part1 = sum . map (joltage 2) . banks

part2 :: Input -> Int
part2 = sum . map (joltage 12) . banks

joltage :: Int -> BS.ByteString -> Int
joltage m bank = fix (memo2 . go) (BS.length bank) m
  where
    go :: (Int -> Int -> Int) -> Int -> Int -> Int
    go _ 0 !_ = 0
    go _ _ 0 = 0
    go recur i m = max (recur (i - 1) (m - 1) * 10 + fromEnum (parseDigit $ bank `BS.index` (i - 1))) (recur (i - 1) m)

banks :: Input -> [BS.ByteString]
banks input = [bankAt input i | i <- [0 .. bankCount input - 1]]

bankAt :: Input -> Int -> BS.ByteString
bankAt (MkInput banks bankLen) i = BS.take bankLen $ BS.drop (i * (bankLen + 1)) banks

bankCount :: Input -> Int
bankCount (MkInput banks bankLen) = (BS.length banks + 1) `quot` (bankLen + 1)

parseDigit :: Char -> Word8
parseDigit c = fromIntegral $ fromEnum c - fromEnum '0'