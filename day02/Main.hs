{-# LANGUAGE MultiWayIf #-}

module Main (main) where

import Data.ByteString.Char8 qualified as BS
import Streamly.Internal.Data.Fold qualified as Fold
import Streamly.Internal.Data.Unfold qualified as Unfold
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  input <- BS.readFile inputPath
  Unfold.fold (Fold.lmap parseRange $ Fold.tee part1 part2) (bsSplit ',') input

part1 :: (Monad m) => Fold.Fold m (Int, Int) Int
part1 = Fold.lmap (uncurry part1_sumInvalids) Fold.sum

part1_sumInvalids :: Int -> Int -> Int
part1_sumInvalids lo hi = sum do
  let d_lo = (countDigits lo `quotCeil` 2) * 2
      d_hi = (countDigits hi `quot` 2) * 2
  dn <- [d_lo, d_lo + 2 .. d_hi]
  pure $ sumInvalids_NDigits (dn `quot` 2) dn lo hi

part2 :: (Monad m) => Fold.Fold m (Int, Int) Int
part2 = Fold.lmap (uncurry part2_sumInvalids) Fold.sum

part2_sumInvalids :: Int -> Int -> Int
part2_sumInvalids lo hi = sum do
  dn <- [max 2 $ countDigits lo .. countDigits hi]
  Unfold.fold
    ( Fold.teeWith
        ( \nFactors s ->
            s
              - if nFactors > 1 then sumInvalids_NDigits 1 dn lo hi else 0
        )
        Fold.length
        (Fold.lmap (\dr -> sumInvalids_NDigits (dn `quot` dr) dn lo hi) Fold.sum)
    )
    factors
    dn

factors :: (Applicative m) => Unfold.Unfold m Int Int
factors =
  Unfold.Unfold
    ( \(i, n) ->
        pure
          if
            | (q, 0) <- n `quotRem` i -> Unfold.Yield i (i + 1, elim i q)
            | i >= n -> Unfold.Stop
            | otherwise -> Unfold.Skip (i + 1, n)
    )
    (\n -> pure (2, n))
  where
    elim :: Int -> Int -> Int
    elim i n
      | (q, 0) <- n `quotRem` i = elim i q
      | otherwise = n

sumInvalids_NDigits :: Int -> Int -> Int -> Int -> Int
sumInvalids_NDigits dr dn lo hi =
  let r_lo = max (10 ^ (dr - 1)) $ lo * (10 ^ dr - 1) `quotCeil` (10 ^ dn - 1)
      r_hi = min (10 ^ dr - 1) $ hi * (10 ^ dr - 1) `quot` (10 ^ dn - 1)
   in sum_a_b r_lo r_hi * (10 ^ dn - 1) `quot` (10 ^ dr - 1)

infixl 7 `quotCeil`
quotCeil :: Int -> Int -> Int
quotCeil x y = (x + y - 1) `quot` y

countDigits :: Int -> Int
countDigits = go 0
  where
    go !n 0 = n
    go n x = go (n + 1) (x `quot` 10)

sum_a_b :: Int -> Int -> Int
sum_a_b a b = (a + b) * (b - a + 1) `quot` 2

bsSplit :: (Applicative m) => Char -> Unfold.Unfold m BS.ByteString BS.ByteString
bsSplit sep =
  Unfold.Unfold
    ( pure . \case
        (w : ws) -> Unfold.Yield w ws
        [] -> Unfold.Stop
    )
    (pure . BS.split sep)

parseRange :: BS.ByteString -> (Int, Int)
parseRange (BS.break (== '-') -> (parseInt -> lo, parseInt . BS.drop 1 -> hi)) = (lo, hi)

parseInt :: BS.ByteString -> Int
parseInt (BS.readInt -> Just (n, _)) = n