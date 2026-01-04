module Main (main) where

import Data.ByteString.Char8 qualified as BS
import Streamly.Data.Scanl qualified as Scanl
import Streamly.Internal.Data.Fold qualified as Fold
import Streamly.Internal.Data.Unfold qualified as Unfold
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  input <- BS.readFile inputPath
  Unfold.fold (Fold.lmap parseRotation $ Fold.tee part1 part2) bsLines input

part1 :: (Monad m) => Fold.Fold m Int Int
part1 = Fold.scanl (Scanl.mkScanl (\pos rot -> (pos + rot) `mod` 100) 50) (Fold.filter (== 0) Fold.length)

part2 :: (Monad m) => Fold.Fold m Int Int
part2 = Fold.lmap (\rot -> (abs rot, pure $ signum rot)) $ Fold.unfoldMany Unfold.replicateM part1

parseRotation :: BS.ByteString -> Int
parseRotation (BS.uncons -> Just (dir, BS.readInt -> Just (num, _))) = case dir of
  'L' -> -num
  'R' -> num

bsLines :: (Applicative m) => Unfold.Unfold m BS.ByteString BS.ByteString
bsLines =
  Unfold.Unfold
    ( pure . \case
        (w : ws) -> Unfold.Yield w ws
        [] -> Unfold.Stop
    )
    (pure . BS.lines)