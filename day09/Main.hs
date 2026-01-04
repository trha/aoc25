{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE MultiWayIf #-}

module Main (main) where

import Data.ByteString.Char8 qualified as BS
import Data.Char (isDigit)
import Data.Functor ((<&>))
import Data.Functor.Identity (Identity (..))
import Data.Strict.Wrapper (pattern Strict)
import GHC.Generics (Generic)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Fold qualified as Fold
import Streamly.Internal.Data.Array qualified as Array
import Streamly.Internal.Data.Unfold qualified as Unfold
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  inputBS <- BS.readFile inputPath
  input <- Unfold.fold (Fold.lmap bsReadInt $ oneV2 `Fold.many` Array.create) Unfold.fromList $ BS.splitWith (not . isDigit) inputBS
  pure (part1 input, part2 input)

type Polygon = Array.Array V2

part1 :: Polygon -> Int
part1 vs =
  maximum
    [ (abs (x2 - x1) + 1) * (abs (y2 - y1) + 1)
    | let n = Array.length vs
    , i <- [0 .. n - 1]
    , let MkV2 x1 y1 = vs ! i
    , j <- [i + 1 .. n - 1]
    , let MkV2 x2 y2 = vs ! j
    ]

part2 :: Polygon -> Int
part2 vs =
  maximum
    [ (abs (x2 - x1) + 1) * (abs (y2 - y1) + 1)
    | let n = Array.length vs
    , i <- [0 .. n - 1]
    , let MkV2 x1 y1 = vs ! i
    , j <- [i + 1 .. n - 1]
    , let MkV2 x2 y2 = vs ! j
    , runIdentity $
        Unfold.fold
          ( Fold.teeWith
              (&&)
              -- Center is strictly inside the polygon.
              (pointInsidePolygon $ MkV2 ((x1 + x2) `quot` 2) ((y1 + y2) `quot` 2))
              -- No edge of the polygon intersects the inside of the rectangle.
              ( not <$> Fold.any \case
                  EVertical px py1 py2 -> min x1 x2 < px && px < max x1 x2 && min y1 y2 < py2 && py1 < max y1 y2
                  EHorizontal py px1 px2 -> min y1 y2 < py && py < max y1 y2 && min x1 x2 < px2 && px1 < max x1 x2
              )
          )
          polygonEdges
          vs
    ]

pointInsidePolygon :: (Monad m) => V2 -> Fold.Fold m Edge Bool
pointInsidePolygon (MkV2 x y) = odd <$> Fold.filter hCast Fold.length
  where
    hCast :: Edge -> Bool
    hCast (EVertical ex ey1 ey2) = x < ex && ey1 <= y && y < ey2
    hCast (EHorizontal{}) = False

data Edge = EHorizontal Int Int Int | EVertical Int Int Int deriving (Show)

polygonEdges :: (Monad m) => Unfold.Unfold m Polygon Edge
polygonEdges =
  Unfold.zipWith
    ( \(MkV2 x1 y1) (MkV2 x2 y2) ->
        if
          | y1 == y2 -> EHorizontal y1 (min x1 x2) (max x1 x2)
          | x1 == x2 -> EVertical x1 (min y1 y2) (max y1 y2)
          | otherwise -> error "Non axis-aligned edge"
    )
    Array.reader
    (Unfold.drop 1 $ cycleUnfold Array.reader)

cycleUnfold :: (Functor m) => Unfold.Unfold m a b -> Unfold.Unfold m a b
cycleUnfold (Unfold.Unfold step initial) = Unfold.Unfold step' (fmap (\st -> Strict (st, st)) . initial)
  where
    step' (Strict (st0, st)) =
      step st <&> \case
        Unfold.Yield b st' -> Unfold.Yield b $ Strict (st0, st')
        Unfold.Skip st' -> Unfold.Skip $ Strict (st0, st')
        Unfold.Stop -> Unfold.Skip $ Strict (st0, st0)

infixl 9 !
(!) :: (Array.Unbox a) => Array.Array a -> Int -> a
(!) = flip Array.unsafeGetIndex

data V2 = MkV2 Int Int
  deriving stock (Generic)
  deriving anyclass (Array.Unbox)

oneV2 :: (Monad m) => Fold.Fold m Int V2
oneV2 = (\(Just a) (Just b) -> MkV2 a b) <$> Fold.one <*> Fold.one

bsReadInt :: BS.ByteString -> Int
bsReadInt (BS.readInt -> Just (n, _)) = n