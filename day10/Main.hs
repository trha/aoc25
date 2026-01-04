{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import Control.Applicative ((<|>))
import Control.Monad (void, when)
import Control.Monad.State.Strict (StateT, evalStateT, get, gets, put)
import Control.Monad.Trans (MonadIO)
import Data.Bits (Bits (..))
import Data.ByteString.Char8 qualified as BS
import Data.Foldable (forM_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Map qualified as Map
import Data.Proxy (Proxy (Proxy))
import Data.SBV (Metric (msMinimize), OptimizeResult, OrdSymbolic ((.<=)), (.&&))
import Data.SBV.Dynamic (CVal (CInteger), cvVal)
import Data.SBV.Trans (EqSymbolic ((.==)), Modelable (getModelDictionary), OptimizeResult (LexicographicResult), OptimizeStyle (Lexicographic), OrdSymbolic ((.>=)), SymVal (literal, mkFreeVars), Symbolic, constrain, optimizeWith, z3)
import Data.Strict.Wrapper (pattern Strict)
import Data.Word (Word16)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Fold qualified as Fold
import Streamly.Data.Stream qualified as Stream
import Streamly.Internal.Data.Array qualified as Array
import Streamly.Internal.Data.MutArray qualified as MutArray
import Streamly.Internal.Data.Parser qualified as P
import Streamly.Internal.Data.Unfold qualified as Unfold
import Streamly.Internal.Unicode.Parser qualified as P
import System.Environment (getArgs)

main :: IO (Int, Int)
main = do
  (inputPath : _) <- getArgs
  inputBS <- BS.readFile inputPath
  Right input <- Stream.parse pInput (Stream.fromList $ BS.unpack inputBS)
  (,) <$> part1 input <*> part2 input

data Input = MkInput
  { targets :: Array.Array Word16
  , joltages :: Array.Array Word16
  , joltageEnds :: Array.Array Int
  , buttons :: Array.Array Word16
  , buttonEnds :: Array.Array Int
  }
  deriving (Show)

data Machine = MkMachine
  { joltages :: Array.Array Word16
  , buttons :: Array.Array Word16
  , target :: Word16
  }
  deriving (Show)

part1 :: Input -> IO Int
part1 = Unfold.fold (Fold.lmapM part1_solve Fold.sum) machines

part1_solve :: Machine -> IO Int
part1_solve machine = do
  dp <- Unfold.fold (MutArray.createOf 1024) Unfold.fromList (0 : repeat maxBound)
  let
    fill :: Int -> StateT (MutArray.MutArray Word16) IO ()
    fill n = do
      len0 <- gets MutArray.length
      forM_ [0 .. len0 - 1] \i -> do
        (\f -> Unfold.fold (Fold.drainMapM f) Array.reader machine.buttons) \btn -> do
          prev <- MutArray.unsafeGetIndex i =<< get
          let curr = prev `xor` btn
          changed <- MutArray.modifyIndex (fromIntegral curr) dp (\c -> if c == maxBound then (n, True) else (c, False))
          when changed do
            Just todo <- flip MutArray.snocMay curr =<< get
            put todo
      Just t <- MutArray.getIndex (fromIntegral machine.target) dp
      len1 <- gets MutArray.length
      when (t == maxBound && len1 > len0) do
        get >>= shiftBack len0 >>= put
        fill (n + 1)
  evalStateT (fill 1) =<< do
    Just todo <- flip MutArray.snocMay 0 =<< MutArray.emptyOf 1024
    pure todo
  Just t <- MutArray.getIndex (fromIntegral machine.target) dp
  pure t

shiftBack :: forall a m. (Array.Unbox a, MonadIO m) => Int -> MutArray.MutArray a -> m (MutArray.MutArray a)
shiftBack n arr = do
  let len = MutArray.length arr
  forM_ [0 .. len - n - 1] \i -> do
    v <- MutArray.unsafeGetIndex (i + n) arr
    MutArray.putIndex i arr v
  pure arr{MutArray.arrEnd = arr.arrEnd - n * Array.sizeOf (Proxy :: Proxy a)}

part2 :: Input -> IO Int
part2 = Unfold.fold (Fold.lmapM (fmap extractGoal . part2_solve) Fold.sum) machines

part2_solve :: Machine -> IO OptimizeResult
part2_solve machine = optimizeWith z3 Lexicographic do
  btnVars <- mkFreeVars @_ @Symbolic (Array.length machine.buttons)
  Just maxJoltage <- Unfold.fold Fold.maximum Array.reader machine.joltages
  forM_ btnVars \var -> constrain $ var .>= 0 .&& var .<= fromIntegral maxJoltage
  forM_ [0 .. Array.length machine.joltages - 1] \r -> do
    s <-
      Unfold.fold
        (Fold.catMaybes Fold.sum)
        (Unfold.zipWith (\btn var -> if testBit btn r then Just var else Nothing) (Unfold.supply machine.buttons Array.reader) (Unfold.supply btnVars Unfold.fromList))
        ()
    constrain $ s .== literal (fromIntegral @_ @Int32 $ machine.joltages ! r)
  btnSum <- Unfold.fold Fold.sum Unfold.fromList btnVars
  msMinimize "goal" btnSum

extractGoal :: OptimizeResult -> Int
extractGoal (LexicographicResult res) = case (getModelDictionary res Map.! "goal").cvVal of
  CInteger n -> fromIntegral n

machines :: (Monad m) => Unfold.Unfold m Input Machine
machines = Unfold.zipWith mkMachine Unfold.repeat (Unfold.lmap (\inp -> (0, Array.length inp.buttonEnds)) Unfold.enumerateFromTo)
  where
    mkMachine :: Input -> Int -> Machine
    mkMachine inp ix =
      let
        j0 = if ix == 0 then 0 else inp.joltageEnds ! (ix - 1)
        j1 = if ix == Array.length inp.joltageEnds then Array.length inp.joltages else inp.joltageEnds ! ix
        b0 = if ix == 0 then 0 else inp.buttonEnds ! (ix - 1)
        b1 = if ix == Array.length inp.buttonEnds then Array.length inp.buttons else inp.buttonEnds ! ix
       in
        MkMachine
          { joltages = Array.unsafeSliceOffLen j0 (j1 - j0) inp.joltages
          , buttons = Array.unsafeSliceOffLen b0 (b1 - b0) inp.buttons
          , target = inp.targets ! ix
          }

(!) :: (Array.Unbox a) => Array.Array a -> Int -> a
a ! i = let Just x = Array.getIndex i a in x

pInput :: P.Parser Char IO Input
pInput = do
  targets <- P.fromEffect $ MutArray.emptyOf 64 >>= newIORef
  joltages <- P.fromEffect $ MutArray.emptyOf 64 >>= newIORef
  buttons <- P.fromEffect $ MutArray.emptyOf 64 >>= newIORef
  joltageEnds <- P.fromEffect $ MutArray.emptyOf 64 >>= newIORef
  buttonEnds <- P.fromEffect $ MutArray.emptyOf 64 >>= newIORef
  P.many
    ( (pTarget >>= pPush targets)
        <|> (pButton >>= pPush buttons)
        <|> (P.fromEffect (readIORef joltages) >>= \j -> pJoltages (MutArray.append2 j) >>= P.fromEffect . writeIORef joltages)
        <|> void (P.char ' ')
        <|> ( P.char '\n' *> do
                P.fromEffect (readIORef buttons) >>= pPush buttonEnds . MutArray.length
                P.fromEffect (readIORef joltages) >>= pPush joltageEnds . MutArray.length
            )
    )
    Fold.drain
  P.eof
  targets <- pFreeze targets
  joltages <- pFreeze joltages
  buttons <- pFreeze buttons
  joltageEnds <- pFreeze joltageEnds
  buttonEnds <- pFreeze buttonEnds
  pure MkInput{targets, joltages, joltageEnds, buttons, buttonEnds}

pPush :: (Array.Unbox a) => IORef (MutArray.MutArray a) -> a -> P.Parser Char IO ()
pPush arrRef a = P.fromEffect do
  arr <- readIORef arrRef
  arr <- MutArray.snoc arr a
  writeIORef arrRef arr

pFreeze :: IORef (MutArray.MutArray a) -> P.Parser Char IO (Array.Array a)
pFreeze arrRef = P.fromEffect $ Array.unsafeFreeze <$> readIORef arrRef

pJoltages :: (Monad m) => Fold.Fold m Word16 a -> P.Parser Char m a
pJoltages f = P.char '{' *> P.sepBy1 P.decimal (P.char ',') f <* P.char '}'

pTarget :: (Monad m) => P.Parser Char m Word16
pTarget =
  P.char '['
    *> P.takeWhile
      (/= ']')
      ((\(Strict (_, n)) -> n) <$> Fold.foldl' (\(Strict (i, n)) c -> Strict (i + 1, if c == '#' then n .|. bit i else n)) (Strict (0, 0)))
    <* P.char ']'

pButton :: (Monad m) => P.Parser Char m Word16
pButton = P.char '(' *> P.sepBy P.decimal (P.char ',') (Fold.foldl' setBit 0) <* P.char ')'
