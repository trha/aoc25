{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Main (main) where

import Control.Monad (unless, when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.State.Strict (MonadTrans (lift), StateT (..), execStateT, gets, modify')
import Data.Bits (Bits (..))
import Data.ByteString.Char8 qualified as BS
import Data.Data (Proxy (Proxy))
import Data.Foldable (forM_)
import Data.Functor ((<&>))
import Data.Functor.Identity (Identity (..))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.String (IsString (fromString))
import Data.Word (Word16, Word8)
import GHC.Generics (Generic)
import Streamly.Data.Array qualified as Array
import Streamly.Data.Stream qualified as Stream
import Streamly.Internal.Data.Array qualified as Array
import Streamly.Internal.Data.Fold qualified as Fold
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
  { devs :: Array.Array DevName
  , edges :: Array.Array DevIx
  , edgeStarts :: Array.Array DevIx
  , edgeEnds :: Array.Array Word16
  }
  deriving (Show)

type DevIx = Word16

part1 :: Input -> IO Int
part1 inp = do
  (Just you, Just out) <- Unfold.fold (Fold.tee (Fold.findIndex (== "you")) (Fold.findIndex (== "out"))) Array.reader inp.devs
  topo <- topoSort (Array.length inp.devs) (Unfold.lmap (adjs inp) Array.reader)
  dp <- Unfold.fold (MutArray.createOf $ Array.length inp.devs) Unfold.repeat (0 :: Int)
  countPaths (Unfold.lmap (adjs inp) Array.reader) topo dp (fromIntegral you)
  Just res <- MutArray.getIndex out dp
  pure res

part2 :: Input -> IO Int
part2 inp = do
  (Just svr, Just dac, Just fft, Just out) <-
    Unfold.fold
      ( Fold.unTee do
          a <- Fold.Tee $ Fold.findIndex (== "svr")
          b <- Fold.Tee $ Fold.findIndex (== "dac")
          c <- Fold.Tee $ Fold.findIndex (== "fft")
          d <- Fold.Tee $ Fold.findIndex (== "out")
          pure (a, b, c, d)
      )
      Array.reader
      inp.devs
  dp <- Unfold.fold (MutArray.createOf $ Array.length inp.devs) Unfold.repeat (0 :: Int)
  topo <- topoSort (Array.length inp.devs) (Unfold.lmap (adjs inp) Array.reader)

  countPaths (Unfold.lmap (adjs inp) Array.reader) topo dp (fromIntegral svr)
  Just c'svr'dac <- MutArray.getIndex dac dp
  Just c'svr'fft <- MutArray.getIndex fft dp

  forM_ [0 .. Array.length inp.devs - 1] \i -> MutArray.putIndex i dp 0
  countPaths (Unfold.lmap (adjs inp) Array.reader) topo dp (fromIntegral dac)
  Just c'dac'fft <- MutArray.getIndex fft dp
  Just c'dac'out <- MutArray.getIndex out dp

  forM_ [0 .. Array.length inp.devs - 1] \i -> MutArray.putIndex i dp 0
  countPaths (Unfold.lmap (adjs inp) Array.reader) topo dp (fromIntegral fft)
  Just c'fft'out <- MutArray.getIndex out dp
  Just c'fft'dac <- MutArray.getIndex dac dp

  pure $ c'svr'dac * c'dac'fft * c'fft'out + c'svr'fft * c'fft'dac * c'dac'out

countPaths
  :: (MonadIO m, MonadFail m, Array.Unbox a, Integral a)
  => Unfold.Unfold m a a
  -- ^ Adjacency list
  -> Array.Array a
  -- ^ Topological order
  -> MutArray.MutArray Int
  -- ^ DP array
  -> a
  -- ^ Start node
  -> m ()
countPaths adjs topo dp start = do
  MutArray.putIndex (fromIntegral start) dp 1
  (\f -> Unfold.fold (Fold.drainMapM f) Array.reader topo) \u -> do
    Just countU <- MutArray.getIndex (fromIntegral u) dp
    Unfold.fold (Fold.drainMapM \v -> MutArray.modifyIndex (fromIntegral v) dp \countV -> (countV + countU, ())) adjs u

data TopoSortItem a = MkTopoSortItem
  { node :: a
  , seenChildren :: Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (Array.Unbox)

data TopoSortState a = MkTopoSortState
  { out :: MutArray.MutArray a
  , todo :: MutArray.MutArray (TopoSortItem a)
  }

topoSort
  :: forall a m
   . (Array.Unbox a, Integral a, MonadIO m, MonadFail m)
  => Int
  -- ^ Number of nodes
  -> Unfold.Unfold m a a
  -- ^ Adjacency list
  -> m (Array.Array a)
topoSort n adjs = do
  seen <- newBitMutArray n
  let
    dfs :: StateT (TopoSortState a) m ()
    dfs =
      gets (.todo) >>= arrPop >>= \case
        Nothing -> pure ()
        Just (MkTopoSortItem u seenChildrenU, todo) -> do
          modify' \s -> s{todo}
          when seenChildrenU $ gets (.out) >>= flip MutArray.snoc u >>= \out -> modify' \s -> s{out}
          bitMutArrayGet seen (fromIntegral u) >>= flip unless do
            bitMutArraySet seen (fromIntegral u)
            gets (.todo) >>= flip MutArray.snoc (MkTopoSortItem u True) >>= \todo -> modify' \s -> s{todo}
            Unfold.fold (Fold.drainMapM \v -> gets (.todo) >>= flip MutArray.snoc (MkTopoSortItem v False) >>= \todo -> modify' \s -> s{todo}) (hoistUnfold lift adjs) u
          dfs
  final <-
    execStateT
      ( forM_ [0 .. n - 1] \i -> do
          bitMutArrayGet seen i >>= flip unless do
            gets (.todo) >>= flip MutArray.snoc (MkTopoSortItem (fromIntegral i) False) >>= \todo -> modify' \s -> s{todo}
            dfs
      )
      =<< MkTopoSortState <$> MutArray.emptyOf n <*> MutArray.emptyOf n
  arrReverse final.out
  pure $ Array.unsafeFreeze final.out

adjs :: Input -> DevIx -> Array.Array DevIx
adjs inp devIx = case Unfold.fold (Fold.findIndex (== devIx)) Array.reader inp.edgeStarts of
  Identity Nothing -> adjEmpty
  Identity (Just i) ->
    let
      start = if i == 0 then 0 else inp.edgeEnds ! (i - 1)
      end =
        if i >= Array.length inp.edgeEnds
          then Array.length inp.edges
          else fromIntegral $ inp.edgeEnds ! i
     in
      Array.unsafeSliceOffLen (fromIntegral start) (end - fromIntegral start) inp.edges

adjEmpty :: Array.Array DevIx
adjEmpty = Array.empty

(!) :: (Array.Unbox a) => Array.Array a -> Int -> a
a ! i = let Just x = Array.getIndex i a in x

pInput :: P.Parser Char IO Input
pInput = do
  devRef <- liftIO $ newIORef =<< MutArray.emptyOf 1024
  edges <- liftIO $ newIORef =<< MutArray.emptyOf 1024
  edgeStarts <- liftIO $ newIORef =<< MutArray.emptyOf 1024
  edgeEnds <- liftIO $ newIORef =<< MutArray.emptyOf 1024
  P.deintercalate
    ( do
        start <- pDevNameInterned devRef
        pPush edgeStarts start
        _ <- P.string ": "
        P.sepBy
          ( do
              end <- pDevNameInterned devRef
              pPush edges end
          )
          (P.char ' ')
          Fold.drain
    )
    ( do
        _ <- P.char '\n'
        n <- liftIO $ readIORef edges <&> MutArray.length
        pPush edgeEnds (fromIntegral n)
    )
    Fold.drain
  devs <- liftIO $ readIORef devRef <&> Array.unsafeFreeze
  edges <- liftIO $ readIORef edges <&> Array.unsafeFreeze
  edgeStarts <- liftIO $ readIORef edgeStarts <&> Array.unsafeFreeze
  edgeEnds <- liftIO $ readIORef edgeEnds <&> Array.unsafeFreeze
  pure MkInput{devs, edges, edgeStarts, edgeEnds}

pDevNameInterned :: IORef (MutArray.MutArray DevName) -> P.Parser Char IO Word16
pDevNameInterned ref = do
  devName <- pDevName
  i <-
    liftIO $
      (Unfold.fold (Fold.findIndex (== devName)) MutArray.reader =<< readIORef ref) >>= \case
        Just i -> pure i
        Nothing -> do
          i <- MutArray.length <$> readIORef ref
          readIORef ref >>= flip MutArray.snoc devName >>= writeIORef ref
          pure i

  pure $ fromIntegral i

pDevName :: (Monad m) => P.Parser Char m DevName
pDevName = MkDevName <$> pLower <*> pLower <*> pLower

pLower :: (Monad m) => P.Parser Char m Word8
pLower = fromIntegral . fromEnum <$> P.asciiLower

pPush :: (Array.Unbox a) => IORef (MutArray.MutArray a) -> a -> P.Parser Char IO ()
pPush arrRef a = P.fromEffect do
  arr <- readIORef arrRef
  arr <- MutArray.snoc arr a
  writeIORef arrRef arr

data DevName = MkDevName Word8 Word8 Word8
  deriving stock (Generic, Eq)
  deriving anyclass (Array.Unbox)

instance Show DevName where
  show (MkDevName a b c) = [toEnum (fromIntegral a), toEnum (fromIntegral b), toEnum (fromIntegral c)]

instance IsString DevName where
  fromString [a, b, c] = MkDevName (fromIntegral $ fromEnum a) (fromIntegral $ fromEnum b) (fromIntegral $ fromEnum c)
  fromString _ = error "Invalid DevName string"

hoistUnfold :: (forall x. m x -> n x) -> Unfold.Unfold m a b -> Unfold.Unfold n a b
hoistUnfold nat (Unfold.Unfold step0 inject0) = Unfold.Unfold (nat . step0) (nat . inject0)

arrPop :: forall a m. (Array.Unbox a, MonadIO m) => MutArray.MutArray a -> m (Maybe (a, MutArray.MutArray a))
arrPop arr = do
  if MutArray.length arr == 0
    then pure Nothing
    else do
      v <- MutArray.unsafeGetIndex (MutArray.length arr - 1) arr
      let arr' = arr{MutArray.arrEnd = arr.arrEnd - Array.sizeOf (Proxy :: Proxy a)}
      pure $ Just (v, arr')

arrReverse :: (Array.Unbox a, MonadIO m) => MutArray.MutArray a -> m ()
arrReverse arr = do
  let len = MutArray.length arr
  forM_ [0 .. (len `quot` 2) - 1] \i -> do
    MutArray.swapIndices i (len - 1 - i) arr

newtype BitMutArray = MkBitMutArray (MutArray.MutArray Word8)

newBitMutArray :: (MonadIO m) => Int -> m BitMutArray
newBitMutArray n = MkBitMutArray <$> Unfold.fold (MutArray.createOf $ n `quot` 8 + 1) Unfold.repeat (0 :: Word8)

bitMutArraySet :: (MonadIO m) => BitMutArray -> Int -> m ()
bitMutArraySet (MkBitMutArray arr) i = do
  let (byteIx, bitIx) = i `quotRem` 8
  MutArray.modifyIndex byteIx arr \byte -> (setBit byte bitIx, ())

bitMutArrayGet :: (MonadIO m, MonadFail m) => BitMutArray -> Int -> m Bool
bitMutArrayGet (MkBitMutArray arr) i = do
  let (byteIx, bitIx) = i `quotRem` 8
  Just byte <- MutArray.getIndex byteIx arr
  pure $ testBit byte bitIx
