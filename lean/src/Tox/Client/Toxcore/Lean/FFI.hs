{-# LANGUAGE StrictData #-}
-- | FFI bindings for the versioned single-step lean-toxcore engine C interface
-- (see @tox_engine.h@).
--
-- The engine does no I/O on its own. Each call that runs the engine takes a
-- monotonic timestamp in microseconds, a Unix timestamp in whole seconds, and
-- 32 fresh random bytes.
module Tox.Client.Toxcore.Lean.FFI
  ( Engine
  , Now
  , UnixTime
  , Seed
  , StepError (..)
  , initRuntime
  , version
  , start
  , step
  , withStep
  , stop
  , newSeed
  ) where

import           Control.Exception        (bracket, finally)
import           Control.Monad            (when)
import qualified Data.ByteString          as BS
import qualified Data.ByteString.Internal as BS (create)
import qualified Data.ByteString.Unsafe   as BS
import           Data.Word                (Word32, Word64, Word8)
import           Foreign.C.Types          (CBool (..), CInt (..), CSize (..))
import           Foreign.Marshal.Alloc    (alloca)
import           Foreign.Ptr              (Ptr, castPtr, nullPtr)
import           Foreign.Storable         (peek)

data EngineStruct
type Engine = Ptr EngineStruct

-- | Monotonic timestamp in microseconds.
type Now = Word64

-- | Wall-clock Unix timestamp in whole seconds.
type UnixTime = Word64

-- | 32 fresh random bytes for one engine call.
type Seed = BS.ByteString

-- | Failure status returned by @tox_engine_step@.
data StepError
  = BadInput
    -- ^ Invalid arguments or malformed input; engine state is unchanged.
  | OutOfMemory
    -- ^ Reply allocation failed after the engine state already advanced.
  deriving (Eq, Show)

type Buffer = Ptr Word8

foreign import ccall safe "tox_engine_init" c_init :: IO CBool
foreign import ccall unsafe "tox_engine_free" c_free :: Buffer -> IO ()
foreign import ccall unsafe "tox_engine_version" c_version :: IO Word32
foreign import ccall safe "tox_engine_start" c_start
  :: Buffer -> CSize -> Now -> UnixTime -> Buffer -> CSize -> Ptr Buffer -> Ptr CSize -> IO Engine
foreign import ccall unsafe "tox_engine_step" c_step
  :: Engine -> Now -> UnixTime -> Buffer -> CSize -> Buffer -> CSize -> Ptr Buffer -> Ptr CSize -> IO CInt
foreign import ccall safe "tox_engine_stop" c_stop
  :: Engine -> Now -> UnixTime -> Buffer -> CSize -> Ptr CSize -> IO Buffer

foreign import ccall unsafe "randombytes_buf" c_random :: Buffer -> CSize -> IO ()

newSeed :: IO Seed
newSeed = BS.create 32 (`c_random` 32)

-- | Pass a pinned byte buffer for the duration of a C call. 'BS.ByteString'
-- backing memory is pinned and kept alive across safe foreign calls.
withBytes :: BS.ByteString -> (Buffer -> CSize -> IO a) -> IO a
withBytes b f = BS.unsafeUseAsCStringLen b $ \(p, n) -> f (castPtr p) (fromIntegral n)

-- | Copy a buffer returned by the engine and free the original.
copyAndFree :: Buffer -> CSize -> IO (Maybe BS.ByteString)
copyAndFree p n
  | p == nullPtr = pure Nothing
  | otherwise = Just <$> (BS.packCStringLen (castPtr p, fromIntegral n) `finally` c_free p)

taken :: (Ptr CSize -> IO Buffer) -> IO (Maybe BS.ByteString)
taken f = alloca $ \sizePtr -> do
  p <- f sizePtr
  n <- peek sizePtr
  copyAndFree p n

-- | Initialise the Lean runtime. Safe to call more than once.
initRuntime :: IO Bool
initRuntime = (/= 0) <$> c_init

-- | Return the protocol version of the linked engine library.
version :: IO Word32
version = c_version

-- | Start an engine from a MessagePack-encoded options array. Returns the
-- handle and the encoded startup reply, or 'Nothing' on failure.
start :: BS.ByteString -> Now -> UnixTime -> Seed -> IO (Maybe (Engine, BS.ByteString))
start options now unix seed =
  withBytes options $ \o on ->
  withBytes seed $ \s sn ->
  alloca $ \outPtr ->
  alloca $ \sizePtr -> do
    e <- c_start o on now unix s sn outPtr sizePtr
    p <- peek outPtr
    n <- peek sizePtr
    reply <- copyAndFree p n
    case (e /= nullPtr, reply) of
      (True, Just bytes) -> pure (Just (e, bytes))
      (True, Nothing)    -> Nothing <$ stop e 0 0 BS.empty
      (False, _)         -> pure Nothing

withStepPtr :: Engine -> Now -> UnixTime -> Seed -> BS.ByteString
            -> (Buffer -> CSize -> IO a) -> IO (Either StepError a)
withStepPtr e now unix seed input use =
  withBytes seed $ \s sn ->
  withBytes input $ \i il ->
  alloca $ \outPtr ->
  alloca $ \sizePtr ->
    bracket
      (do
        status <- c_step e now unix s sn i il outPtr sizePtr
        p <- peek outPtr
        n <- peek sizePtr
        pure (status, p, n))
      (\(_, p, _) -> when (p /= nullPtr) (c_free p))
      (\(status, p, n) -> case status of
        0 | p /= nullPtr -> Right <$> use p n
        2                -> pure (Left OutOfMemory)
        _                -> pure (Left BadInput))

-- | Run one step with a MessagePack-encoded input array, copying the reply
-- before the engine zeroes and frees the C buffer.
step :: Engine -> Now -> UnixTime -> Seed -> BS.ByteString -> IO (Either StepError BS.ByteString)
step e now unix seed input =
  withStepPtr e now unix seed input $ \p n ->
    BS.packCStringLen (castPtr p, fromIntegral n)

-- | Run one step and pass a borrowed view of the C reply buffer without copying
-- it into a Haskell 'BS.ByteString'. The buffer is zeroed and freed when the
-- callback returns, so the callback must copy and force any value it keeps.
withStep :: Engine -> Now -> UnixTime -> Seed -> BS.ByteString
         -> (BS.ByteString -> IO a) -> IO (Either StepError a)
withStep e now unix seed input use =
  withStepPtr e now unix seed input $ \p n ->
    BS.unsafePackCStringLen (castPtr p, fromIntegral n) >>= use

-- | Stop and free an engine, returning the MessagePack-encoded shutdown
-- outputs. Passing an empty seed frees the engine without running shutdown.
stop :: Engine -> Now -> UnixTime -> Seed -> IO (Maybe BS.ByteString)
stop e now unix seed =
  withBytes seed $ \s sn ->
  taken (c_stop e now unix s sn)
