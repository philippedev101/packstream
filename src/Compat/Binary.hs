-- | Compat layer for serialization
--
-- Wraps @persist@ library
module Compat.Binary
    ( Persist(put, get)

    , runPut', runPut, runPutLazy, Put, PutM
    , runGet', runGet, Get

    , getWord64be, putWord64be
    , getWord32be, putWord32be
    , getWord16be, putWord16be
    , getWord8   , putWord8

    , getInt64be, putInt64be
    , getInt32be, putInt32be
    , getInt16be, putInt16be
    , getInt8   , putInt8

    , getFloat64be, putFloat64be

    , getByteString, putByteString
    ) where

import           Compat.Prelude

import qualified Data.ByteString      as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Kind            (Type)
import qualified Data.Text            as T

import           Data.Persist         (Persist(put, get), Get)
import qualified Data.Persist         as P
import           GHC.Float            (castDoubleToWord64, castWord64ToDouble)

type Put :: Type
type Put = P.Put ()

type PutM :: Type -> Type
type PutM = P.Put

runPut :: Put -> BS.ByteString
runPut = P.runPut

runPut' :: Put -> BS.ByteString
runPut' = P.runPut

runPutLazy :: Put -> BL.ByteString
runPutLazy = P.runPutLazy

runGet' :: BS.ByteString -> Get a -> Either T.Text a
runGet' bs g = case P.runGet g bs of
  Left e  -> Left (T.pack e)
  Right x -> Right x

runGet :: BL.ByteString -> Get a -> Either T.Text a
runGet bs g = runGet' (BL.toStrict bs) g

{-# INLINE getWord8 #-}
getWord8 :: Get Word8
getWord8 = P.get

{-# INLINE putWord8 #-}
putWord8 :: Word8 -> Put
putWord8 = P.put

{-# INLINE getWord16be #-}
getWord16be :: Get Word16
getWord16be = P.getBE

{-# INLINE putWord16be #-}
putWord16be :: Word16 -> Put
putWord16be = P.putBE

{-# INLINE getWord32be #-}
getWord32be :: Get Word32
getWord32be = P.getBE

{-# INLINE putWord32be #-}
putWord32be :: Word32 -> Put
putWord32be = P.putBE

{-# INLINE getWord64be #-}
getWord64be :: Get Word64
getWord64be = P.getBE

{-# INLINE putWord64be #-}
putWord64be :: Word64 -> Put
putWord64be = P.putBE

{-# INLINE getInt8 #-}
getInt8 :: Get Int8
getInt8 = intCastIso <$> P.get @Word8

{-# INLINE getInt16be #-}
getInt16be :: Get Int16
getInt16be = intCastIso <$> P.getBE @Word16

{-# INLINE getInt32be #-}
getInt32be :: Get Int32
getInt32be = intCastIso <$> P.getBE @Word32

{-# INLINE getInt64be #-}
getInt64be :: Get Int64
getInt64be = intCastIso <$> P.getBE @Word64

{-# INLINE putInt8 #-}
putInt8 :: Int8 -> Put
putInt8 x = P.put (intCastIso x :: Word8)

{-# INLINE putInt16be #-}
putInt16be :: Int16 -> Put
putInt16be x = P.putBE (intCastIso x :: Word16)

{-# INLINE putInt32be #-}
putInt32be :: Int32 -> Put
putInt32be x = P.putBE (intCastIso x :: Word32)

{-# INLINE putInt64be #-}
putInt64be :: Int64 -> Put
putInt64be x = P.putBE (intCastIso x :: Word64)

{-# INLINE putFloat64be #-}
putFloat64be :: Double -> Put
putFloat64be x = P.putBE (castDoubleToWord64 x)

{-# INLINE getFloat64be #-}
getFloat64be :: Get Double
getFloat64be = castWord64ToDouble <$> P.getBE @Word64

{-# INLINE getByteString #-}
getByteString :: Int -> Get BS.ByteString
getByteString = P.getByteString

{-# INLINE putByteString #-}
putByteString :: BS.ByteString -> Put
putByteString = P.putByteString
