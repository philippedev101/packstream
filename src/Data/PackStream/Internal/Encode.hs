-- |
-- Module      : Data.PackStream.Internal.Encode
-- Description : Direct ByteString.Builder PackStream v1 wire encoders
-- Copyright   : (c) 2023-2026 philippedev101
-- License     : Apache-2.0
--
-- Canonical PackStream v1 wire encoders targeting
-- t'Data.ByteString.Builder.Builder' with minimal intermediate allocation.
module Data.PackStream.Internal.Encode
  ( maxPackStreamSize64
  , exceedsPackStreamSize
  , exceedsPackStreamSize64
  , toLazyBS
  , putNull
  , putBool
  , putInt64
  , putDouble
  , putBytes
  , putLazyBytes
  , putText
  , putLazyText
  , putBytesHeader
  , putStringHeader
  , putListHeader
  , putDictHeader
  , putStructHeader
  ) where

import           Control.Exception              (throw)
import           Data.Bits                      ((.|.))
import qualified Data.ByteString                as BS
import qualified Data.ByteString.Builder        as BSB
import qualified Data.ByteString.Builder.Extra  as BSBE
import qualified Data.ByteString.Lazy           as BL
import           Data.Int                       (Int64)
import           Data.PackStream.Error          (PackStreamError (..))
import           Data.PackStream.Internal.Tags
import qualified Data.Text                      as T
import qualified Data.Text.Encoding             as TE
import qualified Data.Text.Foreign              as TF
import qualified Data.Text.Lazy                 as TL
import           Data.Word                      (Word32, Word64, Word8)


-- | Maximum element count or byte length representable in PackStream v1 (@2^32 - 1@).
maxPackStreamSize64 :: Int64
maxPackStreamSize64 = fromIntegral (maxBound :: Word32)
{-# INLINE maxPackStreamSize64 #-}

-- | True when an 'Int' size is negative or exceeds @2^32 - 1@.
exceedsPackStreamSize :: Int -> Bool
exceedsPackStreamSize n =
  n < 0 || (fromIntegral n :: Word64) > fromIntegral (maxBound :: Word32)
{-# INLINE exceedsPackStreamSize #-}

-- | True when an 'Int64' size is negative or exceeds @2^32 - 1@.
exceedsPackStreamSize64 :: Int64 -> Bool
exceedsPackStreamSize64 n = n < 0 || n > maxPackStreamSize64
{-# INLINE exceedsPackStreamSize64 #-}

-- | Materialise a t'Data.ByteString.Builder.Builder' into a lazy
-- t'Data.ByteString.Lazy.ByteString' using a compact 256-byte initial buffer
-- strategy to avoid retaining oversized 4 KB buffers for small PackStream
-- values while ramping up to 32 KB chunks for large values.
toLazyBS :: BSB.Builder -> BL.ByteString
toLazyBS = BSBE.toLazyByteStringWith (BSBE.safeStrategy 256 BSBE.defaultChunkSize) BL.empty
{-# INLINE toLazyBS #-}

-- | Encode @PsNull@ (@0xC0@).
putNull :: BSB.Builder
putNull = BSB.word8 TAG_NULL
{-# INLINE putNull #-}

-- | Encode a PackStream boolean (@0xC2@ for 'False', @0xC3@ for 'True').
putBool :: Bool -> BSB.Builder
putBool False = BSB.word8 TAG_FALSE
putBool True  = BSB.word8 TAG_TRUE
{-# INLINE putBool #-}

-- | Encode a signed 64-bit integer using the shortest canonical PackStream v1 tier.
putInt64 :: Int64 -> BSB.Builder
putInt64 n
  | n >= -16 && n <= 127 =
      BSB.int8 (fromIntegral n)
  | n >= -128 && n < -16 =
      BSB.word8 TAG_INT_8 <> BSB.int8 (fromIntegral n)
  | n >= -32768 && n <= 32767 =
      BSB.word8 TAG_INT_16 <> BSB.int16BE (fromIntegral n)
  | n >= -2147483648 && n <= 2147483647 =
      BSB.word8 TAG_INT_32 <> BSB.int32BE (fromIntegral n)
  | otherwise =
      BSB.word8 TAG_INT_64 <> BSB.int64BE n
{-# INLINE putInt64 #-}

-- | Encode an IEEE 754 big-endian 64-bit floating-point number (@0xC1@).
putDouble :: Double -> BSB.Builder
putDouble d = BSB.word8 TAG_FLOAT_64 <> BSB.doubleBE d
{-# INLINE putDouble #-}

-- | Encode a strict t'Data.ByteString.ByteString' as PackStream @BYTES_8@ /
-- @BYTES_16@ / @BYTES_32@.
putBytes :: BS.ByteString -> BSB.Builder
putBytes bs = putBytesHeader (fromIntegral (BS.length bs)) <> BSB.byteString bs
{-# INLINE putBytes #-}

-- | Encode a lazy t'Data.ByteString.Lazy.ByteString' directly into the builder
-- without flattening.
putLazyBytes :: BL.ByteString -> BSB.Builder
putLazyBytes lbs = putBytesHeader (BL.length lbs) <> BSB.lazyByteString lbs
{-# INLINE putLazyBytes #-}

-- | Encode strict t'Data.Text.Text' directly from its UTF-8 buffer with zero
-- intermediate t'Data.ByteString.ByteString' allocation.
putText :: T.Text -> BSB.Builder
putText t = putStringHeader (fromIntegral (TF.lengthWord8 t)) <> TE.encodeUtf8Builder t
{-# INLINE putText #-}

-- | Encode lazy t'Data.Text.Lazy.Text' chunk-by-chunk directly into the builder
-- using constant stack space to sum chunk byte lengths.
putLazyText :: TL.Text -> BSB.Builder
putLazyText lt =
  let !len64 = sumChunkBytes 0 (TL.toChunks lt)
  in putStringHeader len64
       <> TL.foldrChunks (\c rest -> TE.encodeUtf8Builder c <> rest) mempty lt
  where
    sumChunkBytes :: Int64 -> [T.Text] -> Int64
    sumChunkBytes !acc []      = acc
    sumChunkBytes acc (c : cs) = sumChunkBytes (acc + fromIntegral (TF.lengthWord8 c)) cs

-- | Encode a PackStream byte-array header (@BYTES_8@, @BYTES_16@, or @BYTES_32@).
putBytesHeader :: Int64 -> BSB.Builder
putBytesHeader len
  | exceedsPackStreamSize64 len = throw (SizeLimitExceeded "PsBytes" len)
  | len <= 0xFF                 = BSB.word8 TAG_BYTES_8 <> BSB.word8 (fromIntegral len)
  | len <= 0xFFFF               = BSB.word8 TAG_BYTES_16 <> BSB.word16BE (fromIntegral len)
  | otherwise                   = BSB.word8 TAG_BYTES_32 <> BSB.word32BE (fromIntegral len)
{-# INLINE putBytesHeader #-}

-- | Encode a PackStream string header (@TINY_STRING@, @STRING_8@, @STRING_16@, or @STRING_32@).
putStringHeader :: Int64 -> BSB.Builder
putStringHeader len
  | exceedsPackStreamSize64 len = throw (SizeLimitExceeded "PsString" len)
  | len <= 0x0F                 = BSB.word8 (TAG_TINY_STRING_BASE .|. fromIntegral len)
  | len <= 0xFF                 = BSB.word8 TAG_STRING_8 <> BSB.word8 (fromIntegral len)
  | len <= 0xFFFF               = BSB.word8 TAG_STRING_16 <> BSB.word16BE (fromIntegral len)
  | otherwise                   = BSB.word8 TAG_STRING_32 <> BSB.word32BE (fromIntegral len)
{-# INLINE putStringHeader #-}

-- | Encode a PackStream list header (@TINY_LIST@, @LIST_8@, @LIST_16@, or @LIST_32@).
putListHeader :: Int -> BSB.Builder
putListHeader len
  | exceedsPackStreamSize len = throw (SizeLimitExceeded "PsList" (fromIntegral len))
  | len <= 0x0F               = BSB.word8 (TAG_TINY_LIST_BASE .|. fromIntegral len)
  | len <= 0xFF               = BSB.word8 TAG_LIST_8 <> BSB.word8 (fromIntegral len)
  | len <= 0xFFFF             = BSB.word8 TAG_LIST_16 <> BSB.word16BE (fromIntegral len)
  | otherwise                 = BSB.word8 TAG_LIST_32 <> BSB.word32BE (fromIntegral len)
{-# INLINE putListHeader #-}

-- | Encode a PackStream dictionary header (@TINY_DICT@, @DICT_8@, @DICT_16@, or @DICT_32@).
putDictHeader :: Int -> BSB.Builder
putDictHeader len
  | exceedsPackStreamSize len = throw (SizeLimitExceeded "PsDictionary" (fromIntegral len))
  | len <= 0x0F               = BSB.word8 (TAG_TINY_DICT_BASE .|. fromIntegral len)
  | len <= 0xFF               = BSB.word8 TAG_DICT_8 <> BSB.word8 (fromIntegral len)
  | len <= 0xFFFF             = BSB.word8 TAG_DICT_16 <> BSB.word16BE (fromIntegral len)
  | otherwise                 = BSB.word8 TAG_DICT_32 <> BSB.word32BE (fromIntegral len)
{-# INLINE putDictHeader #-}

-- | Encode a PackStream structure header (@0xB0..0xBF@ followed by the tag byte).
putStructHeader :: Word8 -> Int -> BSB.Builder
putStructHeader tag nfields
  | nfields < 0 || nfields > 15 = throw (StructureTooLarge nfields)
  | otherwise = BSB.word8 (TAG_TINY_STRUCT_BASE .|. fromIntegral nfields) <> BSB.word8 tag
{-# INLINE putStructHeader #-}
