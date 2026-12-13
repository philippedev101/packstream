-- |
-- Module      : Data.PackStream.Internal.Tags
-- Description : PackStream v1 wire marker byte constants and classification
-- Copyright   : (c) 2023-2026 philippedev101
-- License     : Apache-2.0
--
-- Exact marker byte definitions from the PackStream v1 specification
-- (<https://neo4j.com/docs/bolt/current/packstream/>).
module Data.PackStream.Internal.Tags
  ( -- * Fixed-value markers
    pattern TAG_NULL
  , pattern TAG_FLOAT_64
  , pattern TAG_FALSE
  , pattern TAG_TRUE
    -- * Integer markers
  , pattern TAG_INT_8
  , pattern TAG_INT_16
  , pattern TAG_INT_32
  , pattern TAG_INT_64
    -- * Bytes markers
  , pattern TAG_BYTES_8
  , pattern TAG_BYTES_16
  , pattern TAG_BYTES_32
    -- * String markers
  , pattern TAG_TINY_STRING_BASE
  , pattern TAG_STRING_8
  , pattern TAG_STRING_16
  , pattern TAG_STRING_32
    -- * List markers
  , pattern TAG_TINY_LIST_BASE
  , pattern TAG_LIST_8
  , pattern TAG_LIST_16
  , pattern TAG_LIST_32
    -- * Dictionary markers
  , pattern TAG_TINY_DICT_BASE
  , pattern TAG_DICT_8
  , pattern TAG_DICT_16
  , pattern TAG_DICT_32
    -- * Structure markers
  , pattern TAG_TINY_STRUCT_BASE
    -- * Marker classification helpers
  , isTinyInt
  , isTinyString
  , isTinyList
  , isTinyDict
  , isTinyStruct
  , isReservedTag
  , markerTypeName
    -- * Hex formatting helper
  , hexByteBuilder
  ) where

import           Data.Bits               (shiftR, (.&.))
import qualified Data.Text               as T
import qualified Data.Text.Lazy.Builder  as TLB
import           Data.Word               (Word8)


-- | Null marker (@0xC0@).
pattern TAG_NULL :: Word8
pattern TAG_NULL = 0xC0

-- | 64-bit IEEE 754 big-endian float marker (@0xC1@).
pattern TAG_FLOAT_64 :: Word8
pattern TAG_FLOAT_64 = 0xC1

-- | Boolean false marker (@0xC2@).
pattern TAG_FALSE :: Word8
pattern TAG_FALSE = 0xC2

-- | Boolean true marker (@0xC3@).
pattern TAG_TRUE :: Word8
pattern TAG_TRUE = 0xC3

-- | Signed 8-bit integer marker (@0xC8@).
pattern TAG_INT_8 :: Word8
pattern TAG_INT_8 = 0xC8

-- | Signed 16-bit big-endian integer marker (@0xC9@).
pattern TAG_INT_16 :: Word8
pattern TAG_INT_16 = 0xC9

-- | Signed 32-bit big-endian integer marker (@0xCA@).
pattern TAG_INT_32 :: Word8
pattern TAG_INT_32 = 0xCA

-- | Signed 64-bit big-endian integer marker (@0xCB@).
pattern TAG_INT_64 :: Word8
pattern TAG_INT_64 = 0xCB

-- | Byte array with 8-bit length prefix (@0xCC@).
pattern TAG_BYTES_8 :: Word8
pattern TAG_BYTES_8 = 0xCC

-- | Byte array with 16-bit big-endian length prefix (@0xCD@).
pattern TAG_BYTES_16 :: Word8
pattern TAG_BYTES_16 = 0xCD

-- | Byte array with 32-bit big-endian length prefix (@0xCE@).
pattern TAG_BYTES_32 :: Word8
pattern TAG_BYTES_32 = 0xCE

-- | Base marker for inline 0..15 byte UTF-8 strings (@0x80..0x8F@).
pattern TAG_TINY_STRING_BASE :: Word8
pattern TAG_TINY_STRING_BASE = 0x80

-- | UTF-8 string with 8-bit byte length prefix (@0xD0@).
pattern TAG_STRING_8 :: Word8
pattern TAG_STRING_8 = 0xD0

-- | UTF-8 string with 16-bit big-endian byte length prefix (@0xD1@).
pattern TAG_STRING_16 :: Word8
pattern TAG_STRING_16 = 0xD1

-- | UTF-8 string with 32-bit big-endian byte length prefix (@0xD2@).
pattern TAG_STRING_32 :: Word8
pattern TAG_STRING_32 = 0xD2

-- | Base marker for inline 0..15 element lists (@0x90..0x9F@).
pattern TAG_TINY_LIST_BASE :: Word8
pattern TAG_TINY_LIST_BASE = 0x90

-- | List with 8-bit element count prefix (@0xD4@).
pattern TAG_LIST_8 :: Word8
pattern TAG_LIST_8 = 0xD4

-- | List with 16-bit big-endian element count prefix (@0xD5@).
pattern TAG_LIST_16 :: Word8
pattern TAG_LIST_16 = 0xD5

-- | List with 32-bit big-endian element count prefix (@0xD6@).
pattern TAG_LIST_32 :: Word8
pattern TAG_LIST_32 = 0xD6

-- | Base marker for inline 0..15 entry dictionaries (@0xA0..0xAF@).
pattern TAG_TINY_DICT_BASE :: Word8
pattern TAG_TINY_DICT_BASE = 0xA0

-- | Dictionary with 8-bit entry count prefix (@0xD8@).
pattern TAG_DICT_8 :: Word8
pattern TAG_DICT_8 = 0xD8

-- | Dictionary with 16-bit big-endian entry count prefix (@0xD9@).
pattern TAG_DICT_16 :: Word8
pattern TAG_DICT_16 = 0xD9

-- | Dictionary with 32-bit big-endian entry count prefix (@0xDA@).
pattern TAG_DICT_32 :: Word8
pattern TAG_DICT_32 = 0xDA

-- | Base marker for 0..15 field structures (@0xB0..0xBF@).
pattern TAG_TINY_STRUCT_BASE :: Word8
pattern TAG_TINY_STRUCT_BASE = 0xB0


-- | True when the marker byte is a PackStream @TINY_INT@ (@0x00..0x7F@ or @0xF0..0xFF@).
isTinyInt :: Word8 -> Bool
isTinyInt b = b <= 0x7F || b >= 0xF0
{-# INLINE isTinyInt #-}

-- | True when the marker byte is a PackStream @TINY_STRING@ (@0x80..0x8F@).
isTinyString :: Word8 -> Bool
isTinyString b = (b .&. 0xF0) == TAG_TINY_STRING_BASE
{-# INLINE isTinyString #-}

-- | True when the marker byte is a PackStream @TINY_LIST@ (@0x90..0x9F@).
isTinyList :: Word8 -> Bool
isTinyList b = (b .&. 0xF0) == TAG_TINY_LIST_BASE
{-# INLINE isTinyList #-}

-- | True when the marker byte is a PackStream @TINY_DICTIONARY@ (@0xA0..0xAF@).
isTinyDict :: Word8 -> Bool
isTinyDict b = (b .&. 0xF0) == TAG_TINY_DICT_BASE
{-# INLINE isTinyDict #-}

-- | True when the marker byte is a PackStream @TINY_STRUCTURE@ (@0xB0..0xBF@).
isTinyStruct :: Word8 -> Bool
isTinyStruct b = (b .&. 0xF0) == TAG_TINY_STRUCT_BASE
{-# INLINE isTinyStruct #-}

-- | True when the marker byte is reserved in PackStream v1
-- (@0xC4..0xC7@, @0xCF@, @0xD3@, @0xD7@, @0xDB..0xEF@).
isReservedTag :: Word8 -> Bool
isReservedTag b =
  (b >= 0xC4 && b <= 0xC7)
    || b == 0xCF
    || b == 0xD3
    || b == 0xD7
    || (b >= 0xDB && b <= 0xEF)
{-# INLINE isReservedTag #-}

-- | Human-readable PackStream type name for a valid (non-reserved) marker byte.
markerTypeName :: Word8 -> T.Text
markerTypeName b
  | isTinyInt b || (b >= TAG_INT_8 && b <= TAG_INT_64)       = "PsInteger"
  | isTinyString b || (b >= TAG_STRING_8 && b <= TAG_STRING_32) = "PsString"
  | isTinyList b || (b >= TAG_LIST_8 && b <= TAG_LIST_32)    = "PsList"
  | isTinyDict b || (b >= TAG_DICT_8 && b <= TAG_DICT_32)    = "PsDictionary"
  | isTinyStruct b                                           = "PsStructure"
  | b == TAG_NULL                                            = "PsNull"
  | b == TAG_FLOAT_64                                        = "PsFloat"
  | b == TAG_FALSE || b == TAG_TRUE                          = "PsBoolean"
  | b >= TAG_BYTES_8 && b <= TAG_BYTES_32                    = "PsBytes"
  | otherwise                                                = "Reserved"

-- | Render a byte as two uppercase hexadecimal digits prefixed with @0x@.
hexByteBuilder :: Word8 -> TLB.Builder
hexByteBuilder b =
  TLB.fromText "0x"
    <> TLB.singleton (nibbleToHex (b `shiftR` 4))
    <> TLB.singleton (nibbleToHex (b .&. 0x0F))

nibbleToHex :: Word8 -> Char
nibbleToHex n
  | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
  | otherwise = toEnum (fromEnum 'A' + fromIntegral n - 10)
{-# INLINE nibbleToHex #-}
