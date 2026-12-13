{-# LANGUAGE RoleAnnotations #-}

-- |
-- Module      : Data.PackStream.Internal.Decode
-- Description : Strict cursor-based PackStream v1 wire decoder
-- Copyright   : (c) 2023-2026 philippedev101
-- License     : Apache-2.0
--
-- Zero-dependency strict 'Data.ByteString.ByteString' cursor decoder for
-- PackStream v1:
--
-- * Enforces a configurable container nesting depth limit to prevent stack or
--   heap exhaustion on adversarial inputs.
-- * Rejects all reserved PackStream v1 marker bytes and trailing unread bytes.
-- * Validates declared lengths against remaining bytes before allocating and
--   grows list buffers incrementally so nested oversized headers cannot cause
--   quadratic pre-allocation memory amplification.
-- * Detaches decoded 'PsBytes' slices via 'Data.ByteString.copy' so retaining
--   a small byte field never pins a large receive buffer in memory.
-- * Builds 'PsList', 'PsDictionary', and 'PsStructure' strictly without
--   intermediate list allocations or lazy value thunks.
module Data.PackStream.Internal.Decode
  ( decodePsWithDepth
  ) where

import           Control.Monad.ST               (ST, runST)
import           Data.Bits                      (shiftL, (.&.), (.|.))
import qualified Data.ByteString                as BS
import qualified Data.ByteString.Unsafe         as BU
import qualified Data.HashMap.Strict            as HM
import           Data.Int                       (Int16, Int32, Int64, Int8)
import           Data.Kind                      (Type)
import           Data.PackStream.Error          (PackStreamError (..))
import           Data.PackStream.Internal.Tags
import           Data.PackStream.Ps             (Ps (..), mkStructure)
import qualified Data.Text                      as T
import qualified Data.Text.Encoding             as TE
import qualified Data.Vector                    as V
import qualified Data.Vector.Mutable            as MV
import           Data.Word                      (Word16, Word32, Word64, Word8)
import           GHC.Float                      (castWord64ToDouble)


-- | Strict decoded value paired with the unboxed next byte offset.
type Decoded :: Type -> Type
type role Decoded representational
data Decoded a = Decoded !a {-# UNPACK #-} !Int

-- | Decode a single PackStream v1 value from a strict 'Data.ByteString.ByteString',
-- enforcing @maxDepth@ on nested containers and rejecting trailing bytes.
decodePsWithDepth :: Int -> BS.ByteString -> Either PackStreamError Ps
decodePsWithDepth !maxDepth !bs
  | maxDepth < 0 = Left (DepthLimitExceeded maxDepth)
  | otherwise =
      case decodeValue 0 0 of
        Left err -> Left err
        Right (Decoded val finalOff)
          | finalOff == totalLen -> Right val
          | otherwise            -> Left (TrailingBytes (totalLen - finalOff))
  where
    !totalLen = BS.length bs

    readWord8 :: Int -> Either PackStreamError (Decoded Word8)
    readWord8 !off
      | off >= totalLen = Left UnexpectedEOF
      | otherwise       = Right (Decoded (BU.unsafeIndex bs off) (off + 1))
    {-# INLINE readWord8 #-}

    readWord16BE :: Int -> Either PackStreamError (Decoded Word16)
    readWord16BE !off
      | totalLen - off < 2 = Left UnexpectedEOF
      | otherwise =
          let !b0 = fromIntegral (BU.unsafeIndex bs off) :: Word16
              !b1 = fromIntegral (BU.unsafeIndex bs (off + 1)) :: Word16
              !w  = (b0 `shiftL` 8) .|. b1
          in Right (Decoded w (off + 2))
    {-# INLINE readWord16BE #-}

    readWord32BE :: Int -> Either PackStreamError (Decoded Word32)
    readWord32BE !off
      | totalLen - off < 4 = Left UnexpectedEOF
      | otherwise =
          let !b0 = fromIntegral (BU.unsafeIndex bs off) :: Word32
              !b1 = fromIntegral (BU.unsafeIndex bs (off + 1)) :: Word32
              !b2 = fromIntegral (BU.unsafeIndex bs (off + 2)) :: Word32
              !b3 = fromIntegral (BU.unsafeIndex bs (off + 3)) :: Word32
              !w  = (b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3
          in Right (Decoded w (off + 4))
    {-# INLINE readWord32BE #-}

    readWord64BE :: Int -> Either PackStreamError (Decoded Word64)
    readWord64BE !off
      | totalLen - off < 8 = Left UnexpectedEOF
      | otherwise =
          let !b0 = fromIntegral (BU.unsafeIndex bs off) :: Word64
              !b1 = fromIntegral (BU.unsafeIndex bs (off + 1)) :: Word64
              !b2 = fromIntegral (BU.unsafeIndex bs (off + 2)) :: Word64
              !b3 = fromIntegral (BU.unsafeIndex bs (off + 3)) :: Word64
              !b4 = fromIntegral (BU.unsafeIndex bs (off + 4)) :: Word64
              !b5 = fromIntegral (BU.unsafeIndex bs (off + 5)) :: Word64
              !b6 = fromIntegral (BU.unsafeIndex bs (off + 6)) :: Word64
              !b7 = fromIntegral (BU.unsafeIndex bs (off + 7)) :: Word64
              !w  = (b0 `shiftL` 56) .|. (b1 `shiftL` 48) .|. (b2 `shiftL` 40) .|. (b3 `shiftL` 32)
                .|. (b4 `shiftL` 24) .|. (b5 `shiftL` 16) .|. (b6 `shiftL` 8) .|. b7
          in Right (Decoded w (off + 8))
    {-# INLINE readWord64BE #-}

    checkLength :: Word32 -> Int -> Int -> Either PackStreamError Int
    checkLength !declared !minBytesPerItem !off =
      let !remBytes = totalLen - off
          !maxItems = remBytes `div` minBytesPerItem
      in if (fromIntegral declared :: Word64) > (fromIntegral maxItems :: Word64)
           then Left (LengthExceedsInput declared remBytes)
           else Right (fromIntegral declared)
    {-# INLINE checkLength #-}

    decodeBytesPayload :: Word32 -> Int -> Either PackStreamError (Decoded Ps)
    decodeBytesPayload !declared !off =
      case checkLength declared 1 off of
        Left err -> Left err
        Right !n ->
          if n == 0
            then Right (Decoded (PsBytes BS.empty) off)
            else
              let !slice  = BU.unsafeTake n (BU.unsafeDrop off bs)
                  !copied = BS.copy slice
              in Right (Decoded (PsBytes copied) (off + n))

    decodeTextPayload :: Word32 -> Int -> Either PackStreamError (Decoded T.Text)
    decodeTextPayload !declared !off =
      case checkLength declared 1 off of
        Left err -> Left err
        Right !n ->
          if n == 0
            then Right (Decoded T.empty off)
            else
              let !slice = BU.unsafeTake n (BU.unsafeDrop off bs)
              in case TE.decodeUtf8' slice of
                   Left _     -> Left InvalidUtf8
                   Right !txt -> Right (Decoded txt (off + n))

    decodeStringPayload :: Word32 -> Int -> Either PackStreamError (Decoded Ps)
    decodeStringPayload !declared !off =
      case decodeTextPayload declared off of
        Left err               -> Left err
        Right (Decoded txt next) -> Right (Decoded (PsString txt) next)

    decodeDictKey :: Int -> Either PackStreamError (Decoded T.Text)
    decodeDictKey !off =
      case readWord8 off of
        Left err -> Left err
        Right (Decoded tag afterTag)
          | isTinyString tag ->
              decodeTextPayload (fromIntegral (tag .&. 0x0F)) afterTag
          | tag == TAG_STRING_8 ->
              case readWord8 afterTag of
                Left err             -> Left err
                Right (Decoded n next) -> decodeTextPayload (fromIntegral n) next
          | tag == TAG_STRING_16 ->
              case readWord16BE afterTag of
                Left err             -> Left err
                Right (Decoded n next) -> decodeTextPayload (fromIntegral n) next
          | tag == TAG_STRING_32 ->
              case readWord32BE afterTag of
                Left err             -> Left err
                Right (Decoded n next) -> decodeTextPayload n next
          | isReservedTag tag ->
              Left (ReservedTag tag)
          | otherwise ->
              Left (TypeMismatch "PsString (dictionary key)" (markerTypeName tag))

    decodeVector :: Int -> Int -> Int -> Either PackStreamError (Decoded (V.Vector Ps))
    decodeVector 0 !off _ = Right (Decoded V.empty off)
    decodeVector n !off !childDepth = runST (decodeVectorST n off childDepth)

    decodeVectorST :: forall s. Int -> Int -> Int -> ST s (Either PackStreamError (Decoded (V.Vector Ps)))
    decodeVectorST !n !off !childDepth = do
      let !initCap = min n 64
      mv0 <- MV.unsafeNew initCap
      let go :: MV.MVector s Ps -> Int -> Int -> Int -> ST s (Either PackStreamError (Decoded (V.Vector Ps)))
          go !mv !cap !i !curOff
            | i >= n = do
                !v <- V.unsafeFreeze mv
                pure (Right (Decoded v curOff))
            | otherwise =
                case decodeValue curOff childDepth of
                  Left err -> pure (Left err)
                  Right (Decoded val nextOff) ->
                    if i < cap
                      then do
                        MV.unsafeWrite mv i val
                        go mv cap (i + 1) nextOff
                      else do
                        let !growBy = min (n - cap) cap
                            !newCap = cap + growBy
                        mv' <- MV.unsafeGrow mv growBy
                        MV.unsafeWrite mv' i val
                        go mv' newCap (i + 1) nextOff
      go mv0 initCap 0 off

    decodeListPayload :: Word32 -> Int -> Int -> Either PackStreamError (Decoded Ps)
    decodeListPayload !declared !off !depth =
      let !nextDepth = depth + 1
      in if nextDepth > maxDepth
           then Left (DepthLimitExceeded maxDepth)
           else case checkLength declared 1 off of
             Left err -> Left err
             Right !n ->
               case decodeVector n off nextDepth of
                 Left err              -> Left err
                 Right (Decoded xs next) -> Right (Decoded (PsList xs) next)

    decodeDictPayload :: Word32 -> Int -> Int -> Either PackStreamError (Decoded Ps)
    decodeDictPayload !declared !off !depth =
      let !nextDepth = depth + 1
      in if nextDepth > maxDepth
           then Left (DepthLimitExceeded maxDepth)
           else case checkLength declared 2 off of
             Left err -> Left err
             Right !n -> go 0 off HM.empty
               where
                 go :: Int -> Int -> HM.HashMap T.Text Ps -> Either PackStreamError (Decoded Ps)
                 go !i !curOff !acc
                   | i >= n = Right (Decoded (PsDictionary acc) curOff)
                   | otherwise =
                       case decodeDictKey curOff of
                         Left err -> Left err
                         Right (Decoded k afterKey) ->
                           case decodeValue afterKey nextDepth of
                             Left err -> Left err
                             Right (Decoded v afterVal) ->
                               let !acc' = HM.insert k v acc
                               in go (i + 1) afterVal acc'

    decodeStructPayload :: Word32 -> Int -> Int -> Either PackStreamError (Decoded Ps)
    decodeStructPayload !declared !off !depth =
      let !nextDepth = depth + 1
      in if nextDepth > maxDepth
           then Left (DepthLimitExceeded maxDepth)
           else case readWord8 off of
             Left err -> Left err
             Right (Decoded sig afterSig) ->
               case checkLength declared 1 afterSig of
                 Left err -> Left err
                 Right !n ->
                   case decodeVector n afterSig nextDepth of
                     Left err -> Left err
                     Right (Decoded fs nextOff) ->
                       case mkStructure sig fs of
                         Left err  -> Left err
                         Right !ps -> Right (Decoded ps nextOff)

    decodeValue :: Int -> Int -> Either PackStreamError (Decoded Ps)
    decodeValue !off !depth =
      case readWord8 off of
        Left err -> Left err
        Right (Decoded tag afterTag)
          | isTinyInt tag ->
              let !v = fromIntegral (fromIntegral tag :: Int8) :: Int64
              in Right (Decoded (PsInteger v) afterTag)
          | isTinyString tag ->
              decodeStringPayload (fromIntegral (tag .&. 0x0F)) afterTag
          | isTinyList tag ->
              decodeListPayload (fromIntegral (tag .&. 0x0F)) afterTag depth
          | isTinyDict tag ->
              decodeDictPayload (fromIntegral (tag .&. 0x0F)) afterTag depth
          | isTinyStruct tag ->
              decodeStructPayload (fromIntegral (tag .&. 0x0F)) afterTag depth
          | otherwise ->
              case tag of
                TAG_NULL ->
                  Right (Decoded PsNull afterTag)
                TAG_FLOAT_64 ->
                  case readWord64BE afterTag of
                    Left err             -> Left err
                    Right (Decoded w next) -> Right (Decoded (PsFloat (castWord64ToDouble w)) next)
                TAG_FALSE ->
                  Right (Decoded (PsBoolean False) afterTag)
                TAG_TRUE ->
                  Right (Decoded (PsBoolean True) afterTag)
                TAG_INT_8 ->
                  case readWord8 afterTag of
                    Left err -> Left err
                    Right (Decoded w next) ->
                      let !v = fromIntegral (fromIntegral w :: Int8) :: Int64
                      in Right (Decoded (PsInteger v) next)
                TAG_INT_16 ->
                  case readWord16BE afterTag of
                    Left err -> Left err
                    Right (Decoded w next) ->
                      let !v = fromIntegral (fromIntegral w :: Int16) :: Int64
                      in Right (Decoded (PsInteger v) next)
                TAG_INT_32 ->
                  case readWord32BE afterTag of
                    Left err -> Left err
                    Right (Decoded w next) ->
                      let !v = fromIntegral (fromIntegral w :: Int32) :: Int64
                      in Right (Decoded (PsInteger v) next)
                TAG_INT_64 ->
                  case readWord64BE afterTag of
                    Left err -> Left err
                    Right (Decoded w next) ->
                      let !v = fromIntegral w :: Int64
                      in Right (Decoded (PsInteger v) next)
                TAG_BYTES_8 ->
                  case readWord8 afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeBytesPayload (fromIntegral n) next
                TAG_BYTES_16 ->
                  case readWord16BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeBytesPayload (fromIntegral n) next
                TAG_BYTES_32 ->
                  case readWord32BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeBytesPayload n next
                TAG_STRING_8 ->
                  case readWord8 afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeStringPayload (fromIntegral n) next
                TAG_STRING_16 ->
                  case readWord16BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeStringPayload (fromIntegral n) next
                TAG_STRING_32 ->
                  case readWord32BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeStringPayload n next
                TAG_LIST_8 ->
                  case readWord8 afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeListPayload (fromIntegral n) next depth
                TAG_LIST_16 ->
                  case readWord16BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeListPayload (fromIntegral n) next depth
                TAG_LIST_32 ->
                  case readWord32BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeListPayload n next depth
                TAG_DICT_8 ->
                  case readWord8 afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeDictPayload (fromIntegral n) next depth
                TAG_DICT_16 ->
                  case readWord16BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeDictPayload (fromIntegral n) next depth
                TAG_DICT_32 ->
                  case readWord32BE afterTag of
                    Left err             -> Left err
                    Right (Decoded n next) -> decodeDictPayload n next depth
                _ ->
                  Left (ReservedTag tag)
