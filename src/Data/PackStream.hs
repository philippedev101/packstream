-- |
-- Module      : Data.PackStream
-- Description : PackStream v1 binary serialization and deserialization
-- Copyright   : (c) 2023-2026 philippedev101
-- License     : Apache-2.0
--
-- Pure Haskell implementation of the PackStream v1 binary serialization format
-- (<https://neo4j.com/docs/bolt/current/packstream/>), used as the wire format
-- by Neo4j's Bolt protocol.
--
-- Use 'pack', 'pack'', 'packBuilder', 'packEither', and 'packEither'' to
-- encode values, and 'unpack', 'unpack'', 'unpackWith', and 'unpackWith'' to
-- decode them with bounded nesting depth and strict wire validation.
--
-- === Quick start
--
-- @
-- import Data.Int (Int64)
-- import Data.PackStream
-- import qualified Data.HashMap.Strict as HM
-- import Data.Text (Text)
-- import qualified Data.Text.IO as TIO
-- import qualified Data.Vector as V
--
-- -- Encode and decode a dictionary
-- let bytes = pack' (PsDictionary (HM.fromList [("name", PsString \"Alice\"), ("age", PsInteger 30)]))
-- case unpack' bytes of
--   Right (val :: Ps) -> print val
--   Left err          -> TIO.putStrLn (renderPackStreamError err)
--
-- -- Custom record backed by a PackStream dictionary
-- data Person = Person { name :: Text, age :: Int64 }
--
-- instance PackStream Person where
--   toPs Person{name, age} = PsDictionary (HM.fromList [("name", toPs name), ("age", toPs age)])
--   fromPs = withDictionary \"Person\" $ \\m ->
--     Person \<$\> lookupRequired "name" m \<*\> lookupRequired "age" m
--
-- -- Custom tagged structure (guaranteed 0..15 fields at construction time)
-- newtype MyDate = MyDate Int64
--
-- instance PackStream MyDate where
--   toPs (MyDate d) = structure1 0x44 (toPs d)
--   fromPs = withTaggedStructure \"MyDate\" 0x44 1 $ \\fs ->
--     MyDate \<$\> fromPs (fs V.! 0)
-- @
module Data.PackStream
  ( -- * Encoding
    pack
  , pack'
  , packBuilder
  , packEither
  , packEither'
    -- * Decoding
  , DecodeLimits (..)
  , defaultDecodeLimits
  , unpack
  , unpack'
  , unpackWith
  , unpackWith'
    -- * Core AST and safe structure constructors
  , Tag
  , Ps
      ( PsNull
      , PsBoolean
      , PsInteger
      , PsFloat
      , PsBytes
      , PsString
      , PsList
      , PsDictionary
      , PsStructure
      )
  , mkStructure
  , structure0
  , structure1
  , structure2
  , structure3
  , structure4
  , structure5
  , structure6
  , structure7
  , structure8
  , structFromDict
    -- * Typeclass
  , PackStream (..)
    -- * Typed errors
  , PackStreamError (..)
  , renderPackStreamError
    -- * Decoding helpers
  , psTypeName
  , typeMismatch
  , withNull
  , withBoolean
  , withInteger
  , withFloat
  , withBytes
  , withString
  , withList
  , withDictionary
  , withStructure
  , withTaggedStructure
  , lookupRequired
  , lookupOptional
  , decodeField1
  ) where

import           Control.DeepSeq                  (NFData (..))
import qualified Data.ByteString                  as BS
import qualified Data.ByteString.Builder          as BSB
import qualified Data.ByteString.Lazy             as BL
import           Data.Kind                        (Type)
import           Data.PackStream.Error
import           Data.PackStream.Internal.Decode  (decodePsWithDepth)
import           Data.PackStream.Internal.Encode  (toLazyBS)
import           Data.PackStream.Ps


-- | Resource limits enforced while decoding PackStream v1 wire bytes.
type DecodeLimits :: Type
data DecodeLimits = DecodeLimits
  { dlMaxDepth :: {-# UNPACK #-} !Int
    -- ^ Maximum allowed nesting depth for containers ('PsList',
    -- 'PsDictionary', and 'PsStructure'). Top-level scalar values have
    -- depth 0. Negative values reject all inputs.
  }
  deriving stock (Eq, Show)

instance NFData DecodeLimits where
  rnf (DecodeLimits _) = ()

-- | Default decoding limits ('dlMaxDepth' = @128@).
defaultDecodeLimits :: DecodeLimits
defaultDecodeLimits = DecodeLimits { dlMaxDepth = 128 }

-- | Encode a 'PackStream' value directly to a t'Data.ByteString.Builder.Builder'
-- without materialising an intermediate t'Data.ByteString.ByteString'.
packBuilder :: PackStream a => a -> BSB.Builder
packBuilder = toBuilder
{-# INLINE packBuilder #-}

-- | Encode a 'PackStream' value into a lazy t'Data.ByteString.Lazy.ByteString'.
--
-- Throws 'SizeLimitExceeded' if any byte array, UTF-8 string, list, or
-- dictionary exceeds PackStream v1's 32-bit length limit (@2^32 - 1@). Use
-- 'packEither' when you want size errors returned as @Left@.
pack :: PackStream a => a -> BL.ByteString
pack = toLazyBS . packBuilder
{-# INLINE pack #-}

-- | Encode a 'PackStream' value into a strict t'Data.ByteString.ByteString'.
--
-- Throws 'SizeLimitExceeded' if any component exceeds @2^32 - 1@. Use
-- 'packEither'' when you want size errors returned as @Left@.
pack' :: PackStream a => a -> BS.ByteString
pack' = BL.toStrict . pack
{-# INLINE pack' #-}

-- | Validate all PackStream v1 32-bit length bounds and encode to a lazy
-- t'Data.ByteString.Lazy.ByteString' without throwing pure exceptions.
packEither :: PackStream a => a -> Either PackStreamError BL.ByteString
packEither x =
  let !ps = toPs x
  in validatePsSizes ps *> Right (toLazyBS (putPs ps))

-- | Validate all PackStream v1 32-bit length bounds and encode to a strict
-- t'Data.ByteString.ByteString' without throwing pure exceptions.
packEither' :: PackStream a => a -> Either PackStreamError BS.ByteString
packEither' = fmap BL.toStrict . packEither

-- | Decode a 'PackStream' value from a lazy t'Data.ByteString.Lazy.ByteString'
-- using 'defaultDecodeLimits'. Rejects reserved tags, invalid UTF-8, excessive
-- container nesting, truncated payloads, and trailing bytes.
unpack :: PackStream a => BL.ByteString -> Either PackStreamError a
unpack = unpackWith defaultDecodeLimits
{-# INLINE unpack #-}

-- | Decode a 'PackStream' value from a strict t'Data.ByteString.ByteString'
-- using 'defaultDecodeLimits'. Rejects reserved tags, invalid UTF-8, excessive
-- container nesting, truncated payloads, and trailing bytes.
unpack' :: PackStream a => BS.ByteString -> Either PackStreamError a
unpack' = unpackWith' defaultDecodeLimits
{-# INLINE unpack' #-}

-- | Decode a 'PackStream' value from a lazy t'Data.ByteString.Lazy.ByteString'
-- with explicit t'DecodeLimits'.
unpackWith :: PackStream a => DecodeLimits -> BL.ByteString -> Either PackStreamError a
unpackWith limits = unpackWith' limits . BL.toStrict
{-# INLINE unpackWith #-}

-- | Decode a 'PackStream' value from a strict t'Data.ByteString.ByteString'
-- with explicit t'DecodeLimits'.
unpackWith' :: PackStream a => DecodeLimits -> BS.ByteString -> Either PackStreamError a
unpackWith' limits bs = decodePsWithDepth (dlMaxDepth limits) bs >>= fromPs
{-# INLINE unpackWith' #-}
