-- |
-- Module      : Data.PackStream.Error
-- Description : Typed error values for PackStream encoding and decoding
-- Copyright   : (c) 2023-2026 philippedev101
-- License     : Apache-2.0
--
-- Structured errors produced by PackStream wire decoding, structure
-- construction, size validation, and value decoding via "Data.PackStream.Ps".
-- Error values intentionally carry only structural metadata and never raw user
-- payload contents, so they are safe to log or export in telemetry.
module Data.PackStream.Error
  ( PackStreamError (..)
  , renderPackStreamError
  ) where

import           Control.DeepSeq                (NFData (..))
import           Control.Exception              (Exception (..))
import           Data.Int                       (Int64)
import           Data.Kind                      (Type)
import           Data.PackStream.Internal.Tags  (hexByteBuilder)
import qualified Data.Text                      as T
import qualified Data.Text.Lazy                 as TL
import qualified Data.Text.Lazy.Builder         as TLB
import qualified Data.Text.Lazy.Builder.Int     as TLBI
import           Data.Word                      (Word32, Word8)


-- | Structured error returned by PackStream decoding, structure construction,
-- and checked encoding functions.
type PackStreamError :: Type
data PackStreamError
  = UnexpectedEOF
    -- ^ Input ended before a complete PackStream value could be decoded.
  | TrailingBytes {-# UNPACK #-} !Int
    -- ^ Extra unread bytes remained after decoding a complete value.
  | ReservedTag {-# UNPACK #-} !Word8
    -- ^ Encountered a marker byte reserved by the PackStream v1 specification.
  | InvalidUtf8
    -- ^ Encountered a PackStream string payload containing invalid UTF-8 bytes.
  | DepthLimitExceeded {-# UNPACK #-} !Int
    -- ^ Container nesting exceeded the configured maximum depth.
  | LengthExceedsInput {-# UNPACK #-} !Word32 {-# UNPACK #-} !Int
    -- ^ Declared element or byte count exceeded the remaining input bytes
    -- (declared count, remaining byte count).
  | TypeMismatch !T.Text !T.Text
    -- ^ Value did not match the expected PackStream type (expected, actual type summary).
  | IntOutOfRange {-# UNPACK #-} !Int64 !T.Text
    -- ^ Signed 64-bit PackStream integer was outside the target Haskell type's
    -- representable range (value, target type name).
  | MissingKey !T.Text
    -- ^ Required key was absent from a PackStream dictionary.
  | StructureTooLarge {-# UNPACK #-} !Int
    -- ^ Attempted to construct or encode a structure with more than 15 fields.
  | StructureArityMismatch {-# UNPACK #-} !Word8 {-# UNPACK #-} !Int {-# UNPACK #-} !Int
    -- ^ Structure carried an unexpected number of fields
    -- (tag byte, expected field count, actual field count).
  | SizeLimitExceeded !T.Text {-# UNPACK #-} !Int64
    -- ^ Value exceeded the 32-bit PackStream wire length limit (@2^32 - 1@)
    -- (value kind, actual size).
  | DecodeFailure !T.Text
    -- ^ Domain-level decoding failure with a human-readable reason.
  deriving stock (Eq, Show)

instance NFData PackStreamError where
  rnf = \case
    UnexpectedEOF                -> ()
    TrailingBytes _              -> ()
    ReservedTag _                -> ()
    InvalidUtf8                  -> ()
    DepthLimitExceeded _         -> ()
    LengthExceedsInput _ _       -> ()
    TypeMismatch expected actual -> rnf expected `seq` rnf actual
    IntOutOfRange _ target       -> rnf target
    MissingKey k                 -> rnf k
    StructureTooLarge _          -> ()
    StructureArityMismatch _ _ _ -> ()
    SizeLimitExceeded kind _     -> rnf kind
    DecodeFailure msg            -> rnf msg

instance Exception PackStreamError where
  displayException = T.unpack . renderPackStreamError

-- | Render a 'PackStreamError' as concise human-readable t'Data.Text.Text'.
renderPackStreamError :: PackStreamError -> T.Text
renderPackStreamError = TL.toStrict . TLB.toLazyText . \case
  UnexpectedEOF ->
    "unexpected end of PackStream input"
  TrailingBytes n ->
    "unexpected trailing bytes after PackStream value (" <> TLBI.decimal n <> " bytes remaining)"
  ReservedTag tag ->
    "reserved PackStream v1 marker byte " <> hexByteBuilder tag
  InvalidUtf8 ->
    "invalid UTF-8 sequence in PackStream string"
  DepthLimitExceeded limit ->
    "PackStream container nesting exceeded maximum depth " <> TLBI.decimal limit
  LengthExceedsInput declared remaining ->
    "declared PackStream length "
      <> TLBI.decimal declared
      <> " exceeds remaining input ("
      <> TLBI.decimal remaining
      <> " bytes)"
  TypeMismatch expected actual ->
    "PackStream type mismatch: expected " <> TLB.fromText expected <> ", got " <> TLB.fromText actual
  IntOutOfRange n target ->
    "PackStream integer " <> TLBI.decimal n <> " is out of range for " <> TLB.fromText target
  MissingKey key ->
    "missing required PackStream dictionary key \"" <> TLB.fromText key <> "\""
  StructureTooLarge n ->
    "PackStream structure cannot have " <> TLBI.decimal n <> " fields (maximum is 15)"
  StructureArityMismatch tag expected actual ->
    "PackStream structure "
      <> hexByteBuilder tag
      <> " expected "
      <> TLBI.decimal expected
      <> " fields, got "
      <> TLBI.decimal actual
  SizeLimitExceeded kind len ->
    "PackStream "
      <> TLB.fromText kind
      <> " size "
      <> TLBI.decimal len
      <> " exceeds 32-bit maximum (4294967295)"
  DecodeFailure msg ->
    "PackStream decode failure: " <> TLB.fromText msg
