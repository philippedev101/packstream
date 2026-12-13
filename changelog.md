# Changelog for `packstream-bolt`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## 0.2.0.0 - 2026-12-13

`packstream-bolt 0.2.0.0` redesigns the library around strict PackStream v1 correctness, construction-time safety, and typed error handling. Integers use unpacked `Int64` directly instead of the MessagePack-era `PSInteger` wrapper, `PsStructure` becomes a read-only pattern synonym enforcing the 0 to 15 field limit at construction time, untyped `Result` / `Text` errors are replaced by a structured `PackStreamError` ADT (`Eq`, `Show`, `Exception`, `NFData`), and wire decoding enforces trailing-byte rejection and configurable container nesting depth limits (`DecodeLimits`).

Under the hood, this release replaces the unmaintained `persist` serialization backend with a zero-dependency strict `ByteString` cursor decoder and direct `Data.ByteString.Builder` encoder, dropping `persist`, `int-cast`, `text-show`, `time`, and direct `hashable` (eliminating all `allow-newer` overrides on GHC 9.12+). It also eliminates `IncoherentInstances`, removes Bolt-layer and MessagePack-leftover modules, detaches decoded `PsBytes` slices from receive buffers, grows decoded list buffers incrementally in `ST` to defeat nested pre-allocation bombs, and streams strict `Text`, `HashMap`, `NonEmpty`, and lazy `ByteString`/`Text` directly into `Builder`.

### Breaking

- Replaced `PsInteger !PSInteger` with `PsInteger {-# UNPACK #-} !Int64` and removed `Data.PackStream.Integer` (`PSInteger`, `ToPSInteger`, `FromPSInteger`, `fromIntegerTry`): replace `PsInteger (toPSInteger n)` with `PsInteger n` and remove `fromPSInteger` unwrapping. Narrowing integer instances (`Int8`, `Int16`, `Int32`, `Int`, `Word8`, `Word16`, `Word32`) validate bounds via `Data.Bits.toIntegralSized` and report `IntOutOfRange`.
- Made `PsStructure` a read-only pattern synonym backed by an internal validated wrapper (`0 <= fields <= 15`) with a `COMPLETE` pragma so structures exceeding PackStream v1's 15-field wire limit cannot be constructed: pattern-matching `PsStructure tag fields` is unchanged, while construction moves to `structure0`..`structure8`, `structFromDict`, or checked `mkStructure`.
- Replaced `Data.PackStream.Result` (`Result`) and `Either Text` wire errors with a typed `PackStreamError` ADT (`Data.PackStream.Error`): replace `Success`/`Error` matches with `Right`/`Left` on `Either PackStreamError a`, and format messages via `renderPackStreamError` or `displayException`.
- Replaced the `toBinary :: a -> Put` method on `PackStream` with `toBuilder :: a -> Data.ByteString.Builder.Builder` (with top-level `packBuilder`).
- Enforced strict trailing-byte rejection in `unpack` / `unpack'` (returning `Left (TrailingBytes n)`) and bounded container nesting depth (default `dlMaxDepth = 128` via `DecodeLimits`, returning `Left (DepthLimitExceeded limit)`).
- Switched `PsDictionary` and `PackStream (HashMap Text v)` from `Data.HashMap.Lazy` to strict `Data.HashMap.Strict`.
- Removed `{-# LANGUAGE IncoherentInstances #-}`, `PackStream String` (use `Data.Text.Text` or `Data.Text.Lazy.Text`), `PackStream ()`, 2-tuple through 9-tuple instances, broken `(.=)` / `(.:)` operators, and inconsistent `lookupWithError` / `lookupMaybe` / `lookupMaybeError` / `fromOneField` helpers (use `lookupRequired`, `lookupOptional`, `decodeField1`, and `withTaggedStructure`).
- Removed out-of-scope and MessagePack-leftover modules: `Data.PackStream.Time`, `Data.PackStream.Timestamp`, `Data.PackStream.Generic`, `Data.PackStream.Assoc`, `Compat.Binary`, and `Compat.Prelude`.
- Moved wire tags, encoder, and decoder internals to unexposed `other-modules` (`Data.PackStream.Internal.*`); the public module surface is now `Data.PackStream`, `Data.PackStream.Ps`, and `Data.PackStream.Error`.

### Added

- `Data.PackStream.Error` with structured `PackStreamError` constructors (`UnexpectedEOF`, `TrailingBytes`, `ReservedTag`, `InvalidUtf8`, `DepthLimitExceeded`, `LengthExceedsInput`, `TypeMismatch`, `IntOutOfRange`, `MissingKey`, `StructureTooLarge`, `StructureArityMismatch`, `SizeLimitExceeded`, `DecodeFailure`) and `renderPackStreamError :: PackStreamError -> Text`.
- `DecodeLimits` (`dlMaxDepth`), `defaultDecodeLimits`, `unpackWith`, and `unpackWith'` for configurable container nesting depth limits.
- `packBuilder` for direct `ByteString.Builder` composition and `packEither` / `packEither'` for pure 32-bit size validation prior to encoding.
- Safe structure constructors `mkStructure`, `structure0` through `structure8`, and `structFromDict`.
- Uniform `Either PackStreamError` decoding helpers: `psTypeName`, `typeMismatch`, `withNull`, `withBoolean`, `withInteger`, `withFloat`, `withBytes`, `withString`, `withList`, `withDictionary`, `withStructure`, `withTaggedStructure`, `lookupRequired`, `lookupOptional`, and `decodeField1`.

### Changed

- Replaced the `persist` serialization backend with a custom zero-dependency strict `ByteString` cursor decoder and direct `Data.ByteString.Builder` encoder, dropping `persist`, `int-cast`, `text-show`, `time`, and direct `hashable` dependencies (leaving only `base`, `bytestring`, `deepseq`, `text`, `unordered-containers`, and `vector`).
- Encoded strict `Text` directly via `Data.Text.Foreign.lengthWord8` and `Data.Text.Encoding.encodeUtf8Builder` without intermediate `ByteString` allocations, and streamed `HashMap Text v`, `NonEmpty`, lazy `ByteString`, and lazy `Text` straight into `Builder` without intermediate container rebuilds.
- Decoded `PsList` directly into an incrementally grown mutable `Vector` in `ST` (preventing nested pre-allocation memory amplification while keeping single-allocation speed for lists up to 64 elements) and `PsDictionary` via a strict fold directly into `Data.HashMap.Strict`, eliminating intermediate list allocations and lazy value thunks.
- Detached decoded `PsBytes` payloads with `Data.ByteString.copy` so retaining a small byte array never pins a larger receive buffer in memory.
- Compacted `pack` / `pack'` initial builder allocation to a 256-byte safe strategy.

### Fixed

- Validated `PsStructure` field counts against remaining input bytes before allocating in the decoder.
- Prevented malformed dictionary keys from decoding arbitrary values before failing, rejecting reserved tags with `ReservedTag` and non-string keys with `TypeMismatch`.
- Prevented silent `Int` truncation on 32-bit platforms when validating 32-bit PackStream lengths in both encoder and decoder.
- Removed `-Wno-overlapping-patterns` and unused default language extensions from `package.yaml`.

## 0.1.2.0 - 2026-12-09

### Added
- Opt-in module `Data.PackStream.Time` providing `PackStream` instances for `Data.Time`'s `UTCTime` (encodes Bolt v5+ `DateTime` `0x49`, decodes both `DateTime` `0x49` and `DateTimeZoneId` `0x69` using UTC epoch seconds), `Day` (`Date`, tag `0x44`), and `TimeOfDay` (`LocalTime`, tag `0x74`), with nanosecond bounds validation on decoding and range/leap-second clamping on encoding.
- Unit and wire round-trip tests for `Data.PackStream.Time` and QuickCheck `Int64`-widening `Num` property tests for `PSInteger` (92 tests total).
- Enabled unit tests and `--flag dev` (`-Werror`) build checks in CI.

### Fixed
- Fixed broken cross-package and module-alias Haddock links across library modules (`Data.PackStream`, `Data.PackStream.Put`, `Data.PackStream.Timestamp`, `Data.PackStream.Generic`, `Data.PackStream.Time`, and `Compat.Binary`).

## 0.1.1.0 - 2026-12-09

### Added
- `Compat.Binary.remaining` helper returning the unread byte count in the input buffer.
- Comprehensive PackStream wire-byte, boundary, and malformed-input regression tests.

### Fixed
- Fixed `TAG_STRING_32` from `0xD3` to `0xD2` per the PackStream specification (previously corrupted strings of 65,536 bytes or longer).
- Fixed 9-tuple `toBinary` emitting list length 8 instead of 9.
- Forced `PsStructure` fields in `NFData Ps` and rejected structures with more than 15 fields when encoding.
- Fixed `PSInteger` `Bounded`, `Num`, `Integral`, and `fromIntegerTry` implementations for the signed 64-bit `[-2^63, 2^63-1]` range.
- Rejected negative sum-type discriminant tags during generic decoding (`Data.PackStream.Generic`).
- Validated declared list and dictionary lengths against remaining input bytes to prevent OOM allocations on truncated or malformed inputs.
- Used `toSizeM` consistently in `putDictionary`.
- Fixed Haddock documentation references and missing coverage.

## 0.1.0.1 - 2026-04-04

### Added
- Added unit and QuickCheck round-trip test suite (no library changes).

## 0.1.0.0 - 2026-03-07

- Initial release
- PackStream binary format encoding and decoding
- Support for all PackStream types: Null, Bool, Integer, Float, String, Bytes, List, Map, Structure
- Persist-based serialization backend
- TextShow instances for all types
