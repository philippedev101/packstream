# Changelog for `packstream-bolt`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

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
