# packstream-bolt

Haskell implementation of the [PackStream v1](https://neo4j.com/docs/bolt/current/packstream/) binary serialization format, used as the wire format by Neo4j's Bolt protocol.

PackStream is similar to [MessagePack](https://msgpack.org/) but adds a `Structure` type for encoding tagged composite objects (nodes, relationships, temporal values, spatial points, etc.).

> **Note:** Most users should depend on [bolty](https://github.com/philippedev101/bolty) instead, which provides a full Neo4j driver. This package is useful when working with the PackStream v1 wire format directly.

## Types

PackStream v1 defines 9 value types, represented by the `Ps` algebraic data type:

| PackStream type | Haskell pattern / constructor | Description |
|---|---|---|
| Null | `PsNull` | Missing or empty value |
| Boolean | `PsBoolean !Bool` | True or false |
| Integer | `PsInteger !Int64` | Signed 64-bit integer |
| Float | `PsFloat !Double` | 64-bit IEEE 754 big-endian float |
| Bytes | `PsBytes !ByteString` | Raw byte array |
| String | `PsString !Text` | UTF-8 text |
| List | `PsList !(Vector Ps)` | Ordered sequence of values |
| Dictionary | `PsDictionary !(HashMap Text Ps)` | Strict key-value map (`Text` keys) |
| Structure | `PsStructure tag fields` | Tagged composite (tag byte + 0 to 15 positional fields) |

Integers use a canonical variable-width encoding: values in `[-16, 127]` fit in a single byte (`TINY_INT`), with `INT_8`, `INT_16`, `INT_32`, and `INT_64` for larger values.

`PsStructure` is a read-only pattern synonym backed by an internal validated wrapper, making it impossible to construct an invalid structure with more than 15 fields. Construct structures using `structure0` through `structure8`, `structFromDict`, or the checked `mkStructure :: Tag -> Vector Ps -> Either PackStreamError Ps`.

## The `PackStream` typeclass

Convert between Haskell types and `Ps` values, or stream straight into a `ByteString.Builder`:

```haskell
class PackStream a where
  toPs      :: a -> Ps
  toBuilder :: a -> Builder
  fromPs    :: Ps -> Either PackStreamError a
```

Built-in instances exist for `Ps`, `Bool`, `Int8`, `Int16`, `Int32`, `Int64`, `Int`, `Word8`, `Word16`, `Word32`, `Double`, strict and lazy `ByteString`, strict and lazy `Text`, `Maybe`, `Vector`, lists, `NonEmpty`, and `HashMap Text`.

`String` intentionally has no `PackStream` instance: use `Data.Text.Text` (or `Data.Text.Lazy.Text`) for UTF-8 strings. Likewise, `Word64`, `Word`, and `Integer` have no total instance because PackStream v1 integers are strictly signed 64-bit (`Int64`). Narrowing integer instances (`Int8`, `Int16`, `Int32`, `Int`, `Word8`, `Word16`, `Word32`) fail with `IntOutOfRange` when a decoded value exceeds the target range.

## Quick start

### Encoding and decoding `Ps` values

```haskell
import Data.PackStream
import qualified Data.HashMap.Strict as HM

-- Encode a dictionary to binary
let ps = PsDictionary $ HM.fromList
      [ ("name", PsString "Alice")
      , ("age",  PsInteger 30)
      ]
let bytes = pack ps  -- :: Data.ByteString.Lazy.ByteString

-- Decode binary back to a Ps value (enforces nesting depth and rejects trailing bytes)
case unpack bytes of
  Right val -> print (val :: Ps)
  Left err  -> putStrLn $ "Decode error: " <> displayException err
```

Use `packBuilder` to compose directly into an outer `Data.ByteString.Builder.Builder` without intermediate `ByteString` allocations, `packEither` / `packEither'` to validate 32-bit wire length limits without throwing exceptions, and `unpackWith` / `unpackWith'` to configure custom `DecodeLimits` (default `dlMaxDepth = 128`).

### Custom types

```haskell
import Data.PackStream
import qualified Data.HashMap.Strict as HM
import Data.Int (Int64)
import Data.Text (Text)

data Person = Person { name :: Text, age :: Int64 }

instance PackStream Person where
  toPs Person{name, age} = PsDictionary $ HM.fromList
    [ ("name", toPs name)
    , ("age",  toPs age)
    ]

  fromPs = withDictionary "Person" $ \m -> do
    name <- lookupRequired "name" m
    age  <- lookupRequired "age" m
    pure (Person name age)
```

### Structures

Structures carry a signature tag byte and 0 to 15 positional fields:

```haskell
import Data.PackStream
import Data.Int (Int64)
import qualified Data.Vector as V

-- A Date structure (tag 0x44) with one field: days since Unix epoch
let date = structure1 0x44 (PsInteger 19737)

-- Define a custom structure type
newtype MyDate = MyDate { days :: Int64 }

instance PackStream MyDate where
  toPs (MyDate d) = structure1 0x44 (toPs d)
  fromPs = withTaggedStructure "MyDate" 0x44 1 $ \fs ->
    MyDate <$> fromPs (fs V.! 0)
```

## Module structure

**Public API:**

- `Data.PackStream` - top-level `pack`/`pack'`/`packBuilder`/`packEither`/`unpack`/`unpack'`/`unpackWith` API, `DecodeLimits`, and re-exports
- `Data.PackStream.Ps` - core `Ps` AST, safe structure constructors, `PackStream` class, and decoding helpers
- `Data.PackStream.Error` - typed `PackStreamError` ADT (`Eq`, `Show`, `Exception`, `NFData`) and `renderPackStreamError`

Wire encoding, decoding, and marker byte constants live in unexposed internal modules (`Data.PackStream.Internal.*`).

## Supported GHC versions

9.6.7, 9.8.4, 9.10.3, 9.12.3, 9.12.4

## License

Apache-2.0
