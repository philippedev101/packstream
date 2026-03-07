# packstream

Haskell implementation of the [PackStream](https://neo4j.com/docs/bolt/current/packstream/) binary serialization format, used as the wire format by Neo4j's BOLT protocol.

PackStream is similar to [MessagePack](https://msgpack.org/) but adds a `Structure` type for encoding typed graph objects (nodes, relationships, temporal values, etc.).

## Types

- `Null`, `Boolean`, `Integer`, `Float`, `String`, `Bytes`
- `List`, `Dictionary` (map)
- `Structure` (tagged type with fields)

## Usage

```haskell
import Data.PackStream.Ps

-- Encoding
let ps = PsDictionary $ fromList
      [ ("name", PsString "Alice")
      , ("age",  PsInteger 30)
      ]

-- Custom types via the PackStream class
instance PackStream MyType where
  toPs   = ...
  fromPs = ...
```

## License

Apache-2.0
