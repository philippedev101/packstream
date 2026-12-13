-- |
-- Module      : Data.PackStream.Ps
-- Description : Core PackStream AST, safe structure constructors, typeclass, and decoding helpers
-- Copyright   : (c) 2023-2026 philippedev101
-- License     : Apache-2.0
--
-- Defines the 'Ps' abstract syntax tree representing all nine PackStream v1
-- value types, safe constructors that enforce the 0..15 structure field limit
-- by construction, the 'PackStream' conversion typeclass, and composable
-- decoding combinators returning @Either 'PackStreamError'@.
module Data.PackStream.Ps
  ( -- * Core AST
    Tag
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
    -- * Safe structure constructors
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
    -- * Encoding helpers
  , putPs
  , validatePsSizes
    -- * Typeclass
  , PackStream (..)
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
import           Data.Bits                        (Bits, toIntegralSized)
import qualified Data.ByteString                  as BS
import qualified Data.ByteString.Builder          as BSB
import qualified Data.ByteString.Lazy             as BL
import qualified Data.HashMap.Strict              as HM
import           Data.Int                         (Int16, Int32, Int64, Int8)
import           Data.Kind                        (Constraint, Type)
import qualified Data.List.NonEmpty               as NE
import           Data.PackStream.Error            (PackStreamError (..))
import           Data.PackStream.Internal.Encode
import           Data.PackStream.Internal.Tags    (hexByteBuilder)
import qualified Data.Text                        as T
import qualified Data.Text.Foreign                as TF
import qualified Data.Text.Lazy                   as TL
import qualified Data.Text.Lazy.Builder           as TLB
import qualified Data.Vector                      as V
import           Data.Word                        (Word16, Word32, Word8)


-- | Structure signature tag byte identifying a domain-specific composite value
-- (for example, Bolt @Node@ @0x4E@ or @Date@ @0x44@).
type Tag :: Type
type Tag = Word8

-- | Internal validated wrapper guaranteeing @0 <= V.length v <= 15@.
type StructFields :: Type
newtype StructFields = StructFields (V.Vector Ps)
  deriving stock (Eq)

instance NFData StructFields where
  rnf (StructFields v) = rnf v

-- | PackStream v1 value AST covering all nine specification types.
--
-- Structure values cannot be constructed directly with the 'PsStructure'
-- pattern synonym because PackStream v1 restricts structures to at most 15
-- fields. Pattern-match on 'PsStructure' as usual, and construct structures
-- using 'mkStructure', 'structure0'..'structure8', or 'structFromDict'.
type Ps :: Type
data Ps
  = PsNull
    -- ^ Missing or empty value (@0xC0@).
  | PsBoolean !Bool
    -- ^ Boolean value (@0xC2@ / @0xC3@).
  | PsInteger {-# UNPACK #-} !Int64
    -- ^ Signed 64-bit integer (@TINY_INT@, @INT_8@, @INT_16@, @INT_32@, @INT_64@).
  | PsFloat {-# UNPACK #-} !Double
    -- ^ 64-bit IEEE 754 floating-point number (@0xC1@).
  | PsBytes !BS.ByteString
    -- ^ Raw byte array (@BYTES_8@, @BYTES_16@, @BYTES_32@).
  | PsString !T.Text
    -- ^ UTF-8 text string (@TINY_STRING@, @STRING_8@, @STRING_16@, @STRING_32@).
  | PsList !(V.Vector Ps)
    -- ^ Ordered sequence of PackStream values (@TINY_LIST@, @LIST_8@, @LIST_16@, @LIST_32@).
  | PsDictionary !(HM.HashMap T.Text Ps)
    -- ^ Key-value map with strict t'Data.Text.Text' keys (@TINY_DICT@, @DICT_8@, @DICT_16@, @DICT_32@).
  | PsStruct {-# UNPACK #-} !Tag !StructFields
  deriving stock (Eq)

-- | Read-only pattern synonym matching a PackStream structure's tag byte and
-- 0..15 positional fields.
--
-- Use 'mkStructure', 'structure0'..'structure8', or 'structFromDict' to
-- construct valid structures.
pattern PsStructure :: Tag -> V.Vector Ps -> Ps
pattern PsStructure tag fields <- PsStruct tag (StructFields fields)

{-# COMPLETE PsNull, PsBoolean, PsInteger, PsFloat, PsBytes, PsString, PsList, PsDictionary, PsStructure #-}

instance Show Ps where
  showsPrec d = \case
    PsNull ->
      showString "PsNull"
    PsBoolean b ->
      showParen (d > 10) $ showString "PsBoolean " . showsPrec 11 b
    PsInteger n ->
      showParen (d > 10) $ showString "PsInteger " . showsPrec 11 n
    PsFloat x ->
      showParen (d > 10) $ showString "PsFloat " . showsPrec 11 x
    PsBytes bs ->
      showParen (d > 10) $ showString "PsBytes " . showsPrec 11 bs
    PsString t ->
      showParen (d > 10) $ showString "PsString " . showsPrec 11 t
    PsList xs ->
      showParen (d > 10) $ showString "PsList " . showsPrec 11 xs
    PsDictionary m ->
      showParen (d > 10) $ showString "PsDictionary " . showsPrec 11 m
    PsStruct tag (StructFields fs) ->
      showParen (d > 10) $
        showString "PsStructure " . showsPrec 11 tag . showChar ' ' . showsPrec 11 fs

instance NFData Ps where
  rnf = \case
    PsNull         -> ()
    PsBoolean b    -> rnf b
    PsInteger n    -> rnf n
    PsFloat x      -> rnf x
    PsBytes bs     -> rnf bs
    PsString t     -> rnf t
    PsList xs      -> rnf xs
    PsDictionary m -> rnf m
    PsStruct t fs  -> rnf t `seq` rnf fs


-- = Safe structure constructors

-- | Construct a 'PsStructure' after validating that the field count is within
-- PackStream v1's 0..15 limit.
--
-- Returns @Left ('StructureTooLarge' n)@ if @V.length fs > 15@.
mkStructure :: Tag -> V.Vector Ps -> Either PackStreamError Ps
mkStructure tag fs
  | V.length fs > 15 = Left (StructureTooLarge (V.length fs))
  | otherwise        = Right (PsStruct tag (StructFields fs))
{-# INLINE mkStructure #-}

-- | Construct a 0-field 'PsStructure'.
structure0 :: Tag -> Ps
structure0 tag = PsStruct tag (StructFields V.empty)
{-# INLINE structure0 #-}

-- | Construct a 1-field 'PsStructure'.
structure1 :: Tag -> Ps -> Ps
structure1 tag a = PsStruct tag (StructFields (V.singleton a))
{-# INLINE structure1 #-}

-- | Construct a 2-field 'PsStructure'.
structure2 :: Tag -> Ps -> Ps -> Ps
structure2 tag a b = PsStruct tag (StructFields (V.fromListN 2 [a, b]))
{-# INLINE structure2 #-}

-- | Construct a 3-field 'PsStructure'.
structure3 :: Tag -> Ps -> Ps -> Ps -> Ps
structure3 tag a b c = PsStruct tag (StructFields (V.fromListN 3 [a, b, c]))
{-# INLINE structure3 #-}

-- | Construct a 4-field 'PsStructure'.
structure4 :: Tag -> Ps -> Ps -> Ps -> Ps -> Ps
structure4 tag a b c d = PsStruct tag (StructFields (V.fromListN 4 [a, b, c, d]))
{-# INLINE structure4 #-}

-- | Construct a 5-field 'PsStructure'.
structure5 :: Tag -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps
structure5 tag a b c d e = PsStruct tag (StructFields (V.fromListN 5 [a, b, c, d, e]))
{-# INLINE structure5 #-}

-- | Construct a 6-field 'PsStructure'.
structure6 :: Tag -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps
structure6 tag a b c d e f = PsStruct tag (StructFields (V.fromListN 6 [a, b, c, d, e, f]))
{-# INLINE structure6 #-}

-- | Construct a 7-field 'PsStructure'.
structure7 :: Tag -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps
structure7 tag a b c d e f g = PsStruct tag (StructFields (V.fromListN 7 [a, b, c, d, e, f, g]))
{-# INLINE structure7 #-}

-- | Construct an 8-field 'PsStructure'.
structure8 :: Tag -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps -> Ps
structure8 tag a b c d e f g h = PsStruct tag (StructFields (V.fromListN 8 [a, b, c, d, e, f, g, h]))
{-# INLINE structure8 #-}

-- | Construct a 1-field 'PsStructure' wrapping a 'PsDictionary'.
structFromDict :: Tag -> HM.HashMap T.Text Ps -> Ps
structFromDict tag m = structure1 tag (PsDictionary m)
{-# INLINE structFromDict #-}


-- = Wire encoding and size validation

-- | Encode a 'Ps' value directly to a PackStream v1 t'Data.ByteString.Builder.Builder'.
putPs :: Ps -> BSB.Builder
putPs = \case
  PsNull ->
    putNull
  PsBoolean b ->
    putBool b
  PsInteger n ->
    putInt64 n
  PsFloat d ->
    putDouble d
  PsBytes bs ->
    putBytes bs
  PsString t ->
    putText t
  PsList xs ->
    putListHeader (V.length xs) <> V.foldr (\x acc -> putPs x <> acc) mempty xs
  PsDictionary m ->
    putDictHeader (HM.size m) <> HM.foldrWithKey (\k v acc -> putText k <> putPs v <> acc) mempty m
  PsStruct tag (StructFields fs) ->
    putStructHeader tag (V.length fs) <> V.foldr (\x acc -> putPs x <> acc) mempty fs

-- | Validate that every byte array, string, dictionary key, list, and
-- dictionary inside a 'Ps' tree satisfies PackStream v1's 32-bit length limit
-- (@2^32 - 1@).
validatePsSizes :: Ps -> Either PackStreamError ()
validatePsSizes = \case
  PsNull ->
    Right ()
  PsBoolean _ ->
    Right ()
  PsInteger _ ->
    Right ()
  PsFloat _ ->
    Right ()
  PsBytes bs
    | exceedsPackStreamSize (BS.length bs) ->
        Left (SizeLimitExceeded "PsBytes" (fromIntegral (BS.length bs)))
    | otherwise ->
        Right ()
  PsString t
    | exceedsPackStreamSize (TF.lengthWord8 t) ->
        Left (SizeLimitExceeded "PsString" (fromIntegral (TF.lengthWord8 t)))
    | otherwise ->
        Right ()
  PsList xs
    | exceedsPackStreamSize (V.length xs) ->
        Left (SizeLimitExceeded "PsList" (fromIntegral (V.length xs)))
    | otherwise ->
        V.mapM_ validatePsSizes xs
  PsDictionary m
    | exceedsPackStreamSize (HM.size m) ->
        Left (SizeLimitExceeded "PsDictionary" (fromIntegral (HM.size m)))
    | otherwise ->
        HM.foldlWithKey' checkEntry (Right ()) m
  PsStruct _ (StructFields fs) ->
    V.mapM_ validatePsSizes fs
  where
    checkEntry :: Either PackStreamError () -> T.Text -> Ps -> Either PackStreamError ()
    checkEntry (Left err) _ _ = Left err
    checkEntry (Right ()) k v
      | exceedsPackStreamSize (TF.lengthWord8 k) =
          Left (SizeLimitExceeded "PsString" (fromIntegral (TF.lengthWord8 k)))
      | otherwise =
          validatePsSizes v


-- = PackStream typeclass

-- | Conversion between Haskell values and PackStream v1 values.
--
-- Built-in instances exist for 'Ps', 'Bool', 'Int8', 'Int16', 'Int32',
-- 'Int64', 'Int', 'Word8', 'Word16', 'Word32', 'Double', strict and lazy
-- t'Data.ByteString.ByteString', strict and lazy t'Data.Text.Text', 'Maybe',
-- t'Data.Vector.Vector', lists, t'Data.List.NonEmpty.NonEmpty', and strict
-- t'Data.HashMap.Strict.HashMap' with t'Data.Text.Text' keys.
--
-- Note that 'String' intentionally has no 'PackStream' instance; use strict
-- t'Data.Text.Text' or lazy t'Data.Text.Lazy.Text' for UTF-8 strings. Likewise,
-- @Word64@, 'Word', and 'Integer' have no total instance because PackStream v1
-- integers are strictly signed 64-bit ('Int64').
--
-- ==== Class law
--
-- Any custom 'toBuilder' override must emit the exact same wire bytes as
-- @'putPs' . 'toPs'@ so that @pack@, @packBuilder@, and @packEither@ in
-- "Data.PackStream" always agree.
type PackStream :: Type -> Constraint
class PackStream a where
  -- | Convert a value to its 'Ps' AST representation.
  toPs :: a -> Ps

  -- | Encode a value directly to a PackStream v1 t'Data.ByteString.Builder.Builder'.
  --
  -- Defaults to @'putPs' . 'toPs'@. Instances override this to stream straight
  -- to the builder without allocating an intermediate 'Ps' tree.
  toBuilder :: a -> BSB.Builder
  toBuilder = putPs . toPs

  -- | Decode a value from its 'Ps' AST representation.
  fromPs :: Ps -> Either PackStreamError a

instance PackStream Ps where
  toPs      = id
  toBuilder = putPs
  fromPs    = Right

instance PackStream Bool where
  toPs      = PsBoolean
  toBuilder = putBool
  fromPs    = withBoolean "Bool" Right

instance PackStream Int64 where
  toPs      = PsInteger
  toBuilder = putInt64
  fromPs    = withInteger "Int64" Right

instance PackStream Int8 where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Int8"

instance PackStream Int16 where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Int16"

instance PackStream Int32 where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Int32"

instance PackStream Int where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Int"

instance PackStream Word8 where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Word8"

instance PackStream Word16 where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Word16"

instance PackStream Word32 where
  toPs      = PsInteger . fromIntegral
  toBuilder = putInt64 . fromIntegral
  fromPs    = fromPsIntegral "Word32"

instance PackStream Double where
  toPs      = PsFloat
  toBuilder = putDouble
  fromPs    = withFloat "Double" Right

instance PackStream BS.ByteString where
  toPs      = PsBytes
  toBuilder = putBytes
  fromPs    = withBytes "ByteString" Right

instance PackStream BL.ByteString where
  toPs      = PsBytes . BL.toStrict
  toBuilder = putLazyBytes
  fromPs    = withBytes "Lazy ByteString" (Right . BL.fromStrict)

instance PackStream T.Text where
  toPs      = PsString
  toBuilder = putText
  fromPs    = withString "Text" Right

instance PackStream TL.Text where
  toPs      = PsString . TL.toStrict
  toBuilder = putLazyText
  fromPs    = withString "Lazy Text" (Right . TL.fromStrict)

-- | Maps 'Nothing' to 'PsNull' and @'Just' a@ to @'toPs' a@.
-- Note that nested @Maybe (Maybe a)@ collapses @Just Nothing@ to 'PsNull',
-- and @Maybe Ps@ collapses @Just PsNull@ to 'Nothing' on decode.
instance PackStream a => PackStream (Maybe a) where
  toPs      = maybe PsNull toPs
  toBuilder = maybe putNull toBuilder
  fromPs PsNull = Right Nothing
  fromPs ps     = Just <$> fromPs ps

instance PackStream a => PackStream (V.Vector a) where
  toPs      = PsList . V.map toPs
  toBuilder v = putListHeader (V.length v) <> V.foldr (\x acc -> toBuilder x <> acc) mempty v
  fromPs    = withList "Vector" (V.mapM fromPs)

instance PackStream a => PackStream [a] where
  toPs      = PsList . V.fromList . map toPs
  toBuilder xs = putListHeader (length xs) <> foldr (\x acc -> toBuilder x <> acc) mempty xs
  fromPs    = withList "List" (traverse fromPs . V.toList)

instance PackStream a => PackStream (NE.NonEmpty a) where
  toPs (x NE.:| xs) = PsList (V.fromList (toPs x : map toPs xs))
  toBuilder (x NE.:| xs) =
    putListHeader (1 + length xs)
      <> toBuilder x
      <> foldr (\y acc -> toBuilder y <> acc) mempty xs
  fromPs = withList "NonEmpty" $ \v ->
    case V.toList v of
      []     -> Left (DecodeFailure "expected non-empty PsList, got empty PsList")
      x : xs -> (NE.:|) <$> fromPs x <*> traverse fromPs xs

instance PackStream v => PackStream (HM.HashMap T.Text v) where
  toPs = PsDictionary . HM.map toPs
  toBuilder m =
    putDictHeader (HM.size m)
      <> HM.foldrWithKey (\k v acc -> putText k <> toBuilder v <> acc) mempty m
  fromPs = withDictionary "HashMap" $
    HM.foldlWithKey' decodeEntry (Right HM.empty)
    where
      decodeEntry
        :: Either PackStreamError (HM.HashMap T.Text v)
        -> T.Text
        -> Ps
        -> Either PackStreamError (HM.HashMap T.Text v)
      decodeEntry (Left err) _ _ = Left err
      decodeEntry (Right !hm) k ps = case fromPs ps of
        Left err -> Left err
        Right !v -> Right (HM.insert k v hm)


-- = Decoding helpers

fromPsIntegral :: (Integral a, Bits a) => T.Text -> Ps -> Either PackStreamError a
fromPsIntegral targetName = withInteger targetName $ \n ->
  case toIntegralSized n of
    Just !v -> Right v
    Nothing -> Left (IntOutOfRange n targetName)
{-# INLINE fromPsIntegral #-}

-- | Concise type summary of a 'Ps' value suitable for error messages and logs.
-- Never includes raw payload contents.
psTypeName :: Ps -> T.Text
psTypeName = \case
  PsNull         -> "PsNull"
  PsBoolean _    -> "PsBoolean"
  PsInteger _    -> "PsInteger"
  PsFloat _      -> "PsFloat"
  PsBytes _      -> "PsBytes"
  PsString _     -> "PsString"
  PsList _       -> "PsList"
  PsDictionary _ -> "PsDictionary"
  PsStruct tag _ ->
    TL.toStrict (TLB.toLazyText ("PsStructure(" <> hexByteBuilder tag <> ")"))

-- | Fail with a 'TypeMismatch' describing the expected type and the actual
-- 'Ps' constructor summary.
typeMismatch :: T.Text -> Ps -> Either PackStreamError a
typeMismatch expected actual = Left (TypeMismatch expected (psTypeName actual))
{-# INLINE typeMismatch #-}

-- | Expect 'PsNull', returning the given result or failing with 'TypeMismatch'.
withNull :: T.Text -> Either PackStreamError a -> Ps -> Either PackStreamError a
withNull _        ok PsNull = ok
withNull expected _  other  = typeMismatch expected other
{-# INLINE withNull #-}

-- | Expect 'PsBoolean' and pass the unwrapped 'Bool' to the continuation.
withBoolean :: T.Text -> (Bool -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withBoolean _        f (PsBoolean b) = f b
withBoolean expected _ other         = typeMismatch expected other
{-# INLINE withBoolean #-}

-- | Expect 'PsInteger' and pass the unwrapped 'Int64' to the continuation.
withInteger :: T.Text -> (Int64 -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withInteger _        f (PsInteger n) = f n
withInteger expected _ other         = typeMismatch expected other
{-# INLINE withInteger #-}

-- | Expect 'PsFloat' and pass the unwrapped 'Double' to the continuation.
withFloat :: T.Text -> (Double -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withFloat _        f (PsFloat d) = f d
withFloat expected _ other       = typeMismatch expected other
{-# INLINE withFloat #-}

-- | Expect 'PsBytes' and pass the unwrapped t'Data.ByteString.ByteString' to the continuation.
withBytes :: T.Text -> (BS.ByteString -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withBytes _        f (PsBytes bs) = f bs
withBytes expected _ other        = typeMismatch expected other
{-# INLINE withBytes #-}

-- | Expect 'PsString' and pass the unwrapped t'Data.Text.Text' to the continuation.
withString :: T.Text -> (T.Text -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withString _        f (PsString t) = f t
withString expected _ other        = typeMismatch expected other
{-# INLINE withString #-}

-- | Expect 'PsList' and pass the unwrapped t'Data.Vector.Vector' to the continuation.
withList :: T.Text -> (V.Vector Ps -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withList _        f (PsList xs) = f xs
withList expected _ other       = typeMismatch expected other
{-# INLINE withList #-}

-- | Expect 'PsDictionary' and pass the unwrapped strict t'Data.HashMap.Strict.HashMap' to the continuation.
withDictionary :: T.Text -> (HM.HashMap T.Text Ps -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withDictionary _        f (PsDictionary m) = f m
withDictionary expected _ other            = typeMismatch expected other
{-# INLINE withDictionary #-}

-- | Expect any 'PsStructure' and pass its 'Tag' and field vector to the continuation.
withStructure :: T.Text -> (Tag -> V.Vector Ps -> Either PackStreamError a) -> Ps -> Either PackStreamError a
withStructure _        f (PsStruct tag (StructFields fs)) = f tag fs
withStructure expected _ other                            = typeMismatch expected other
{-# INLINE withStructure #-}

-- | Expect a 'PsStructure' with an exact 'Tag' and exact field count.
--
-- Fails with 'TypeMismatch' when the value is not a structure or carries a
-- different tag byte, and with 'StructureArityMismatch' when the tag matches
-- but the field count differs.
withTaggedStructure
  :: T.Text
  -> Tag
  -> Int
  -> (V.Vector Ps -> Either PackStreamError a)
  -> Ps
  -> Either PackStreamError a
withTaggedStructure expected expectedTag expectedArity f = \case
  PsStruct tag (StructFields fs)
    | tag == expectedTag ->
        let !actual = V.length fs
        in if actual == expectedArity
             then f fs
             else Left (StructureArityMismatch tag expectedArity actual)
  other -> typeMismatch expected other
{-# INLINE withTaggedStructure #-}

-- | Look up a required key in a PackStream dictionary and decode its value.
-- Fails with 'MissingKey' if the key is absent.
lookupRequired :: PackStream a => T.Text -> HM.HashMap T.Text Ps -> Either PackStreamError a
lookupRequired key m = case HM.lookup key m of
  Nothing -> Left (MissingKey key)
  Just v  -> fromPs v
{-# INLINE lookupRequired #-}

-- | Look up an optional key in a PackStream dictionary.
-- Returns @Right Nothing@ when the key is absent or mapped to 'PsNull', and
-- decodes the value with 'fromPs' otherwise.
lookupOptional :: PackStream a => T.Text -> HM.HashMap T.Text Ps -> Either PackStreamError (Maybe a)
lookupOptional key m = case HM.lookup key m of
  Nothing     -> Right Nothing
  Just PsNull -> Right Nothing
  Just v      -> Just <$> fromPs v
{-# INLINE lookupOptional #-}

-- | Decode the sole field of a 1-field structure, failing with
-- 'StructureArityMismatch' if the field count is not 1.
decodeField1 :: PackStream a => Tag -> V.Vector Ps -> Either PackStreamError a
decodeField1 tag fs = case V.length fs of
  1 -> fromPs (V.unsafeIndex fs 0)
  n -> Left (StructureArityMismatch tag 1 n)
{-# INLINE decodeField1 #-}
