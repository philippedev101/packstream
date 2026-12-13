{-# LANGUAGE PatternSynonyms #-}
module Main where

import           Test.Sandwich

import           Control.Exception                (ArithException(..), ErrorCall, evaluate, try)
import           Control.Monad                    (forM_)
import           Control.Monad.IO.Class           (liftIO)
import           Data.Int                         (Int64)
import           Data.Kind                        (Type)
import           Data.Word                        (Word8)
import qualified Data.ByteString                  as BS
import qualified Data.HashMap.Lazy                as H
import qualified Data.Text                        as T
import qualified Data.Vector                      as V
import           GHC.Generics                     (Generic)

import           Compat.Prelude                   (rnf)
import           Data.PackStream                  (pack, unpack, pack', unpack', PackStream(..))
import           Data.PackStream.Generic          (GenericPackStream(..))
import           Data.PackStream.Ps               (Ps(..))
import qualified Data.PackStream.Result           as R
import           Data.PackStream.Integer          (PSInteger, ToPSInteger(..), FromPSInteger(..), fromIntegerTry)
import           Data.PackStream.Tags             (pattern TAG_STRING_8, pattern TAG_STRING_16, pattern TAG_STRING_32)
import           Data.PackStream.Time             ()
import qualified Data.Time.Calendar               as TimeCal
import qualified Data.Time.Clock                  as TimeClock
import qualified Data.Time.LocalTime              as TimeLT
import           Test.QuickCheck                  (Arbitrary(..), Gen, oneof,
                                                   quickCheckWithResult, stdArgs, maxSuccess,
                                                   isSuccess, chooseInt)
import qualified Test.QuickCheck                  as QC


type SampleSum :: Type
data SampleSum = SumA | SumB Int64
  deriving stock (Show, Eq, Generic)

instance PackStream SampleSum where
  toPs = toPs . GenericPackStream
  fromPs ps = (\(GenericPackStream x) -> x) <$> fromPs ps


-- = Helpers

-- | Like 'listOf' but keeps the size small to avoid deep nesting.
listOfSmall :: Gen a -> Gen [a]
listOfSmall g = do
  n <- chooseInt (0, 3)
  sequence (replicate n g)

-- | Generate a finite (non-NaN, non-Infinite) Double.
arbitraryFiniteDouble :: Gen Double
arbitraryFiniteDouble = do
  d <- arbitrary
  pure $ if isNaN d || isInfinite d then 0.0 else d

-- | Arbitrary Ps value (no PsStructure — tag namespace is application-defined).
instance Arbitrary Ps where
  arbitrary = oneof
    [ pure PsNull
    , PsBoolean <$> arbitrary
    , PsInteger . toPSInteger <$> (arbitrary :: Gen Int64)
    , PsFloat <$> arbitraryFiniteDouble
    , PsString . T.pack <$> arbitrary
    , PsBytes . BS.pack <$> arbitrary
    , PsList . V.fromList <$> listOfSmall arbitrary
    , PsDictionary . H.fromList <$> listOfSmall ((,) <$> (T.pack <$> arbitrary) <*> arbitrary)
    ]

-- | Assert a QuickCheck result, failing the sandwich test on property failure.
assertQC :: QC.Result -> IO ()
assertQC r
  | isSuccess r = pure ()
  | otherwise   = expectationFailure $ "QuickCheck: " <> show r


-- = Unit tests: PackStream round-trips

packstreamRoundTripTests :: TopSpec
packstreamRoundTripTests = describe "PackStream round-trips" $ do
  it "round-trips PsNull" $ do
    unpack (pack PsNull) `shouldBe` Right PsNull

  it "round-trips PsBoolean True" $ do
    unpack (pack (PsBoolean True)) `shouldBe` Right (PsBoolean True)

  it "round-trips PsBoolean False" $ do
    unpack (pack (PsBoolean False)) `shouldBe` Right (PsBoolean False)

  it "round-trips PsInteger small" $ do
    unpack (pack (PsInteger 42)) `shouldBe` Right (PsInteger 42)

  it "round-trips PsInteger negative" $ do
    unpack (pack (PsInteger (-100))) `shouldBe` Right (PsInteger (-100))

  it "round-trips PsInteger zero" $ do
    unpack (pack (PsInteger 0)) `shouldBe` Right (PsInteger 0)

  it "round-trips PsFloat" $ do
    unpack (pack (PsFloat 3.14)) `shouldBe` Right (PsFloat 3.14)

  it "round-trips PsString" $ do
    unpack (pack (PsString "hello world")) `shouldBe` Right (PsString "hello world")

  it "round-trips PsString empty" $ do
    unpack (pack (PsString "")) `shouldBe` Right (PsString "")

  it "round-trips PsString unicode" $ do
    unpack (pack (PsString "\x1F600 emoji")) `shouldBe` Right (PsString "\x1F600 emoji")

  it "round-trips PsList empty" $ do
    unpack (pack (PsList V.empty)) `shouldBe` Right (PsList V.empty)

  it "round-trips PsList with values" $ do
    let v = PsList $ V.fromList [PsInteger 1, PsString "two", PsBoolean True]
    unpack (pack v) `shouldBe` Right v

  it "round-trips PsDictionary empty" $ do
    unpack (pack (PsDictionary H.empty)) `shouldBe` Right (PsDictionary H.empty)

  it "round-trips PsDictionary with entries" $ do
    let d = PsDictionary $ H.fromList [("key", PsString "value"), ("num", PsInteger 42)]
    unpack (pack d) `shouldBe` Right d

  it "round-trips nested structures" $ do
    let nested = PsList $ V.fromList
          [ PsDictionary $ H.fromList [("a", PsInteger 1)]
          , PsList $ V.fromList [PsNull, PsBoolean False]
          ]
    unpack (pack nested) `shouldBe` Right nested

  -- Integer range boundary tests
  it "round-trips PsInteger tiny positive (127)" $ do
    unpack (pack (PsInteger 127)) `shouldBe` Right (PsInteger 127)

  it "round-trips PsInteger tiny negative (-16)" $ do
    unpack (pack (PsInteger (-16))) `shouldBe` Right (PsInteger (-16))

  it "round-trips PsInteger INT_8 range (128)" $ do
    unpack (pack (PsInteger 128)) `shouldBe` Right (PsInteger 128)

  it "round-trips PsInteger INT_8 range (-128)" $ do
    unpack (pack (PsInteger (-128))) `shouldBe` Right (PsInteger (-128))

  it "round-trips PsInteger INT_16 range (1000)" $ do
    unpack (pack (PsInteger 1000)) `shouldBe` Right (PsInteger 1000)

  it "round-trips PsInteger INT_32 range (100000)" $ do
    unpack (pack (PsInteger 100000)) `shouldBe` Right (PsInteger 100000)

  it "round-trips PsInteger INT_64 range (maxBound)" $ do
    let big = PsInteger 9223372036854775807
    unpack (pack big) `shouldBe` Right big

  it "round-trips PsInteger INT_64 range (minBound)" $ do
    let small = PsInteger (-9223372036854775808)
    unpack (pack small) `shouldBe` Right small

  -- Bytes tests
  it "round-trips PsBytes empty" $ do
    unpack (pack (PsBytes "")) `shouldBe` Right (PsBytes "")

  it "round-trips PsBytes with data" $ do
    let bs = PsBytes "\x00\x01\x02\xFF"
    unpack (pack bs) `shouldBe` Right bs

  -- Structure tests
  it "round-trips PsStructure empty fields" $ do
    let s = PsStructure 0x01 V.empty
    unpack (pack s) `shouldBe` Right s

  it "round-trips PsStructure with one field" $ do
    let s = PsStructure 0x01 $ V.singleton $ PsDictionary $ H.fromList
              [("user_agent", PsString "bolty/2.0"), ("scheme", PsString "none")]
    unpack (pack s) `shouldBe` Right s

  it "round-trips PsStructure with multiple fields" $ do
    let s = PsStructure 0x4E $ V.fromList
              [ PsInteger 1
              , PsList (V.fromList [PsString "Person"])
              , PsDictionary (H.fromList [("name", PsString "Alice")])
              , PsString "4:abc:1"
              ]
    unpack (pack s) `shouldBe` Right s

  -- Larger collection tests
  it "round-trips PsList with 16 elements (LIST_8)" $ do
    let v = PsList $ V.fromList [PsInteger (fromIntegral i) | i <- [0..15 :: Int]]
    unpack (pack v) `shouldBe` Right v

  it "round-trips Text via PackStream class" $ do
    let txt = "hello" :: T.Text
    unpack (pack txt) `shouldBe` Right (PsString txt)

  it "round-trips Bool via PackStream class" $ do
    unpack (pack True) `shouldBe` Right (PsBoolean True)


-- = QuickCheck property tests

quickcheckTests :: TopSpec
quickcheckTests = describe "QuickCheck: pack/unpack round-trip" $ do

  it "Ps round-trips through pack/unpack (1000 cases)" $ do
    r <- liftIO $ quickCheckWithResult stdArgs { maxSuccess = 1000 } $ \(ps :: Ps) ->
      unpack (pack ps) == Right ps
    liftIO $ assertQC r


-- = Wire-byte tests against PackStream v1 specification

wireByteTests :: TopSpec
wireByteTests = describe "PackStream v1 wire-byte specification" $ do

  describe "Null and Boolean" $ do
    it "PsNull encodes to 0xC0" $ do
      pack' PsNull `shouldBe` BS.pack [0xC0]
      unpack' (BS.pack [0xC0]) `shouldBe` Right PsNull

    it "PsBoolean False encodes to 0xC2" $ do
      pack' (PsBoolean False) `shouldBe` BS.pack [0xC2]
      unpack' (BS.pack [0xC2]) `shouldBe` Right (PsBoolean False)

    it "PsBoolean True encodes to 0xC3" $ do
      pack' (PsBoolean True) `shouldBe` BS.pack [0xC3]
      unpack' (BS.pack [0xC3]) `shouldBe` Right (PsBoolean True)

  describe "Integers (all 5 width tiers + boundaries)" $ do
    it "TINY_INT: -16, -1, 0, 42, 127" $ do
      pack' (PsInteger (-16)) `shouldBe` BS.pack [0xF0]
      pack' (PsInteger (-1))  `shouldBe` BS.pack [0xFF]
      pack' (PsInteger 0)     `shouldBe` BS.pack [0x00]
      pack' (PsInteger 42)    `shouldBe` BS.pack [0x2A]
      pack' (PsInteger 127)   `shouldBe` BS.pack [0x7F]
      unpack' (BS.pack [0xF0]) `shouldBe` Right (PsInteger (-16))
      unpack' (BS.pack [0xFF]) `shouldBe` Right (PsInteger (-1))
      unpack' (BS.pack [0x00]) `shouldBe` Right (PsInteger 0)
      unpack' (BS.pack [0x7F]) `shouldBe` Right (PsInteger 127)

    it "INT_8 (0xC8): -128 and -17" $ do
      pack' (PsInteger (-17))  `shouldBe` BS.pack [0xC8, 0xEF]
      pack' (PsInteger (-128)) `shouldBe` BS.pack [0xC8, 0x80]
      unpack' (BS.pack [0xC8, 0xEF]) `shouldBe` Right (PsInteger (-17))
      unpack' (BS.pack [0xC8, 0x80]) `shouldBe` Right (PsInteger (-128))

    it "INT_16 (0xC9): -32768, -129, 128, 32767" $ do
      pack' (PsInteger (-129))   `shouldBe` BS.pack [0xC9, 0xFF, 0x7F]
      pack' (PsInteger (-32768)) `shouldBe` BS.pack [0xC9, 0x80, 0x00]
      pack' (PsInteger 128)      `shouldBe` BS.pack [0xC9, 0x00, 0x80]
      pack' (PsInteger 32767)    `shouldBe` BS.pack [0xC9, 0x7F, 0xFF]
      unpack' (BS.pack [0xC9, 0x00, 0x80]) `shouldBe` Right (PsInteger 128)
      unpack' (BS.pack [0xC9, 0x80, 0x00]) `shouldBe` Right (PsInteger (-32768))

    it "INT_32 (0xCA): -2147483648, -32769, 32768, 2147483647" $ do
      pack' (PsInteger (-32769))      `shouldBe` BS.pack [0xCA, 0xFF, 0xFF, 0x7F, 0xFF]
      pack' (PsInteger (-2147483648)) `shouldBe` BS.pack [0xCA, 0x80, 0x00, 0x00, 0x00]
      pack' (PsInteger 32768)         `shouldBe` BS.pack [0xCA, 0x00, 0x00, 0x80, 0x00]
      pack' (PsInteger 2147483647)    `shouldBe` BS.pack [0xCA, 0x7F, 0xFF, 0xFF, 0xFF]
      unpack' (BS.pack [0xCA, 0x7F, 0xFF, 0xFF, 0xFF]) `shouldBe` Right (PsInteger 2147483647)
      unpack' (BS.pack [0xCA, 0x80, 0x00, 0x00, 0x00]) `shouldBe` Right (PsInteger (-2147483648))

    it "INT_64 (0xCB): minBound, -2147483649, 2147483648, maxBound" $ do
      pack' (PsInteger (-2147483649)) `shouldBe` BS.pack [0xCB, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F, 0xFF, 0xFF, 0xFF]
      pack' (PsInteger 2147483648)    `shouldBe` BS.pack [0xCB, 0x00, 0x00, 0x00, 0x00, 0x80, 0x00, 0x00, 0x00]
      pack' (PsInteger minBound)      `shouldBe` BS.pack [0xCB, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsInteger maxBound)      `shouldBe` BS.pack [0xCB, 0x7F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]
      unpack' (BS.pack [0xCB, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsInteger minBound)
      unpack' (BS.pack [0xCB, 0x7F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]) `shouldBe` Right (PsInteger maxBound)

  describe "Floats (0xC1 IEEE 754 big-endian)" $ do
    it "encodes 0.0, 1.5, -1.0 with exact IEEE 754 bytes" $ do
      pack' (PsFloat 0.0)   `shouldBe` BS.pack [0xC1, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsFloat 1.5)   `shouldBe` BS.pack [0xC1, 0x3F, 0xF8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsFloat (-1.0)) `shouldBe` BS.pack [0xC1, 0xBF, 0xF0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      unpack' (BS.pack [0xC1, 0x3F, 0xF8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsFloat 1.5)

    it "round-trips +Infinity and -Infinity" $ do
      unpack' (pack' (PsFloat (1 / 0)))      `shouldBe` Right (PsFloat (1 / 0))
      unpack' (pack' (PsFloat ((-1) / 0)))   `shouldBe` Right (PsFloat ((-1) / 0))

  describe "Strings (TINY_STRING, STRING_8, STRING_16, STRING_32 = 0xD2)" $ do
    it "tag constants match PackStream v1 spec (0xD0, 0xD1, 0xD2)" $ do
      (TAG_STRING_8 :: Word8)  `shouldBe` 0xD0
      (TAG_STRING_16 :: Word8) `shouldBe` 0xD1
      (TAG_STRING_32 :: Word8) `shouldBe` 0xD2

    it "TINY_STRING (0x80..0x8F) for 0 and 15 bytes" $ do
      pack' (PsString "") `shouldBe` BS.pack [0x80]
      let s15 = T.replicate 15 "a"
          bs15 = pack' (PsString s15)
      BS.head bs15 `shouldBe` 0x8F
      BS.length bs15 `shouldBe` 16
      unpack' bs15 `shouldBe` Right (PsString s15)

    it "STRING_8 (0xD0) for 16 and 255 bytes" $ do
      let s16 = T.replicate 16 "a"
          bs16 = pack' (PsString s16)
      BS.take 2 bs16 `shouldBe` BS.pack [0xD0, 0x10]
      BS.length bs16 `shouldBe` 18
      unpack' bs16 `shouldBe` Right (PsString s16)

      let s255 = T.replicate 255 "b"
          bs255 = pack' (PsString s255)
      BS.take 2 bs255 `shouldBe` BS.pack [0xD0, 0xFF]
      BS.length bs255 `shouldBe` 257
      unpack' bs255 `shouldBe` Right (PsString s255)

    it "STRING_16 (0xD1) for 256 and 65,535 bytes" $ do
      let s256 = T.replicate 256 "c"
          bs256 = pack' (PsString s256)
      BS.take 3 bs256 `shouldBe` BS.pack [0xD1, 0x01, 0x00]
      BS.length bs256 `shouldBe` 259
      unpack' bs256 `shouldBe` Right (PsString s256)

      let s65535 = T.replicate 65535 "d"
          bs65535 = pack' (PsString s65535)
      BS.take 3 bs65535 `shouldBe` BS.pack [0xD1, 0xFF, 0xFF]
      BS.length bs65535 `shouldBe` 65538
      unpack' bs65535 `shouldBe` Right (PsString s65535)

    it "STRING_32 (0xD2, NOT 0xD3) for 65,536 and 100,000 bytes" $ do
      let s65536 = T.replicate 65536 "e"
          bs65536 = pack' (PsString s65536)
      BS.take 5 bs65536 `shouldBe` BS.pack [0xD2, 0x00, 0x01, 0x00, 0x00]
      BS.length bs65536 `shouldBe` 65541
      unpack' bs65536 `shouldBe` Right (PsString s65536)

      let s100k = T.replicate 100000 "f"
          bs100k = pack' (PsString s100k)
      BS.take 5 bs100k `shouldBe` BS.pack [0xD2, 0x00, 0x01, 0x86, 0xA0]
      BS.length bs100k `shouldBe` 100005
      unpack' bs100k `shouldBe` Right (PsString s100k)

    it "decodes hand-crafted STRING_32 (0xD2) and rejects reserved 0xD3" $ do
      let handCrafted = BS.pack [0xD2, 0x00, 0x00, 0x00, 0x05] <> "hello"
      unpack' handCrafted `shouldBe` Right (PsString "hello")
      let bad0xD3 = BS.pack [0xD3, 0x00, 0x00, 0x00, 0x05] <> "hello"
      case (unpack' bad0xD3 :: Either T.Text Ps) of
        Left _  -> pure ()
        Right v -> expectationFailure $ "0xD3 is reserved and must fail, got: " <> show v

    it "uses UTF-8 byte length (not character count) for multi-byte strings" $ do
      -- 5 emoji characters = 20 UTF-8 bytes -> STRING_8 (0xD0 0x14), not TINY_STRING
      let emojis = T.replicate 5 "\x1F600"
          encoded = pack' (PsString emojis)
      BS.take 2 encoded `shouldBe` BS.pack [0xD0, 20]
      unpack' encoded `shouldBe` Right (PsString emojis)

    it "rejects invalid UTF-8 bytes in string" $ do
      let invalidUtf8 = BS.pack [0x82, 0xFF, 0xFE]
      case (unpack' invalidUtf8 :: Either T.Text Ps) of
        Left _  -> pure ()
        Right v -> expectationFailure $ "Expected UTF-8 error, got: " <> show v

  describe "Bytes (BYTES_8 = 0xCC, BYTES_16 = 0xCD, BYTES_32 = 0xCE)" $ do
    it "BYTES_8 (0xCC) for 0 and 255 bytes" $ do
      pack' (PsBytes BS.empty) `shouldBe` BS.pack [0xCC, 0x00]
      let b255 = BS.replicate 255 0xAB
          enc255 = pack' (PsBytes b255)
      BS.take 2 enc255 `shouldBe` BS.pack [0xCC, 0xFF]
      unpack' enc255 `shouldBe` Right (PsBytes b255)

    it "BYTES_16 (0xCD) for 256 and 65,535 bytes" $ do
      let b256 = BS.replicate 256 0xCD
          enc256 = pack' (PsBytes b256)
      BS.take 3 enc256 `shouldBe` BS.pack [0xCD, 0x01, 0x00]
      unpack' enc256 `shouldBe` Right (PsBytes b256)

      let b65535 = BS.replicate 65535 0xEF
          enc65535 = pack' (PsBytes b65535)
      BS.take 3 enc65535 `shouldBe` BS.pack [0xCD, 0xFF, 0xFF]
      unpack' enc65535 `shouldBe` Right (PsBytes b65535)

    it "BYTES_32 (0xCE) for 65,536 bytes" $ do
      let b65536 = BS.replicate 65536 0x42
          enc65536 = pack' (PsBytes b65536)
      BS.take 5 enc65536 `shouldBe` BS.pack [0xCE, 0x00, 0x01, 0x00, 0x00]
      BS.length enc65536 `shouldBe` 65541
      unpack' enc65536 `shouldBe` Right (PsBytes b65536)

  describe "Lists (TINY_LIST, LIST_8 = 0xD4, LIST_16 = 0xD5, LIST_32 = 0xD6)" $ do
    it "TINY_LIST (0x90..0x9F) for 0 and 15 elements" $ do
      pack' (PsList V.empty) `shouldBe` BS.pack [0x90]
      let l15 = PsList (V.replicate 15 PsNull)
          enc15 = pack' l15
      BS.head enc15 `shouldBe` 0x9F
      unpack' enc15 `shouldBe` Right l15

    it "LIST_8 (0xD4) for 16 and 255 elements" $ do
      let l16 = PsList (V.replicate 16 PsNull)
          enc16 = pack' l16
      BS.take 2 enc16 `shouldBe` BS.pack [0xD4, 0x10]
      unpack' enc16 `shouldBe` Right l16

      let l255 = PsList (V.replicate 255 PsNull)
          enc255 = pack' l255
      BS.take 2 enc255 `shouldBe` BS.pack [0xD4, 0xFF]
      unpack' enc255 `shouldBe` Right l255

    it "LIST_16 (0xD5) for 256 and 65,535 elements" $ do
      let l256 = PsList (V.replicate 256 PsNull)
          enc256 = pack' l256
      BS.take 3 enc256 `shouldBe` BS.pack [0xD5, 0x01, 0x00]
      unpack' enc256 `shouldBe` Right l256

      let l65535 = PsList (V.replicate 65535 PsNull)
          enc65535 = pack' l65535
      BS.take 3 enc65535 `shouldBe` BS.pack [0xD5, 0xFF, 0xFF]
      unpack' enc65535 `shouldBe` Right l65535

    it "LIST_32 (0xD6) for 65,536 elements" $ do
      let l65536 = PsList (V.replicate 65536 PsNull)
          enc65536 = pack' l65536
      BS.take 5 enc65536 `shouldBe` BS.pack [0xD6, 0x00, 0x01, 0x00, 0x00]
      unpack' enc65536 `shouldBe` Right l65536

  describe "Dictionaries (TINY_DICT, DICT_8 = 0xD8, DICT_16 = 0xD9, DICT_32 = 0xDA)" $ do
    let mkDict n = PsDictionary $ H.fromList [(T.pack ("k" <> show i), PsInteger (toPSInteger i)) | i <- [0 .. n - 1 :: Int]]

    it "TINY_DICT (0xA0..0xAF) for 0 and 15 entries" $ do
      pack' (PsDictionary H.empty) `shouldBe` BS.pack [0xA0]
      let d15 = mkDict 15
          enc15 = pack' d15
      BS.head enc15 `shouldBe` 0xAF
      unpack' enc15 `shouldBe` Right d15

    it "DICTIONARY_8 (0xD8) for 16 and 255 entries" $ do
      let d16 = mkDict 16
          enc16 = pack' d16
      BS.take 2 enc16 `shouldBe` BS.pack [0xD8, 0x10]
      unpack' enc16 `shouldBe` Right d16

      let d255 = mkDict 255
          enc255 = pack' d255
      BS.take 2 enc255 `shouldBe` BS.pack [0xD8, 0xFF]
      unpack' enc255 `shouldBe` Right d255

    it "DICTIONARY_16 (0xD9) for 256 entries" $ do
      let d256 = mkDict 256
          enc256 = pack' d256
      BS.take 3 enc256 `shouldBe` BS.pack [0xD9, 0x01, 0x00]
      unpack' enc256 `shouldBe` Right d256

    it "DICTIONARY_32 (0xDA) wire decode and 65,536-entry encode" $ do
      -- Hand-crafted DICT_32 with 1 entry {"a": 1}
      let handCrafted = BS.pack [0xDA, 0x00, 0x00, 0x00, 0x01, 0x81, 0x61, 0x01]
      unpack' handCrafted `shouldBe` Right (PsDictionary (H.singleton "a" (PsInteger 1)))

      let d65536 = mkDict 65536
          enc65536 = pack' d65536
      BS.take 5 enc65536 `shouldBe` BS.pack [0xDA, 0x00, 0x01, 0x00, 0x00]
      unpack' enc65536 `shouldBe` Right d65536

  describe "Structures (0xB0..0xBF)" $ do
    it "TINY_STRUCT for 0, 1, and 15 fields" $ do
      pack' (PsStructure 0x02 V.empty) `shouldBe` BS.pack [0xB0, 0x02]
      pack' (PsStructure 0x44 (V.singleton (PsInteger 1))) `shouldBe` BS.pack [0xB1, 0x44, 0x01]
      let s15 = PsStructure 0x4E (V.replicate 15 PsNull)
          enc15 = pack' s15
      BS.take 2 enc15 `shouldBe` BS.pack [0xBF, 0x4E]
      unpack' enc15 `shouldBe` Right s15

    it "rejects structures with > 15 fields instead of corrupting marker byte" $ do
      let s16 = PsStructure 0x4E (V.replicate 16 PsNull)
      res <- liftIO $ try @ErrorCall $ evaluate (BS.length (pack' s16))
      case res of
        Left _  -> pure ()
        Right n -> expectationFailure $ "Expected error for 16-field structure, got " <> show n <> " bytes"

  describe "Reserved tags and malformed inputs" $ do
    it "rejects every reserved PackStream v1 marker byte" $ do
      let reserved = [0xC4..0xC7] <> [0xCF, 0xD3, 0xD7] <> [0xDB..0xEF] :: [Word8]
      forM_ reserved $ \tag -> do
        case (unpack' (BS.pack [tag, 0, 0, 0, 0, 0, 0, 0, 0]) :: Either T.Text Ps) of
          Left _  -> pure ()
          Right v -> expectationFailure $ "Reserved tag " <> show tag <> " should fail, got: " <> show v

    it "rejects truncated/oversized length headers without OOM" $ do
      let cases =
            [ BS.pack [0xD2, 0x7F, 0xFF, 0xFF, 0xFF]  -- STRING_32 huge
            , BS.pack [0xCE, 0x7F, 0xFF, 0xFF, 0xFF]  -- BYTES_32 huge
            , BS.pack [0xD6, 0x7F, 0xFF, 0xFF, 0xFF]  -- LIST_32 huge
            , BS.pack [0xDA, 0x7F, 0xFF, 0xFF, 0xFF]  -- DICT_32 huge
            ]
      forM_ cases $ \bs ->
        case (unpack' bs :: Either T.Text Ps) of
          Left _  -> pure ()
          Right v -> expectationFailure $ "Truncated input must fail, got: " <> show v


-- = Audit regression tests (PSInteger, 9-tuple, NFData, Generic)

auditRegressionTests :: TopSpec
auditRegressionTests = describe "PackStream audit regressions" $ do

  describe "PSInteger arithmetic and bounds" $ do
    it "Bounded maxBound is 2^63-1 (not -1) and minBound is -2^63" $ do
      toInteger (maxBound :: PSInteger) `shouldBe` 9223372036854775807
      toInteger (minBound :: PSInteger) `shouldBe` (-9223372036854775808)
      fromPSInteger (maxBound :: PSInteger) `shouldBe` Just (maxBound :: Int64)
      fromPSInteger (minBound :: PSInteger) `shouldBe` Just (minBound :: Int64)

    it "fromIntegerTry enforces exact [-2^63, 2^63-1] range" $ do
      fromIntegerTry (-9223372036854775809) `shouldBe` Left Underflow
      fromIntegerTry (-9223372036854775808) `shouldBe` Right minBound
      fromIntegerTry 9223372036854775807    `shouldBe` Right maxBound
      fromIntegerTry 9223372036854775808    `shouldBe` Left Overflow
      fromIntegerTry 18446744073709551615   `shouldBe` Left Overflow

    it "Num operations (+, -, *, abs, signum) work properly" $ do
      ((1 :: PSInteger) + 2) `shouldBe` 3
      (((-10) :: PSInteger) + 3) `shouldBe` (-7)
      ((10 :: PSInteger) - 25) `shouldBe` (-15)
      ((6 :: PSInteger) * 7) `shouldBe` 42
      (((-6) :: PSInteger) * (-7)) `shouldBe` 42
      ((0 :: PSInteger) * 0) `shouldBe` 0
      abs ((-5) :: PSInteger) `shouldBe` 5
      abs (0 :: PSInteger) `shouldBe` 0
      signum ((-5) :: PSInteger) `shouldBe` (-1)
      signum (0 :: PSInteger) `shouldBe` 0
      signum (5 :: PSInteger) `shouldBe` 1

    it "Num operations throw Overflow/Underflow on out-of-range results" $ do
      r1 <- liftIO $ try @ArithException $ evaluate ((maxBound :: PSInteger) + 1)
      r1 `shouldBe` Left Overflow
      r2 <- liftIO $ try @ArithException $ evaluate ((minBound :: PSInteger) + (-1))
      r2 `shouldBe` Left Underflow
      r3 <- liftIO $ try @ArithException $ evaluate ((minBound :: PSInteger) + minBound)
      r3 `shouldBe` Left Underflow
      r4 <- liftIO $ try @ArithException $ evaluate ((maxBound :: PSInteger) * 2)
      r4 `shouldBe` Left Overflow
      r5 <- liftIO $ try @ArithException $ evaluate (abs (minBound :: PSInteger))
      r5 `shouldBe` Left Overflow
      r6 <- liftIO $ try @ArithException $ evaluate (quotRem (minBound :: PSInteger) (-1))
      r6 `shouldBe` Left Overflow
      r7 <- liftIO $ try @ArithException $ evaluate (quotRem (1 :: PSInteger) 0)
      r7 `shouldBe` Left DivideByZero

    it "negate of minBound wraps to minBound and subtraction edge cases work" $ do
      negate (minBound :: PSInteger) `shouldBe` (minBound :: PSInteger)
      ((0 :: PSInteger) - 3) `shouldBe` (-3)
      ((5 :: PSInteger) - 0) `shouldBe` 5

    it "addition agrees with Int64 widening on 1000 random pairs" $ do
      r <- liftIO $ quickCheckWithResult stdArgs { maxSuccess = 1000 } $ \(a :: Int64) (b :: Int64) ->
        let sumI = toInteger a + toInteger b
            fits = sumI <= toInteger (maxBound :: Int64)
                   && sumI >= toInteger (minBound :: Int64)
        in not fits || (toPSInteger a + toPSInteger b == toPSInteger (a + b))
      liftIO $ assertQC r

    it "multiplication agrees with Int64 widening on 1000 random pairs" $ do
      r <- liftIO $ quickCheckWithResult stdArgs { maxSuccess = 1000 } $ \(a :: Int64) (b :: Int64) ->
        let prod = toInteger a * toInteger b
            fits = prod <= toInteger (maxBound :: Int64)
                   && prod >= toInteger (minBound :: Int64)
        in not fits || (toPSInteger a * toPSInteger b == toPSInteger (a * b))
      liftIO $ assertQC r

  describe "9-tuple toBinary header" $ do
    it "round-trips 9-tuple through pack'/unpack' with list header 0x99" $ do
      let t9 = (1 :: Int64, 2 :: Int64, 3 :: Int64, 4 :: Int64, 5 :: Int64, 6 :: Int64, 7 :: Int64, 8 :: Int64, 9 :: Int64)
          enc = pack' t9
      BS.head enc `shouldBe` 0x99
      unpack' enc `shouldBe` Right t9

  describe "NFData Ps" $ do
    it "forces fields inside PsStructure" $ do
      let s = PsStructure 0x4E (V.singleton (error "boom"))
      res <- liftIO $ try @ErrorCall $ evaluate (rnf s)
      case res of
        Left _   -> pure ()
        Right () -> expectationFailure "rnf should have forced PsStructure fields"

  describe "GenericPackStream sum tags" $ do
    it "round-trips valid constructors and rejects negative tag code" $ do
      fromPs (toPs SumA) `shouldBe` R.Success SumA
      fromPs (toPs (SumB 42)) `shouldBe` R.Success (SumB 42)
      case (fromPs (PsInteger (-1)) :: R.Result SampleSum) of
        R.Error _   -> pure ()
        R.Success v -> expectationFailure $ "Negative sum tag should fail, got: " <> show v
      case (fromPs (PsList (V.fromList [PsInteger (-1), PsInteger 42])) :: R.Result SampleSum) of
        R.Error _   -> pure ()
        R.Success v -> expectationFailure $ "Negative tagged sum should fail, got: " <> show v


-- = Time PackStream instances (Data.PackStream.Time)

timeInstanceTests :: TopSpec
timeInstanceTests = describe "PackStream instances for time types" $ do
  let
    asDateTime :: Ps -> Maybe (Int64, Int64, Int64)
    asDateTime (PsStructure 0x49 fs) | V.length fs == 3 =
      case (fs V.! 0, fs V.! 1, fs V.! 2) of
        (PsInteger s, PsInteger ns, PsInteger o) ->
          Just (fromIntegral s, fromIntegral ns, fromIntegral o)
        _ -> Nothing
    asDateTime _ = Nothing

    asDate :: Ps -> Maybe Int64
    asDate (PsStructure 0x44 fs) | V.length fs == 1 =
      case fs V.! 0 of
        PsInteger d -> Just (fromIntegral d)
        _ -> Nothing
    asDate _ = Nothing

    asLocalT :: Ps -> Maybe Int64
    asLocalT (PsStructure 0x74 fs) | V.length fs == 1 =
      case fs V.! 0 of
        PsInteger ns -> Just (fromIntegral ns)
        _ -> Nothing
    asLocalT _ = Nothing

  it "UTCTime encodes as a DateTime structure (tag 0x49, three Int64 fields)" $ do
    let t = TimeClock.UTCTime
              (TimeCal.fromGregorian 2024 1 15)
              (TimeClock.secondsToDiffTime 3600)
    case asDateTime (toPs t) of
      Just (s, ns, o) -> do
        ns `shouldBe` 0
        o  `shouldBe` 0
        -- 2024-01-15 00:00 UTC + 1h = 1705280400 seconds.
        s  `shouldBe` 1705280400
      Nothing -> expectationFailure "expected DateTime structure"

  it "UTCTime round-trips (whole seconds)" $ do
    let t = TimeClock.UTCTime
              (TimeCal.fromGregorian 2026 6 4)
              (TimeClock.secondsToDiffTime 12345)
    case fromPs (toPs t) :: R.Result TimeClock.UTCTime of
      R.Success t' -> t' `shouldBe` t
      R.Error e    -> expectationFailure (T.unpack e)

  it "UTCTime round-trips with nanosecond precision" $ do
    let t = TimeClock.UTCTime
              (TimeCal.fromGregorian 2026 1 1)
              (TimeClock.picosecondsToDiffTime 123456789000)
    case fromPs (toPs t) :: R.Result TimeClock.UTCTime of
      R.Success t' -> t' `shouldBe` t
      R.Error e    -> expectationFailure (T.unpack e)

  it "UTCTime round-trips pre-1970 timestamps with nanoseconds" $ do
    let t = TimeClock.UTCTime
              (TimeCal.fromGregorian 1969 12 31)
              (TimeClock.picosecondsToDiffTime 86399_250000000_000)
    case asDateTime (toPs t) of
      Just (s, ns, o) -> do
        s  `shouldBe` (-1)
        ns `shouldBe` 250_000_000
        o  `shouldBe` 0
      Nothing -> expectationFailure "expected DateTime structure"
    case fromPs (toPs t) :: R.Result TimeClock.UTCTime of
      R.Success t' -> t' `shouldBe` t
      R.Error e    -> expectationFailure (T.unpack e)

  it "UTCTime fromPs treats Bolt v5+ DateTime seconds as UTC (does not shift by tz_offset_seconds)" $ do
    -- 2024-01-15T01:00:00Z rendered with +02:00 offset:
    -- In Bolt v5+ (0x49), seconds is already UTC epoch (1705280400) regardless of tz_offset_seconds.
    let expected = TimeClock.UTCTime
                     (TimeCal.fromGregorian 2024 1 15)
                     (TimeClock.secondsToDiffTime 3600)
        wireWithOffset = PsStructure 0x49 $ V.fromList
                           [ toPs (1705280400 :: Int64)
                           , toPs (0          :: Int64)
                           , toPs (7200       :: Int64)
                           ]
    case fromPs wireWithOffset :: R.Result TimeClock.UTCTime of
      R.Success t' -> t' `shouldBe` expected
      R.Error e    -> expectationFailure (T.unpack e)

  it "UTCTime fromPs rejects out-of-range nanoseconds" $ do
    forM_ [-1 :: Int64, 1_000_000_000] $ \badNs -> do
      let bad = PsStructure 0x49 $ V.fromList
                  [ toPs (1705280400 :: Int64)
                  , toPs badNs
                  , toPs (0          :: Int64)
                  ]
      case fromPs bad :: R.Result TimeClock.UTCTime of
        R.Success v -> expectationFailure $ "Expected failure for ns=" <> show badNs <> ", got: " <> show v
        R.Error _   -> pure ()

  it "Day encodes as a Date structure (tag 0x44, single Int64 field)" $ do
    let d = TimeCal.fromGregorian 2024 1 15
    case asDate (toPs d) of
      Just n  -> n `shouldBe` 19737  -- days 1970-01-01 .. 2024-01-15
      Nothing -> expectationFailure "expected Date structure"

  it "Day round-trips (post-epoch and pre-epoch)" $ do
    forM_ [TimeCal.fromGregorian 2026 6 4, TimeCal.fromGregorian 1960 2 29] $ \d ->
      case fromPs (toPs d) :: R.Result TimeCal.Day of
        R.Success d' -> d' `shouldBe` d
        R.Error e    -> expectationFailure (T.unpack e)

  it "TimeOfDay encodes as a LocalTime structure (tag 0x74, ns-since-midnight)" $ do
    let tod = TimeLT.TimeOfDay 14 30 45.5
    case asLocalT (toPs tod) of
      Just ns -> ns `shouldBe` 52245500000000
      Nothing -> expectationFailure "expected LocalTime structure"

  it "TimeOfDay round-trips" $ do
    let tod = TimeLT.TimeOfDay 14 30 45.123456
    case fromPs (toPs tod) :: R.Result TimeLT.TimeOfDay of
      R.Success tod' -> tod' `shouldBe` tod
      R.Error e      -> expectationFailure (T.unpack e)

  it "TimeOfDay fromPs rejects out-of-range nanoseconds" $ do
    forM_ [-1 :: Int64, 86_400_000_000_000] $ \badNs -> do
      let bad = PsStructure 0x74 $ V.singleton (toPs badNs)
      case fromPs bad :: R.Result TimeLT.TimeOfDay of
        R.Success v -> expectationFailure $ "Expected failure for ns=" <> show badNs <> ", got: " <> show v
        R.Error _   -> pure ()

  it "UTCTime fromPs decodes Bolt v5+ DateTimeZoneId (sig 0x69) and validates tz_id" $ do
    let expected = TimeClock.UTCTime
                     (TimeCal.fromGregorian 2024 1 15)
                     (TimeClock.picosecondsToDiffTime 3600_123456789_000)
        wireZoneId = PsStructure 0x69 $ V.fromList
                       [ toPs (1705280400  :: Int64)
                       , toPs (123_456_789 :: Int64)
                       , PsString "Europe/Amsterdam"
                       ]
        badZoneId = PsStructure 0x69 $ V.fromList
                      [ toPs (1705280400 :: Int64)
                      , toPs (0          :: Int64)
                      , toPs (3600       :: Int64)
                      ]
    case fromPs wireZoneId :: R.Result TimeClock.UTCTime of
      R.Success t' -> t' `shouldBe` expected
      R.Error e    -> expectationFailure (T.unpack e)
    case fromPs badZoneId :: R.Result TimeClock.UTCTime of
      R.Success v -> expectationFailure $ "Expected failure for non-Text tz_id, got: " <> show v
      R.Error _   -> pure ()

  it "TimeOfDay toPs clamps leap seconds to 23:59:59.999999999 so wire stays valid" $ do
    let leap = TimeLT.TimeOfDay 23 59 60.5
    case asLocalT (toPs leap) of
      Just ns -> ns `shouldBe` 86_399_999_999_999
      Nothing -> expectationFailure "expected LocalTime structure"
    case fromPs (toPs leap) :: R.Result TimeLT.TimeOfDay of
      R.Success tod' -> tod' `shouldBe` TimeLT.TimeOfDay 23 59 59.999999999
      R.Error e      -> expectationFailure (T.unpack e)

  it "UTCTime toPs clamps astronomical timestamps monotonically at Int64 bounds" $ do
    let farFuture = TimeClock.UTCTime
                      (TimeCal.addDays (toInteger (maxBound :: Int64) `div` 86400 + 10) (TimeCal.fromGregorian 1970 1 1))
                      0
        farPast   = TimeClock.UTCTime
                      (TimeCal.addDays (toInteger (minBound :: Int64) `div` 86400 - 10) (TimeCal.fromGregorian 1970 1 1))
                      (TimeClock.picosecondsToDiffTime 500_000_000_000)
    asDateTime (toPs farFuture) `shouldBe` Just (maxBound, 999_999_999, 0)
    asDateTime (toPs farPast)   `shouldBe` Just (minBound, 0, 0)

  it "Day toPs clamps astronomical dates instead of wrapping Int64" $ do
    let farFuture = TimeCal.addDays (toInteger (maxBound :: Int64) + 100) (TimeCal.fromGregorian 1970 1 1)
        farPast   = TimeCal.addDays (toInteger (minBound :: Int64) - 100) (TimeCal.fromGregorian 1970 1 1)
    asDate (toPs farFuture) `shouldBe` Just maxBound
    asDate (toPs farPast)   `shouldBe` Just minBound

  it "UTCTime, Day, and TimeOfDay round-trip through binary wire pack'/unpack'" $ do
    let t   = TimeClock.UTCTime (TimeCal.fromGregorian 2026 6 4) (TimeClock.picosecondsToDiffTime 123456789000)
        d   = TimeCal.fromGregorian 2026 6 4
        tod = TimeLT.TimeOfDay 14 30 45.123456789
    unpack' (pack' t) `shouldBe` Right t
    unpack' (pack' d) `shouldBe` Right d
    unpack' (pack' tod) `shouldBe` Right tod

  it "UTCTime, Day, and TimeOfDay fromPs fail cleanly on a wrong tag" $ do
    let bad = PsList V.empty
    case fromPs bad :: R.Result TimeClock.UTCTime of
      R.Success _ -> expectationFailure "expected Failure for UTCTime on wrong shape"
      R.Error _   -> pure ()
    case fromPs bad :: R.Result TimeCal.Day of
      R.Success _ -> expectationFailure "expected Failure for Day on wrong shape"
      R.Error _   -> pure ()
    case fromPs bad :: R.Result TimeLT.TimeOfDay of
      R.Success _ -> expectationFailure "expected Failure for TimeOfDay on wrong shape"
      R.Error _   -> pure ()


-- = Main

main :: IO ()
main = runSandwichWithCommandLineArgs defaultOptions $ do
  packstreamRoundTripTests
  wireByteTests
  auditRegressionTests
  quickcheckTests
  timeInstanceTests
