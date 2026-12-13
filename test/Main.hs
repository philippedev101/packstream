module Main where

import           Test.Sandwich

import           Control.DeepSeq          (rnf)
import           Control.Exception        (ErrorCall, SomeException, displayException, evaluate, try)
import           Control.Monad            (forM_, replicateM)
import           Control.Monad.IO.Class   (liftIO)
import qualified Data.ByteString          as BS
import qualified Data.ByteString.Builder  as BSB
import qualified Data.ByteString.Lazy     as BL
import qualified Data.ByteString.Unsafe   as BSU
import qualified Data.HashMap.Strict      as HM
import           Data.Int                 (Int16, Int32, Int64, Int8)
import qualified Data.List.NonEmpty       as NE
import           Data.PackStream
import           Data.PackStream.Ps       (putPs, validatePsSizes)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as TE
import qualified Data.Text.Lazy           as TL
import qualified Data.Vector              as V
import           Data.Word                (Word16, Word32, Word8)
import           Foreign.Ptr              (plusPtr)
import           GHC.Float                (castDoubleToWord64)
import           Test.QuickCheck          (Arbitrary (..), Gen, chooseInt, isSuccess, maxSuccess,
                                           oneof, quickCheckWithResult, sized, stdArgs)
import qualified Test.QuickCheck          as QC


-- = QuickCheck generators and helpers

-- | Generate a finite (non-NaN, non-Infinite) Double for Eq round-trip checks.
arbitraryFiniteDouble :: Gen Double
arbitraryFiniteDouble = do
  d <- arbitrary
  pure $ if isNaN d || isInfinite d then 0.0 else d

-- | Depth-bounded Arbitrary Ps generator covering all 9 PackStream v1 types
-- including valid 0..15 field structures.
arbitraryPs :: Int -> Gen Ps
arbitraryPs depth
  | depth <= 0 = scalarGen
  | otherwise =
      oneof
        [ scalarGen
        , PsList . V.fromList <$> smallList (arbitraryPs (depth - 1))
        , PsDictionary . HM.fromList <$> smallList ((,) <$> arbText <*> arbitraryPs (depth - 1))
        , do
            tag <- arbitrary
            n <- chooseInt (0, 15)
            fs <- V.replicateM n (arbitraryPs (depth - 1))
            case mkStructure tag fs of
              Right s  -> pure s
              Left err -> error (displayException err)
        ]
  where
    arbText :: Gen T.Text
    arbText = T.pack <$> arbitrary

    smallList :: Gen a -> Gen [a]
    smallList g = do
      n <- chooseInt (0, 3)
      replicateM n g

    scalarGen :: Gen Ps
    scalarGen = oneof
      [ pure PsNull
      , PsBoolean <$> arbitrary
      , PsInteger <$> arbitrary
      , PsFloat <$> arbitraryFiniteDouble
      , PsString <$> arbText
      , PsBytes . BS.pack <$> arbitrary
      ]

instance Arbitrary Ps where
  arbitrary = sized $ \sz -> arbitraryPs (min 3 (sz `div` 10))

-- | Assert a QuickCheck result in IO for sandwich 0.2 and 0.3 compatibility.
assertQC :: QC.Result -> IO ()
assertQC r
  | isSuccess r = pure ()
  | otherwise   = expectationFailure $ "QuickCheck failed: " <> show r


-- = 1. Round-trip tests

packstreamRoundTripTests :: TopSpec
packstreamRoundTripTests = describe "PackStream round-trips" $ do
  it "round-trips nested heterogeneous values via lazy pack/unpack" $ do
    let nested = PsList $ V.fromList
          [ PsDictionary $ HM.fromList [("a", PsInteger 1), ("key", PsString "\x1F600 emoji")]
          , PsList $ V.fromList [PsNull, PsBoolean False, PsFloat 3.14, PsBytes "\x00\x01\xFF"]
          , structure2 0x4E (PsInteger 7) (PsString "Person")
          ]
    unpack (pack nested) `shouldBe` Right nested

  it "round-trips all static structure constructors (structure0..structure8, structFromDict)" $ do
    let s0 = structure0 0x01
        s1 = structure1 0x02 (PsInteger 1)
        s2 = structure2 0x03 (PsInteger 1) (PsInteger 2)
        s3 = structure3 0x04 (PsInteger 1) (PsInteger 2) (PsInteger 3)
        s4 = structure4 0x05 (PsInteger 1) (PsInteger 2) (PsInteger 3) (PsInteger 4)
        s5 = structure5 0x06 (PsInteger 1) (PsInteger 2) (PsInteger 3) (PsInteger 4) (PsInteger 5)
        s6 = structure6 0x07 (PsInteger 1) (PsInteger 2) (PsInteger 3) (PsInteger 4) (PsInteger 5) (PsInteger 6)
        s7 = structure7 0x08 (PsInteger 1) (PsInteger 2) (PsInteger 3) (PsInteger 4) (PsInteger 5) (PsInteger 6) (PsInteger 7)
        s8 = structure8 0x09 (PsInteger 1) (PsInteger 2) (PsInteger 3) (PsInteger 4) (PsInteger 5) (PsInteger 6) (PsInteger 7) (PsInteger 8)
        sd = structFromDict 0x01 (HM.fromList [("user_agent", PsString "bolty/0.5"), ("scheme", PsString "none")])
    forM_ [s0, s1, s2, s3, s4, s5, s6, s7, s8, sd] $ \s ->
      unpack' (pack' s) `shouldBe` Right s


-- = 2. Wire-byte specification tests (PackStream v1)

wireByteTests :: TopSpec
wireByteTests = describe "PackStream v1 wire-byte specification" $ do

  describe "Null and Boolean" $ do
    it "PsNull encodes to 0xC0" $ do
      pack' PsNull `shouldBe` BS.pack [0xC0]
      unpack' (BS.pack [0xC0]) `shouldBe` Right PsNull

    it "PsBoolean False encodes to 0xC2 and True to 0xC3" $ do
      pack' (PsBoolean False) `shouldBe` BS.pack [0xC2]
      unpack' (BS.pack [0xC2]) `shouldBe` Right (PsBoolean False)
      pack' (PsBoolean True) `shouldBe` BS.pack [0xC3]
      unpack' (BS.pack [0xC3]) `shouldBe` Right (PsBoolean True)

  describe "Integers (all 5 width tiers + boundaries + non-canonical decode)" $ do
    it "TINY_INT: -16, -1, 0, 42, 127" $ do
      pack' (PsInteger (-16)) `shouldBe` BS.pack [0xF0]
      pack' (PsInteger (-1)) `shouldBe` BS.pack [0xFF]
      pack' (PsInteger 0) `shouldBe` BS.pack [0x00]
      pack' (PsInteger 42) `shouldBe` BS.pack [0x2A]
      pack' (PsInteger 127) `shouldBe` BS.pack [0x7F]
      unpack' (BS.pack [0xF0]) `shouldBe` Right (PsInteger (-16))
      unpack' (BS.pack [0xFF]) `shouldBe` Right (PsInteger (-1))
      unpack' (BS.pack [0x00]) `shouldBe` Right (PsInteger 0)
      unpack' (BS.pack [0x7F]) `shouldBe` Right (PsInteger 127)

    it "INT_8 (0xC8): -128 and -17" $ do
      pack' (PsInteger (-17)) `shouldBe` BS.pack [0xC8, 0xEF]
      pack' (PsInteger (-128)) `shouldBe` BS.pack [0xC8, 0x80]
      unpack' (BS.pack [0xC8, 0xEF]) `shouldBe` Right (PsInteger (-17))
      unpack' (BS.pack [0xC8, 0x80]) `shouldBe` Right (PsInteger (-128))

    it "INT_16 (0xC9): -32768, -129, 128, 32767" $ do
      pack' (PsInteger (-129)) `shouldBe` BS.pack [0xC9, 0xFF, 0x7F]
      pack' (PsInteger (-32768)) `shouldBe` BS.pack [0xC9, 0x80, 0x00]
      pack' (PsInteger 128) `shouldBe` BS.pack [0xC9, 0x00, 0x80]
      pack' (PsInteger 32767) `shouldBe` BS.pack [0xC9, 0x7F, 0xFF]
      unpack' (BS.pack [0xC9, 0x00, 0x80]) `shouldBe` Right (PsInteger 128)
      unpack' (BS.pack [0xC9, 0x80, 0x00]) `shouldBe` Right (PsInteger (-32768))

    it "INT_32 (0xCA): -2147483648, -32769, 32768, 2147483647" $ do
      pack' (PsInteger (-32769)) `shouldBe` BS.pack [0xCA, 0xFF, 0xFF, 0x7F, 0xFF]
      pack' (PsInteger (-2147483648)) `shouldBe` BS.pack [0xCA, 0x80, 0x00, 0x00, 0x00]
      pack' (PsInteger 32768) `shouldBe` BS.pack [0xCA, 0x00, 0x00, 0x80, 0x00]
      pack' (PsInteger 2147483647) `shouldBe` BS.pack [0xCA, 0x7F, 0xFF, 0xFF, 0xFF]
      unpack' (BS.pack [0xCA, 0x7F, 0xFF, 0xFF, 0xFF]) `shouldBe` Right (PsInteger 2147483647)
      unpack' (BS.pack [0xCA, 0x80, 0x00, 0x00, 0x00]) `shouldBe` Right (PsInteger (-2147483648))

    it "INT_64 (0xCB): minBound, -2147483649, 2147483648, maxBound" $ do
      pack' (PsInteger (-2147483649)) `shouldBe` BS.pack [0xCB, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F, 0xFF, 0xFF, 0xFF]
      pack' (PsInteger 2147483648) `shouldBe` BS.pack [0xCB, 0x00, 0x00, 0x00, 0x00, 0x80, 0x00, 0x00, 0x00]
      pack' (PsInteger minBound) `shouldBe` BS.pack [0xCB, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsInteger maxBound) `shouldBe` BS.pack [0xCB, 0x7F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]
      unpack' (BS.pack [0xCB, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsInteger minBound)
      unpack' (BS.pack [0xCB, 0x7F, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]) `shouldBe` Right (PsInteger maxBound)

    it "accepts non-canonical wider integer encodings on decode" $ do
      unpack' (BS.pack [0xC8, 0x05]) `shouldBe` Right (PsInteger 5)
      unpack' (BS.pack [0xC9, 0x00, 0x05]) `shouldBe` Right (PsInteger 5)
      unpack' (BS.pack [0xCA, 0x00, 0x00, 0x00, 0x05]) `shouldBe` Right (PsInteger 5)
      unpack' (BS.pack [0xCB, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x05]) `shouldBe` Right (PsInteger 5)

  describe "Floats (0xC1 IEEE 754 big-endian)" $ do
    it "encodes 0.0, -0.0, 1.5, -1.0 with exact IEEE 754 bytes" $ do
      pack' (PsFloat 0.0) `shouldBe` BS.pack [0xC1, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsFloat (-0.0)) `shouldBe` BS.pack [0xC1, 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsFloat 1.5) `shouldBe` BS.pack [0xC1, 0x3F, 0xF8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      pack' (PsFloat (-1.0)) `shouldBe` BS.pack [0xC1, 0xBF, 0xF0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      unpack' (BS.pack [0xC1, 0x3F, 0xF8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsFloat 1.5)
      case unpack' (pack' (PsFloat (-0.0))) of
        Right (PsFloat d) -> castDoubleToWord64 d `shouldBe` 0x8000000000000000
        other             -> expectationFailure $ "Expected -0.0, got: " <> show other

    it "round-trips +Infinity, -Infinity, and NaN" $ do
      unpack' (pack' (PsFloat (1 / 0))) `shouldBe` Right (PsFloat (1 / 0))
      unpack' (pack' (PsFloat ((-1) / 0))) `shouldBe` Right (PsFloat ((-1) / 0))
      case unpack' (pack' (PsFloat (0 / 0))) of
        Right (PsFloat d) -> isNaN d `shouldBe` True
        other             -> expectationFailure $ "Expected NaN, got: " <> show other

  describe "Strings (TINY_STRING, STRING_8 = 0xD0, STRING_16 = 0xD1, STRING_32 = 0xD2)" $ do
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
      (unpack' bad0xD3 :: Either PackStreamError Ps) `shouldBe` Left (ReservedTag 0xD3)

    it "uses UTF-8 byte length (not character count) for multi-byte strings" $ do
      let emojis = T.replicate 5 "\x1F600"
          encoded = pack' (PsString emojis)
      BS.take 2 encoded `shouldBe` BS.pack [0xD0, 20]
      unpack' encoded `shouldBe` Right (PsString emojis)

    it "rejects invalid, overlong, surrogate, and truncated UTF-8 in strings and dictionary keys" $ do
      let badStrings =
            [ BS.pack [0x82, 0xFF, 0xFE]             -- invalid lead bytes
            , BS.pack [0x82, 0xC0, 0xAF]             -- overlong '/'
            , BS.pack [0x83, 0xED, 0xA0, 0x80]       -- UTF-16 surrogate U+D800
            , BS.pack [0x82, 0xE2, 0x82]             -- truncated 3-byte sequence
            , BS.pack [0xA1, 0x82, 0xFF, 0xFE, 0x01] -- invalid UTF-8 in dictionary key
            ]
      forM_ badStrings $ \bs ->
        (unpack' bs :: Either PackStreamError Ps) `shouldBe` Left InvalidUtf8

    it "encodes sliced multi-byte Text accurately at non-zero offsets" $ do
      let baseTxt = "\x1F600\x4E2D\x6587\x1F680xyz"
          sliced  = T.take 3 (T.drop 1 baseTxt)
          enc     = pack' sliced
      unpack' enc `shouldBe` Right sliced
      BS.isSuffixOf (TE.encodeUtf8 sliced) enc `shouldBe` True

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

    it "LIST_8 (0xD4) for 16, growth thresholds (63..129), and 255 elements" $ do
      let l16 = PsList (V.replicate 16 PsNull)
          enc16 = pack' l16
      BS.take 2 enc16 `shouldBe` BS.pack [0xD4, 0x10]
      unpack' enc16 `shouldBe` Right l16

      forM_ [63, 64, 65, 127, 128, 129 :: Int] $ \n -> do
        let lst = PsList (V.generate n (PsInteger . fromIntegral))
        unpack' (pack' lst) `shouldBe` Right lst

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
    let mkDict n = PsDictionary $ HM.fromList [(T.pack ("k" <> show i), PsInteger (fromIntegral i)) | i <- [0 .. n - 1 :: Int]]

    it "TINY_DICT (0xA0..0xAF) for 0 and 15 entries" $ do
      pack' (PsDictionary HM.empty) `shouldBe` BS.pack [0xA0]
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
      let handCrafted = BS.pack [0xDA, 0x00, 0x00, 0x00, 0x01, 0x81, 0x61, 0x01]
      unpack' handCrafted `shouldBe` Right (PsDictionary (HM.singleton "a" (PsInteger 1)))

      let d65536 = mkDict 65536
          enc65536 = pack' d65536
      BS.take 5 enc65536 `shouldBe` BS.pack [0xDA, 0x00, 0x01, 0x00, 0x00]
      unpack' enc65536 `shouldBe` Right d65536

    it "decodes STRING_8, STRING_16, and STRING_32 dictionary keys and duplicate keys" $ do
      let k8  = T.replicate 20 "a"
          k16 = T.replicate 300 "b"
          k32 = T.replicate 65536 "c"
          dLong = PsDictionary $ HM.fromList [(k8, PsInteger 1), (k16, PsInteger 2), (k32, PsInteger 3)]
      unpack' (pack' dLong) `shouldBe` Right dLong
      -- Hand-crafted STRING_32 dictionary key with short text
      let craftedKey32 = BS.pack [0xA1, 0xD2, 0x00, 0x00, 0x00, 0x03] <> "key" <> BS.pack [0x07]
      unpack' craftedKey32 `shouldBe` Right (PsDictionary (HM.singleton "key" (PsInteger 7)))
      -- Duplicate keys: last entry wins
      let dupKeys = BS.pack [0xA2, 0x81, 0x61, 0x01, 0x81, 0x61, 0x02]
      unpack' dupKeys `shouldBe` Right (PsDictionary (HM.singleton "a" (PsInteger 2)))

    it "accepts non-canonical empty containers and strings/bytes on decode" $ do
      unpack' (BS.pack [0xD0, 0x00]) `shouldBe` Right (PsString "")
      unpack' (BS.pack [0xD1, 0x00, 0x00]) `shouldBe` Right (PsString "")
      unpack' (BS.pack [0xD2, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsString "")
      unpack' (BS.pack [0xCD, 0x00, 0x00]) `shouldBe` Right (PsBytes BS.empty)
      unpack' (BS.pack [0xCE, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsBytes BS.empty)
      unpack' (BS.pack [0xD4, 0x00]) `shouldBe` Right (PsList V.empty)
      unpack' (BS.pack [0xD5, 0x00, 0x00]) `shouldBe` Right (PsList V.empty)
      unpack' (BS.pack [0xD6, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsList V.empty)
      unpack' (BS.pack [0xD8, 0x00]) `shouldBe` Right (PsDictionary HM.empty)
      unpack' (BS.pack [0xD9, 0x00, 0x00]) `shouldBe` Right (PsDictionary HM.empty)
      unpack' (BS.pack [0xDA, 0x00, 0x00, 0x00, 0x00]) `shouldBe` Right (PsDictionary HM.empty)

  describe "Structures (0xB0..0xBF)" $ do
    it "TINY_STRUCT encodes 0, 1, and 15 fields accurately" $ do
      pack' (structure0 0x02) `shouldBe` BS.pack [0xB0, 0x02]
      pack' (structure1 0x44 (PsInteger 1)) `shouldBe` BS.pack [0xB1, 0x44, 0x01]
      case mkStructure 0x4E (V.replicate 15 PsNull) of
        Left err -> expectationFailure $ "Expected 15-field structure to succeed, got: " <> displayException err
        Right s15 -> do
          let enc15 = pack' s15
          BS.take 2 enc15 `shouldBe` BS.pack [0xBF, 0x4E]
          unpack' enc15 `shouldBe` Right s15

    it "mkStructure rejects > 15 fields with StructureTooLarge (no runtime error)" $ do
      mkStructure 0x4E (V.replicate 16 PsNull) `shouldBe` Left (StructureTooLarge 16)
      mkStructure 0x4E (V.replicate 100 PsNull) `shouldBe` Left (StructureTooLarge 100)


-- = 3. Safety, malformed input, trailing bytes, and depth limits

safetyAndErrorTests :: TopSpec
safetyAndErrorTests = describe "Safety, bounds, and malformed wire inputs" $ do
  it "rejects empty input with UnexpectedEOF" $ do
    (unpack' BS.empty :: Either PackStreamError Ps) `shouldBe` Left UnexpectedEOF

  it "rejects every reserved PackStream v1 marker byte with ReservedTag" $ do
    let reserved = [0xC4 .. 0xC7] <> [0xCF, 0xD3, 0xD7] <> [0xDB .. 0xEF] :: [Word8]
    forM_ reserved $ \tag ->
      (unpack' (BS.pack [tag, 0, 0, 0, 0, 0, 0, 0, 0]) :: Either PackStreamError Ps)
        `shouldBe` Left (ReservedTag tag)

  it "rejects trailing bytes with exact TrailingBytes count" $ do
    (unpack' (BS.pack [0xC0, 0xC0]) :: Either PackStreamError Ps) `shouldBe` Left (TrailingBytes 1)
    (unpack' (pack' (PsInteger 42) <> BS.pack [1, 2, 3]) :: Either PackStreamError Ps) `shouldBe` Left (TrailingBytes 3)
    (unpack (pack (PsString "ok") <> BL.pack [0x00]) :: Either PackStreamError Ps) `shouldBe` Left (TrailingBytes 1)

  it "rejects truncated scalar, container, and dict-key headers with UnexpectedEOF" $ do
    let truncated =
          [ BS.pack [0xC8]                   -- INT_8 missing payload
          , BS.pack [0xC9, 0x01]             -- INT_16 missing 1 byte
          , BS.pack [0xCA, 0x01, 0x02, 0x03] -- INT_32 missing 1 byte
          , BS.pack [0xCB, 0x01, 0x02]       -- INT_64 truncated
          , BS.pack [0xC1, 0x3F, 0xF8]       -- FLOAT_64 truncated
          , BS.pack [0xD0]                   -- STRING_8 missing length
          , BS.pack [0xD1, 0x00]             -- STRING_16 truncated length
          , BS.pack [0xD2, 0x00, 0x00]       -- STRING_32 truncated length
          , BS.pack [0xCC]                   -- BYTES_8 missing length
          , BS.pack [0xCD, 0x00]             -- BYTES_16 truncated length
          , BS.pack [0xCE, 0x00, 0x00]       -- BYTES_32 truncated length
          , BS.pack [0xD4]                   -- LIST_8 missing length
          , BS.pack [0xD5, 0x00]             -- LIST_16 truncated length
          , BS.pack [0xD6, 0x00, 0x00]       -- LIST_32 truncated length
          , BS.pack [0xD8]                   -- DICT_8 missing length
          , BS.pack [0xD9, 0x00]             -- DICT_16 truncated length
          , BS.pack [0xDA, 0x00, 0x00]       -- DICT_32 truncated length
          , BS.pack [0xA2, 0x81, 0x61, 0x01, 0xD0] -- STRING_8 dict key missing length
          , BS.pack [0xA1, 0xD1, 0x00]             -- STRING_16 dict key truncated length
          , BS.pack [0xA1, 0xD2, 0x00, 0x00]       -- STRING_32 dict key truncated length
          , BS.pack [0xB0]                   -- TINY_STRUCT 0 missing tag byte
          , BS.pack [0xB1]                   -- TINY_STRUCT 1 missing tag byte
          ]
    forM_ truncated $ \bs ->
      (unpack' bs :: Either PackStreamError Ps) `shouldBe` Left UnexpectedEOF

  it "rejects oversized declared lengths (including 0xFFFFFFFF) without OOM" $ do
    let cases =
          [ (BS.pack [0xD2, 0x7F, 0xFF, 0xFF, 0xFF], LengthExceedsInput 0x7FFFFFFF 0)
          , (BS.pack [0xD2, 0xFF, 0xFF, 0xFF, 0xFF], LengthExceedsInput 0xFFFFFFFF 0)
          , (BS.pack [0xCE, 0x7F, 0xFF, 0xFF, 0xFF], LengthExceedsInput 0x7FFFFFFF 0)
          , (BS.pack [0xD6, 0x7F, 0xFF, 0xFF, 0xFF], LengthExceedsInput 0x7FFFFFFF 0)
          , (BS.pack [0xDA, 0x7F, 0xFF, 0xFF, 0xFF], LengthExceedsInput 0x7FFFFFFF 0)
          , (BS.pack [0xA1, 0x80],                   LengthExceedsInput 1 1)
          , (BS.pack [0xB5, 0x4E, 0x01],             LengthExceedsInput 5 1)
          ]
    forM_ cases $ \(bs, expectedErr) ->
      (unpack' bs :: Either PackStreamError Ps) `shouldBe` Left expectedErr

  it "rejects non-string and reserved dictionary keys cleanly" $ do
    let nonStringKey = BS.pack [0xA1, 0x01, 0x02]
        reservedKey  = BS.pack [0xA1, 0xC4, 0x02]
    (unpack' nonStringKey :: Either PackStreamError Ps)
      `shouldBe` Left (TypeMismatch "PsString (dictionary key)" "PsInteger")
    (unpack' reservedKey :: Either PackStreamError Ps)
      `shouldBe` Left (ReservedTag 0xC4)

  it "enforces exact default depth boundary (128 passes, 129 fails) on lists, dicts, and structures" $ do
    let list128   = BS.replicate 128 0x91 <> BS.singleton 0xC0
        list129   = BS.replicate 129 0x91 <> BS.singleton 0xC0
        dict128   = BS.concat (replicate 128 (BS.pack [0xA1, 0x81, 0x61])) <> BS.singleton 0xC0
        dict129   = BS.concat (replicate 129 (BS.pack [0xA1, 0x81, 0x61])) <> BS.singleton 0xC0
        struct128 = BS.concat (replicate 128 (BS.pack [0xB1, 0x4E])) <> BS.singleton 0xC0
        struct129 = BS.concat (replicate 129 (BS.pack [0xB1, 0x4E])) <> BS.singleton 0xC0
    forM_ [list128, dict128, struct128] $ \ok ->
      case unpack' ok :: Either PackStreamError Ps of
        Right _  -> pure ()
        Left err -> expectationFailure $ "Expected depth 128 to succeed, got: " <> displayException err
    (unpack' list129 :: Either PackStreamError Ps) `shouldBe` Left (DepthLimitExceeded 128)
    (unpack' dict129 :: Either PackStreamError Ps) `shouldBe` Left (DepthLimitExceeded 128)
    (unpack' struct129 :: Either PackStreamError Ps) `shouldBe` Left (DepthLimitExceeded 128)

  it "respects custom DecodeLimits in both unpackWith and unpackWith' (0, 1, 250, negative)" $ do
    dlMaxDepth defaultDecodeLimits `shouldBe` 128
    rnf defaultDecodeLimits `shouldBe` ()
    let lim0   = DecodeLimits { dlMaxDepth = 0 }
        lim1   = DecodeLimits { dlMaxDepth = 1 }
        lim250 = DecodeLimits { dlMaxDepth = 250 }
        limNeg = DecodeLimits { dlMaxDepth = -1 }
    unpackWith' lim0 (pack' PsNull) `shouldBe` Right PsNull
    unpackWith lim0 (pack PsNull) `shouldBe` Right PsNull
    (unpackWith' lim0 (pack' (PsList V.empty)) :: Either PackStreamError Ps)
      `shouldBe` Left (DepthLimitExceeded 0)
    (unpackWith lim0 (pack (PsList V.empty)) :: Either PackStreamError Ps)
      `shouldBe` Left (DepthLimitExceeded 0)
    unpackWith' lim1 (pack' (PsList (V.singleton (PsInteger 1))))
      `shouldBe` Right (PsList (V.singleton (PsInteger 1)))
    (unpackWith' lim1 (pack' (PsList (V.singleton (PsList V.empty)))) :: Either PackStreamError Ps)
      `shouldBe` Left (DepthLimitExceeded 1)
    let deep200 = BS.replicate 200 0x91 <> BS.singleton 0xC0
    case unpackWith lim250 (BL.fromStrict deep200) :: Either PackStreamError Ps of
      Right _  -> pure ()
      Left err -> expectationFailure $ "Expected depth 250 to decode 200-nested list, got: " <> displayException err
    (unpackWith' limNeg (pack' PsNull) :: Either PackStreamError Ps)
      `shouldBe` Left (DepthLimitExceeded (-1))

  it "Show Ps prints PsStructure cleanly and NFData forces nested structures" $ do
    show (structure1 0x4E (PsInteger 1)) `shouldBe` "PsStructure 78 [PsInteger 1]"
    let s = structure1 0x4E (error "boom")
    res <- liftIO $ try @ErrorCall $ evaluate (rnf s)
    case res of
      Left _   -> pure ()
      Right () -> expectationFailure "rnf should have forced PsStructure fields"

  it "resists 127-nested oversized LIST_32 pre-allocation bomb without excessive RAM" $ do
    -- Each of 127 nested LIST_32 headers passes depth <= 128 and n <= remaining,
    -- then fails immediately on reserved tag 0xC4. Incremental vector growth
    -- keeps peak allocation tiny (~65 KB) instead of 127 * 200k * 8 bytes (~203 MB).
    let n :: Word32
        n = 200_000
        hdr i =
          let cnt = n - fromIntegral (i * 5)
          in BL.toStrict (BSB.toLazyByteString (BSB.word8 0xD6 <> BSB.word32BE cnt))
        bomb =
          BS.concat [hdr i | i <- [0 .. 126 :: Int]]
            <> BS.singleton 0xC4
            <> BS.replicate (fromIntegral n) 0xC0
    (unpack' bomb :: Either PackStreamError Ps) `shouldBe` Left (ReservedTag 0xC4)

  it "decoded PsBytes is copied and detached from the source input buffer" $ do
    let payload = "small-bytes"
        wire = pack' (PsList (V.fromList [PsBytes payload, PsBytes (BS.replicate 4096 0xAA)]))
        isInsideBuffer :: BS.ByteString -> BS.ByteString -> IO Bool
        isInsideBuffer parent child =
          BSU.unsafeUseAsCStringLen parent $ \(pParent, parentLen) ->
            BSU.unsafeUseAsCStringLen child $ \(pChild, _) ->
              pure (pChild >= pParent && pChild < plusPtr pParent parentLen)
    -- Positive control: a raw slice shares the parent ForeignPtr.
    rawSliceInside <- liftIO $ isInsideBuffer wire (BS.take 11 (BS.drop 3 wire))
    rawSliceInside `shouldBe` True
    case unpack' wire of
      Right (PsList xs) ->
        case xs V.! 0 of
          PsBytes decoded -> do
            decoded `shouldBe` payload
            insideSource <- liftIO $ isInsideBuffer wire decoded
            insideSource `shouldBe` False
          other -> expectationFailure $ "Expected PsBytes, got: " <> show other
      other -> expectationFailure $ "Expected PsList, got: " <> show other


-- = 4. Typeclass instances, helpers, packBuilder, packEither, and errors

typeclassAndHelperTests :: TopSpec
typeclassAndHelperTests = describe "PackStream instances, builders, and helpers" $ do

  describe "Bounded integer instances" $ do
    it "round-trips Int8, Int16, Int32, Int64, Int, Word8, Word16, Word32 at bounds" $ do
      unpack' (pack' (minBound :: Int8)) `shouldBe` Right (minBound :: Int8)
      unpack' (pack' (maxBound :: Int8)) `shouldBe` Right (maxBound :: Int8)
      unpack' (pack' (minBound :: Int16)) `shouldBe` Right (minBound :: Int16)
      unpack' (pack' (maxBound :: Int16)) `shouldBe` Right (maxBound :: Int16)
      unpack' (pack' (minBound :: Int32)) `shouldBe` Right (minBound :: Int32)
      unpack' (pack' (maxBound :: Int32)) `shouldBe` Right (maxBound :: Int32)
      unpack' (pack' (minBound :: Int64)) `shouldBe` Right (minBound :: Int64)
      unpack' (pack' (maxBound :: Int64)) `shouldBe` Right (maxBound :: Int64)
      unpack' (pack' (minBound :: Int)) `shouldBe` Right (minBound :: Int)
      unpack' (pack' (maxBound :: Int)) `shouldBe` Right (maxBound :: Int)
      unpack' (pack' (minBound :: Word8)) `shouldBe` Right (minBound :: Word8)
      unpack' (pack' (maxBound :: Word8)) `shouldBe` Right (maxBound :: Word8)
      unpack' (pack' (minBound :: Word16)) `shouldBe` Right (minBound :: Word16)
      unpack' (pack' (maxBound :: Word16)) `shouldBe` Right (maxBound :: Word16)
      unpack' (pack' (minBound :: Word32)) `shouldBe` Right (minBound :: Word32)
      unpack' (pack' (maxBound :: Word32)) `shouldBe` Right (maxBound :: Word32)

    it "fails with IntOutOfRange when decoded value exceeds target bounds" $ do
      (fromPs (PsInteger 128) :: Either PackStreamError Int8) `shouldBe` Left (IntOutOfRange 128 "Int8")
      (fromPs (PsInteger (-129)) :: Either PackStreamError Int8) `shouldBe` Left (IntOutOfRange (-129) "Int8")
      (fromPs (PsInteger (-1)) :: Either PackStreamError Word8) `shouldBe` Left (IntOutOfRange (-1) "Word8")
      (fromPs (PsInteger 256) :: Either PackStreamError Word8) `shouldBe` Left (IntOutOfRange 256 "Word8")
      (fromPs (PsInteger 65536) :: Either PackStreamError Word16) `shouldBe` Left (IntOutOfRange 65536 "Word16")
      (fromPs (PsInteger (-1)) :: Either PackStreamError Word32) `shouldBe` Left (IntOutOfRange (-1) "Word32")
      (fromPs (PsInteger 4294967296) :: Either PackStreamError Word32) `shouldBe` Left (IntOutOfRange 4294967296 "Word32")
      (fromPs (PsInteger 32768) :: Either PackStreamError Int16) `shouldBe` Left (IntOutOfRange 32768 "Int16")
      (fromPs (PsInteger 2147483648) :: Either PackStreamError Int32) `shouldBe` Left (IntOutOfRange 2147483648 "Int32")

  describe "Containers, Maybe, lazy ByteString/Text, and direct builders" $ do
    it "round-trips Maybe, Vector, List, NonEmpty, and HashMap with builder parity and error propagation" $ do
      let builderBytes :: PackStream a => a -> BS.ByteString
          builderBytes = BL.toStrict . BSB.toLazyByteString . packBuilder
          astBytes :: PackStream a => a -> BS.ByteString
          astBytes = BL.toStrict . BSB.toLazyByteString . putPs . toPs
          checkParity :: (PackStream a, Eq a, Show a) => a -> IO ()
          checkParity x = do
            builderBytes x `shouldBe` astBytes x
            unpack' (pack' x) `shouldBe` Right x

      liftIO $ checkParity (Nothing :: Maybe Int64)
      liftIO $ checkParity (Just (42 :: Int64))
      liftIO $ checkParity (V.fromList [1 :: Int64, 2, 3])
      liftIO $ checkParity ([1 :: Int64, 2, 3])
      liftIO $ checkParity (1 NE.:| [2, 3 :: Int64])

      let hm :: HM.HashMap T.Text Int64
          hm = HM.fromList [("alpha", 1), ("beta", 2), ("gamma", 3)]
      liftIO $ checkParity hm

      (fromPs (PsList V.empty) :: Either PackStreamError (NE.NonEmpty Int64))
        `shouldBe` Left (DecodeFailure "expected non-empty PsList, got empty PsList")
      let badList = PsList (V.fromList [PsInteger 1, PsString "bad"])
          badDict = PsDictionary (HM.fromList [("ok", PsInteger 1), ("bad", PsString "nope")])
      (fromPs badList :: Either PackStreamError (V.Vector Int64)) `shouldBe` Left (TypeMismatch "Int64" "PsString")
      (fromPs badList :: Either PackStreamError [Int64]) `shouldBe` Left (TypeMismatch "Int64" "PsString")
      (fromPs badList :: Either PackStreamError (NE.NonEmpty Int64)) `shouldBe` Left (TypeMismatch "Int64" "PsString")
      (fromPs badDict :: Either PackStreamError (HM.HashMap T.Text Int64)) `shouldBe` Left (TypeMismatch "Int64" "PsString")

    it "round-trips multi-chunk and heavily chunked lazy ByteString and lazy Text" $ do
      let lbs = BL.fromChunks ["hello ", "packstream ", "\x00\xFF"]
          lt  = TL.fromChunks ["hello ", "\x1F600 ", "world"]
          manyChunks = TL.fromChunks (replicate 50_000 "ab")
      unpack' (pack' lbs) `shouldBe` Right lbs
      unpack' (pack' lt) `shouldBe` Right lt
      pack' lbs `shouldBe` pack' (BL.toStrict lbs)
      pack' lt `shouldBe` pack' (TL.toStrict lt)
      BL.toStrict (BSB.toLazyByteString (packBuilder lbs)) `shouldBe` BL.toStrict (BSB.toLazyByteString (putPs (toPs lbs)))
      BL.toStrict (BSB.toLazyByteString (packBuilder lt)) `shouldBe` BL.toStrict (BSB.toLazyByteString (putPs (toPs lt)))
      unpack' (pack' manyChunks) `shouldBe` Right manyChunks

    it "packEither, packEither', and validatePsSizes agree with pack and pack'" $ do
      let sample = structure2 0x4E (PsInteger 99) (PsDictionary (HM.singleton "k" (PsString "v")))
      validatePsSizes sample `shouldBe` Right ()
      packEither sample `shouldBe` Right (pack sample)
      packEither' sample `shouldBe` Right (pack' sample)

  describe "Decoding helpers and error rendering" $ do
    it "with* helpers unwrap matching constructors, report TypeMismatch, and psTypeName covers all 9 types" $ do
      withNull "Null" (Right ()) PsNull `shouldBe` Right ()
      withNull "Null" (Right ()) (PsInteger 1) `shouldBe` Left (TypeMismatch "Null" "PsInteger")
      withBoolean "Bool" Right (PsBoolean True) `shouldBe` Right True
      withBoolean "Bool" Right PsNull `shouldBe` Left (TypeMismatch "Bool" "PsNull")
      withInteger "Int" Right (PsInteger 7) `shouldBe` Right 7
      withInteger "Int" Right PsNull `shouldBe` Left (TypeMismatch "Int" "PsNull")
      withFloat "Float" Right (PsFloat 2.5) `shouldBe` Right 2.5
      withFloat "Float" Right PsNull `shouldBe` Left (TypeMismatch "Float" "PsNull")
      withBytes "Bytes" Right (PsBytes "ab") `shouldBe` Right "ab"
      withBytes "Bytes" Right PsNull `shouldBe` Left (TypeMismatch "Bytes" "PsNull")
      withString "String" Right (PsString "cd") `shouldBe` Right "cd"
      withString "String" Right PsNull `shouldBe` Left (TypeMismatch "String" "PsNull")
      withList "List" (Right . V.length) (PsList (V.singleton PsNull)) `shouldBe` Right 1
      withList "List" (Right . V.length) PsNull `shouldBe` Left (TypeMismatch "List" "PsNull")
      withDictionary "Dict" (Right . HM.size) (PsDictionary HM.empty) `shouldBe` Right 0
      withDictionary "Dict" (Right . HM.size) PsNull `shouldBe` Left (TypeMismatch "Dict" "PsNull")
      withStructure "Struct" (\t fs -> Right (t, V.length fs)) (structure1 0x44 (PsInteger 1))
        `shouldBe` Right (0x44, 1)
      withStructure "Struct" (\t fs -> Right (t, V.length fs)) PsNull
        `shouldBe` Left (TypeMismatch "Struct" "PsNull")
      (typeMismatch "Custom" (PsBoolean False) :: Either PackStreamError ())
        `shouldBe` Left (TypeMismatch "Custom" "PsBoolean")
      map psTypeName
        [ PsNull, PsBoolean True, PsInteger 0, PsFloat 0.0, PsBytes BS.empty
        , PsString "", PsList V.empty, PsDictionary HM.empty, structure0 0x4E
        ]
        `shouldBe`
        [ "PsNull", "PsBoolean", "PsInteger", "PsFloat", "PsBytes"
        , "PsString", "PsList", "PsDictionary", "PsStructure(0x4E)"
        ]

    it "withTaggedStructure and decodeField1 check tag and arity precisely" $ do
      let datePs = structure1 0x44 (PsInteger 19737)
          badArity = structure2 0x44 (PsInteger 1) (PsInteger 2)
          wrongTag = structure1 0x4E (PsInteger 1)
      withTaggedStructure "Date" 0x44 1 (decodeField1 @Int64 0x44) datePs `shouldBe` Right 19737
      withTaggedStructure "Date" 0x44 1 (decodeField1 @Int64 0x44) badArity
        `shouldBe` Left (StructureArityMismatch 0x44 1 2)
      withTaggedStructure "Date" 0x44 1 (decodeField1 @Int64 0x44) wrongTag
        `shouldBe` Left (TypeMismatch "Date" "PsStructure(0x4E)")
      (decodeField1 0x44 V.empty :: Either PackStreamError Int64)
        `shouldBe` Left (StructureArityMismatch 0x44 1 0)

    it "lookupRequired and lookupOptional handle present, null, missing, and wrong-type keys" $ do
      let m = HM.fromList [("id", PsInteger 7), ("empty", PsNull), ("bad", PsString "nope")]
      (lookupRequired "id" m :: Either PackStreamError Int64) `shouldBe` Right 7
      (lookupRequired "missing" m :: Either PackStreamError Int64) `shouldBe` Left (MissingKey "missing")
      (lookupRequired "bad" m :: Either PackStreamError Int64) `shouldBe` Left (TypeMismatch "Int64" "PsString")

      (lookupOptional "id" m :: Either PackStreamError (Maybe Int64)) `shouldBe` Right (Just 7)
      (lookupOptional "empty" m :: Either PackStreamError (Maybe Int64)) `shouldBe` Right Nothing
      (lookupOptional "missing" m :: Either PackStreamError (Maybe Int64)) `shouldBe` Right Nothing
      (lookupOptional "bad" m :: Either PackStreamError (Maybe Int64)) `shouldBe` Left (TypeMismatch "Int64" "PsString")

    it "renderPackStreamError and displayException produce non-empty Text for all constructors" $ do
      let errs =
            [ UnexpectedEOF
            , TrailingBytes 4
            , ReservedTag 0xD3
            , InvalidUtf8
            , DepthLimitExceeded 128
            , LengthExceedsInput 999 4
            , TypeMismatch "Int64" "PsString"
            , IntOutOfRange 256 "Word8"
            , MissingKey "name"
            , StructureTooLarge 16
            , StructureArityMismatch 0x4E 3 2
            , SizeLimitExceeded "PsBytes" 5000000000
            , DecodeFailure "empty"
            ]
      forM_ errs $ \e -> do
        let rendered = renderPackStreamError e
        T.null rendered `shouldBe` False
        displayException e `shouldBe` T.unpack rendered
        rnf e `shouldBe` ()


-- = 5. QuickCheck property and fuzz tests

quickcheckTests :: TopSpec
quickcheckTests = describe "QuickCheck properties and fuzz resilience" $ do
  it "Ps round-trips through pack/pack'/packBuilder/packEither and unpack' (1000 cases)" $ do
    r <- liftIO $ quickCheckWithResult stdArgs { maxSuccess = 1000 } $ \(ps :: Ps) ->
      let strictEnc = pack' ps
          lazyEnc   = pack ps
          bldrEnc   = BL.toStrict (BSB.toLazyByteString (packBuilder ps))
      in unpack' strictEnc == Right ps
           && BL.toStrict lazyEnc == strictEnc
           && bldrEnc == strictEnc
           && packEither' ps == Right strictEnc
    liftIO $ assertQC r

  it "Text direct UTF-8 builder matches encodeUtf8 payload bytes (500 cases)" $ do
    r <- liftIO $ quickCheckWithResult stdArgs { maxSuccess = 500 } $ \(str :: String) ->
      let txt = T.pack str
          utf8 = TE.encodeUtf8 txt
          enc = pack' txt
      in unpack' enc == Right txt && BS.isSuffixOf utf8 enc
    liftIO $ assertQC r

  it "arbitrary random wire bytes never throw exceptions from unpack' (2000 cases)" $ do
    r <- liftIO $ quickCheckWithResult stdArgs { maxSuccess = 2000 } $ \(bytes :: [Word8]) ->
      QC.ioProperty $ do
        res <- try @SomeException $ evaluate $ case unpack' (BS.pack bytes) of
          Left err -> rnf err `seq` True
          Right (ps :: Ps) -> rnf ps `seq` True
        pure $ case res of
          Right True -> True
          _          -> False
    liftIO $ assertQC r


-- = Main

main :: IO ()
main = runSandwichWithCommandLineArgs defaultOptions $ do
  packstreamRoundTripTests
  wireByteTests
  safetyAndErrorTests
  typeclassAndHelperTests
  quickcheckTests
