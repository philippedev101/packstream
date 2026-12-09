{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | 'PackStream' instances for the standard "Data.Time" types,
-- mapping them onto the Neo4j BOLT v5+ wire structures.
--
-- This module exports only its orphan 'PackStream' instances.
--
-- The instances are orphan in the strict Haskell sense: the
-- types ('UTCTime', 'Day', 'TimeOfDay') belong to @time@ and the
-- 'PackStream' class belongs here, so neither
-- side of the instance head is local. They live in a dedicated
-- opt-in module (not transitively imported by "Data.PackStream")
-- so callers who want direct 'PackStream' serialization of
-- "Data.Time" values can import @Data.PackStream.Time ()@ without
-- forcing orphan instances on downstream packages.
--
-- The signature bytes used here (@0x44@ \"DATE\", @0x49@ \"DATETIME\",
-- @0x69@ \"DATETIME ZONE ID\", @0x74@ \"LOCAL TIME\") are Bolt-protocol
-- constants. They mirror the values @Database.Bolty.Value.Helpers@
-- defines for use by @bolty@'s own struct types. Both copies must agree.
-- If you change a value here, change it in bolty as well; tests
-- in both packages pin the bytes.
--
-- /Round-trip path/:
--
-- @
-- UTCTime   -> toPs -> PsStructure 0x49 ... -> wire -> ... -> UTCTime
-- Day       -> toPs -> PsStructure 0x44 ... -> wire -> ... -> Day
-- TimeOfDay -> toPs -> PsStructure 0x74 ... -> wire -> ... -> TimeOfDay
-- @
--
-- /Precision and bounds/: 'UTCTime' is preserved at nanosecond precision
-- (sub-nanosecond fractions are truncated; seconds outside 'Int64' range
-- are clamped). 'Day' is preserved exactly within 'Int64' day-offset range
-- (out-of-range days are clamped). 'TimeOfDay' is preserved at nanosecond
-- precision within @00:00:00 .. 23:59:59.999999999@ (leap seconds clamp to
-- @23:59:59.999999999@ so the emitted Bolt @LOCAL TIME@ is always valid).
module Data.PackStream.Time () where

import           Data.Fixed              (Fixed (..))
import           Data.Int                (Int64)
import           Data.PackStream.Ps      (PackStream (..), Ps (..))
import qualified Data.Text               as T
import           Data.Time.Calendar      (Day, addDays, diffDays, fromGregorian)
import           Data.Time.Clock         ( UTCTime
                                         , diffTimeToPicoseconds
                                         , nominalDiffTimeToSeconds
                                         , picosecondsToDiffTime
                                         , secondsToNominalDiffTime
                                         )
import           Data.Time.Clock.POSIX   ( posixSecondsToUTCTime
                                         , utcTimeToPOSIXSeconds
                                         )
import           Data.Time.LocalTime     ( TimeOfDay
                                         , timeOfDayToTime
                                         , timeToTimeOfDay
                                         )
import           Data.Word               (Word8)
import qualified Data.Vector             as V


-- | Tag byte for the Bolt \"DATE\" structure. Mirrors @bolty@'s
-- @Database.Bolty.Value.Helpers.sigDate@.
sigDate :: Word8
sigDate = 0x44


-- | Tag byte for the Bolt v5+ \"DATETIME\" structure. Mirrors
-- @bolty@'s @Database.Bolty.Value.Helpers.sigDateTime@.
sigDateTime :: Word8
sigDateTime = 0x49


-- | Tag byte for the Bolt v5+ \"DATETIME ZONE ID\" structure. Mirrors
-- @bolty@'s @Database.Bolty.Value.Helpers.sigDateTimeZoneId@.
sigDateTimeZoneId :: Word8
sigDateTimeZoneId = 0x69


-- | Tag byte for the Bolt \"LOCAL TIME\" structure. Mirrors
-- @bolty@'s @Database.Bolty.Value.Helpers.sigLocalTime@.
sigLocalTime :: Word8
sigLocalTime = 0x74


-- ----------------------------------------------------------------------
-- UTCTime <-> DateTime / DateTimeZoneId structure (0x49 / 0x69)
-- ----------------------------------------------------------------------

-- | Maps to Neo4j's @DATETIME@ via the BOLT v5+ (UTC patch) structure:
-- @(seconds, nanoseconds, tz_offset_seconds)@. A 'UTCTime' is
-- always zero-offset, so 'toPs' emits @0x49@ with @tz_offset_seconds = 0@
-- (clamping @seconds@ to 'Int64' bounds on astronomical dates).
--
-- On read-back ('fromPs'), both @0x49@ (@DateTime@, fixed offset) and
-- @0x69@ (@DateTimeZoneId@, named IANA timezone) are accepted. In both
-- Bolt v5+ structures @seconds@ is already UTC epoch seconds, so the
-- timezone field is validated ('Int64' for @0x49@, t'Data.Text.Text' for @0x69@)
-- and not added to @seconds@.
instance PackStream UTCTime where
  toPs t =
    let p             = utcTimeAsPicos t
        (s, picosNs)  = p `divMod` picosPerSecond
        (s', ns') :: (Int64, Int64)
          | s < toInteger (minBound :: Int64) = (minBound, 0)
          | s > toInteger (maxBound :: Int64) = (maxBound, nanosPerSecond - 1)
          | otherwise                         = (fromInteger s, fromInteger (picosNs `div` 1000))
    in PsStructure sigDateTime $ V.fromList
         [ toPs s'
         , toPs ns'
         , toPs (0 :: Int64)
         ]

  fromPs (PsStructure t fs)
    | t == sigDateTime, V.length fs == 3 = do
        s    :: Int64 <- fromPs (fs V.! 0)
        ns   :: Int64 <- fromPs (fs V.! 1)
        _off :: Int64 <- fromPs (fs V.! 2)
        decodeUtcPair s ns
    | t == sigDateTimeZoneId, V.length fs == 3 = do
        s   :: Int64  <- fromPs (fs V.! 0)
        ns  :: Int64  <- fromPs (fs V.! 1)
        _tz :: T.Text <- fromPs (fs V.! 2)
        decodeUtcPair s ns
  fromPs _ = fail "PackStream UTCTime: expected DateTime (sig 0x49) or DateTimeZoneId (sig 0x69) structure"


-- ----------------------------------------------------------------------
-- Day <-> Date structure (sigDate, single field: days since 1970-01-01)
-- ----------------------------------------------------------------------

-- | Maps to Neo4j's @DATE@ via the BOLT @Date@ structure: a single
-- @days@ field counting days since the Unix epoch (1970-01-01).
-- Astronomical dates outside 'Int64' day-offset range are clamped on 'toPs'.
instance PackStream Day where
  toPs d =
    PsStructure sigDate $ V.singleton
      (toPs (clampInt64 (diffDays d unixEpochDay)))

  fromPs (PsStructure t fs)
    | t == sigDate, V.length fs == 1 = do
        n :: Int64 <- fromPs (fs V.! 0)
        pure (addDays (toInteger n) unixEpochDay)
  fromPs _ = fail "PackStream Day: expected Date structure (sig 0x44)"


-- ----------------------------------------------------------------------
-- TimeOfDay <-> LocalTime structure
--   (sigLocalTime, single field: nanoseconds since midnight)
-- ----------------------------------------------------------------------

-- | Maps to Neo4j's @LOCAL TIME@ via the BOLT structure: a single
-- @nanoseconds@ field counting nanoseconds since midnight.
-- 'TimeOfDay' covers the @00:00:00 .. 23:59:59.999999999@ range
-- cleanly; leap seconds (60.x) are clamped to @23:59:59.999999999@
-- on 'toPs' so the emitted Bolt @LOCAL TIME@ is always in range.
instance PackStream TimeOfDay where
  toPs tod =
    let rawNanos = diffTimeToPicoseconds (timeOfDayToTime tod) `div` 1000
        nanos    = min (toInteger nanosPerDay - 1) (max 0 rawNanos)
    in PsStructure sigLocalTime $ V.singleton
         (toPs (fromInteger nanos :: Int64))

  fromPs (PsStructure t fs)
    | t == sigLocalTime, V.length fs == 1 = do
        ns :: Int64 <- fromPs (fs V.! 0)
        if ns < 0 || ns >= nanosPerDay
          then fail ("PackStream TimeOfDay: nanoseconds out of range: " <> show ns)
          else pure (timeToTimeOfDay (picosecondsToDiffTime (toInteger ns * 1000)))
  fromPs _ = fail "PackStream TimeOfDay: expected LocalTime structure (sig 0x74)"


-- ----------------------------------------------------------------------
-- Helpers
-- ----------------------------------------------------------------------

decodeUtcPair :: MonadFail m => Int64 -> Int64 -> m UTCTime
decodeUtcPair s ns
  | ns < 0 || ns >= nanosPerSecond =
      fail ("PackStream UTCTime: nanoseconds out of range: " <> show ns)
  | otherwise =
      let totalPicos =
            toInteger s * picosPerSecond
            + toInteger ns * 1000
      in pure (picosAsUTCTime totalPicos)


clampInt64 :: Integer -> Int64
clampInt64 n
  | n < toInteger (minBound :: Int64) = minBound
  | n > toInteger (maxBound :: Int64) = maxBound
  | otherwise                         = fromInteger n


unixEpochDay :: Day
unixEpochDay = fromGregorian 1970 1 1


nanosPerSecond :: Int64
nanosPerSecond = 1_000_000_000


nanosPerDay :: Int64
nanosPerDay = 86_400_000_000_000


picosPerSecond :: Integer
picosPerSecond = 1_000_000_000_000


-- | Convert a 'UTCTime' to an exact picosecond count since the Unix epoch.
utcTimeAsPicos :: UTCTime -> Integer
utcTimeAsPicos t =
  let MkFixed p = nominalDiffTimeToSeconds (utcTimeToPOSIXSeconds t)
  in p


-- | Inverse of 'utcTimeAsPicos'.
picosAsUTCTime :: Integer -> UTCTime
picosAsUTCTime p =
  posixSecondsToUTCTime (secondsToNominalDiffTime (MkFixed p))
