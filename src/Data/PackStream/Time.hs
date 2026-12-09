{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | 'PackStream' instances for the standard "Data.Time" types,
-- mapping them onto the Neo4j BOLT v5+ wire structures.
--
-- This module exports only its orphan 'PackStream' instances.
--
-- The instances are orphan in the strict Haskell sense: the
-- types ('UTCTime', 'Day', 'TimeOfDay') belong to @time@ and the
-- 'Data.PackStream.Ps.PackStream' class belongs here, so neither
-- side of the instance head is local. They live in this module
-- (and not in @bolty@) so that callers using @lit (someUTCTime)@
-- through @opencypher@ get the right wire encoding without
-- pulling in the full @bolty@ wire stack.
--
-- The signature bytes used here (@0x44@ \"DATE\", @0x49@ \"DATETIME\",
-- @0x74@ \"LOCAL TIME\") are Bolt-protocol constants. They mirror
-- the values @Database.Bolty.Value.Helpers@ defines for use by
-- @bolty@'s own struct types. Both copies must agree.
-- /If you change a value here, change it in bolty as well; tests
-- in both packages pin the bytes./
--
-- /Round-trip path/:
--
-- @
-- UTCTime   -> toPs -> PsStructure 0x49 ... -> wire -> ... -> UTCTime
-- Day       -> toPs -> PsStructure 0x44 ... -> wire -> ... -> Day
-- TimeOfDay -> toPs -> PsStructure 0x74 ... -> wire -> ... -> TimeOfDay
-- @
--
-- /Precision/: 'UTCTime' is preserved at nanosecond precision
-- (sub-nanosecond fractions are truncated). 'Day' is preserved
-- exactly. 'TimeOfDay' is preserved at nanosecond precision.
module Data.PackStream.Time () where

import           Data.Fixed              (Fixed (..), Pico)
import           Data.Int                (Int64)
import           Data.PackStream.Ps      (PackStream (..), Ps (..))
import           Data.Time.Calendar      (Day, addDays, diffDays, fromGregorian)
import           Data.Time.Clock         ( UTCTime
                                         , diffTimeToPicoseconds
                                         , picosecondsToDiffTime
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


-- | Tag byte for the Bolt \"LOCAL TIME\" structure. Mirrors
-- @bolty@'s @Database.Bolty.Value.Helpers.sigLocalTime@.
sigLocalTime :: Word8
sigLocalTime = 0x74


-- ----------------------------------------------------------------------
-- UTCTime <-> DateTime structure (sigDateTime, three fields)
-- ----------------------------------------------------------------------

-- | Maps to Neo4j's @DATETIME@ via the BOLT v5+ (UTC patch) structure:
-- @(seconds, nanoseconds, tz_offset_seconds)@. A 'UTCTime' is
-- always zero-offset, so we emit @tz_offset_seconds = 0@. On
-- read-back, @seconds@ is already UTC epoch seconds per the Bolt v5+
-- specification, so @tz_offset_seconds@ is validated as an 'Int64'
-- and not added to @seconds@.
instance PackStream UTCTime where
  toPs t =
    let p             = utcTimeAsPicos t
        (s, picosNs)  = p `divMod` picosPerSecond
        ns            = picosNs `div` 1000
    in PsStructure sigDateTime $ V.fromList
         [ toPs (fromInteger s  :: Int64)
         , toPs (fromInteger ns :: Int64)
         , toPs (0              :: Int64)
         ]

  fromPs (PsStructure t fs)
    | t == sigDateTime, V.length fs == 3 = do
        s    :: Int64 <- fromPs (fs V.! 0)
        ns   :: Int64 <- fromPs (fs V.! 1)
        _off :: Int64 <- fromPs (fs V.! 2)
        if ns < 0 || ns >= nanosPerSecond
          then fail ("PackStream UTCTime: nanoseconds out of range: " <> show ns)
          else do
            let totalPicos =
                  toInteger s * picosPerSecond
                  + toInteger ns * 1000
            pure (picosAsUTCTime totalPicos)
  fromPs _ = fail "PackStream UTCTime: expected DateTime structure (sig 0x49)"


-- ----------------------------------------------------------------------
-- Day <-> Date structure (sigDate, single field: days since 1970-01-01)
-- ----------------------------------------------------------------------

-- | Maps to Neo4j's @DATE@ via the BOLT @Date@ structure: a single
-- @days@ field counting days since the Unix epoch (1970-01-01).
instance PackStream Day where
  toPs d =
    PsStructure sigDate $ V.singleton
      (toPs (fromInteger (diffDays d unixEpochDay) :: Int64))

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
-- cleanly.
instance PackStream TimeOfDay where
  toPs tod =
    let nanos = diffTimeToPicoseconds (timeOfDayToTime tod) `div` 1000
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

unixEpochDay :: Day
unixEpochDay = fromGregorian 1970 1 1


nanosPerSecond :: Int64
nanosPerSecond = 1_000_000_000


nanosPerDay :: Int64
nanosPerDay = 86_400_000_000_000


picosPerSecond :: Integer
picosPerSecond = 1_000_000_000_000


-- | Convert a 'UTCTime' to a picosecond count since the Unix
-- epoch. Exploits the 'Pico' newtype RULE in @time@'s
-- @NominalDiffTime@ -> 'Pico' conversion so this is exact, not
-- approximate.
utcTimeAsPicos :: UTCTime -> Integer
utcTimeAsPicos t =
  let MkFixed p = (realToFrac (utcTimeToPOSIXSeconds t) :: Pico)
  in p


-- | Inverse of 'utcTimeAsPicos'.
picosAsUTCTime :: Integer -> UTCTime
picosAsUTCTime p =
  posixSecondsToUTCTime (realToFrac (MkFixed p :: Pico))
