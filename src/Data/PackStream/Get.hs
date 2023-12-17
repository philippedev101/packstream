{-# LANGUAGE LambdaCase      #-}
{-# LANGUAGE PatternSynonyms #-}

module Data.PackStream.Get
  ( getNull

  , getBoolean
  , getFloat

  , getInt
  , getInt64

  , getString
  , getBytes

  , getList
  , getDictionary

  ) where

import           Compat.Binary
import           Compat.Prelude
import           Data.PackStream.Get.Internal
import           Data.PackStream.Integer

-- | Deserialize an integer into an 'Int'
--
-- This operation will fail if the encoded integer doesn't fit into the value range of the 'Int' type.
getInt :: Get Int
getInt = maybe empty pure =<< fromPSInteger <$> get

-- | Deserialize an integer into an 'Int64'
--
-- This operation will fail if the encoded integer doesn't fit into the value range of the 'Int64' type.
getInt64 :: Get Int64
getInt64 = maybe empty pure =<< fromPSInteger <$> get
