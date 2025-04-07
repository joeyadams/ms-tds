{-# OPTIONS_HADDOCK hide #-}
-- https://msdn.microsoft.com/en-us/library/ee780895.aspx

module Database.Tds.Primitives.DateTime ( bytesToUtc4
                                        , bytesToUtc8
                                        , utcToBytes4
                                        , utcToBytes8
                                        , getUTCTime4
                                        , getUTCTime8
                                        , putUTCTime4
                                        , putUTCTime8
                                        ) where


import Data.Binary (Put(..),Get(..),Binary(..))
import qualified Data.Binary.Put as Put
import qualified Data.Binary.Get as Get

import Data.Word (Word16(..),Word32(..))
import Data.Int (Int32(..))

import Data.Time (UTCTime(..))
import Data.Time.Calendar (addDays,diffDays,fromGregorian)

bytesToUtc4 :: Word16 -> Word16 -> UTCTime
bytesToUtc4 wday wmin =
  -- date: the number of days since January 1, 1900.
  -- time: the number of minutes elapsed since 12 AM that day.
  let
    date = addDays (fromIntegral wday) (fromGregorian 1900 1 1)
    time = (fromIntegral wmin) * 60
  in UTCTime date time

bytesToUtc8 :: Int32 -> Word32 -> UTCTime
bytesToUtc8 iday w3hsec =
  -- date: the number of days since January 1, 1900.
  -- time: the number of one three-hundredths of a second (300 counts per second) elapsed since 12 AM that day.
  let
    date = addDays (fromIntegral iday) (fromGregorian 1900 1 1)
    time = (fromIntegral w3hsec) / 300
  in UTCTime date time


utcToBytes4 :: UTCTime -> (Word16,Word16)
utcToBytes4 (UTCTime date time) =
  let
    wday = fromIntegral $ diffDays date (fromGregorian 1900 1 1)
    wmin = truncate $ time / 60
  in (wday,wmin)

utcToBytes8 :: UTCTime -> (Int32,Word32)
utcToBytes8 (UTCTime date time) =
  let
    iday = fromIntegral $ diffDays date (fromGregorian 1900 1 1)
    w3hsec = truncate $ time * 300
  in (iday,w3hsec)

       
getUTCTime4 :: Get UTCTime
getUTCTime4 = bytesToUtc4 <$> Get.getWord16le <*> Get.getWord16le

getUTCTime8 :: Get UTCTime
getUTCTime8 = bytesToUtc8 <$> Get.getInt32le <*> Get.getWord32le

putUTCTime4 :: UTCTime -> Put
putUTCTime4 time = do
  let (wday,wmin) = utcToBytes4 time
  Put.putWord16le wday
  Put.putWord16le wmin

putUTCTime8 :: UTCTime -> Put
putUTCTime8 time = do
  let (iday,w3hsec) = utcToBytes8 time
  Put.putInt32le iday
  Put.putWord32le w3hsec
