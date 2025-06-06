module Database.Tds.Primitives.SqlValue
    ( SqlValue(..)
    ) where

import qualified Data.Binary.Get as Get
import qualified Data.Binary.Put as Put
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LT
import qualified Data.UUID.Types as UUID

import Data.Binary (Put, Get, Binary(..))
import Data.Binary.Get (runGet)
import Data.Binary.Put (runPut)
import Data.Bits ((.|.), shift)
import Data.ByteString (ByteString)
import Data.Decimal (Decimal, DecimalRaw(..))
import Data.List (intersperse)
import Data.Text (Text)
import Data.Time (Day, TimeOfDay, NominalDiffTime, UTCTime, ZonedTime)
import Data.UUID.Types (UUID)
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Word (Word8)

import Database.Tds.Message.DataStream
import Database.Tds.Primitives.DateTime
import Database.Tds.Primitives.Decimal
import Database.Tds.Primitives.Float
import Database.Tds.Primitives.Money

-- | An instance of 'Data' for dynamic use, i.e. column types are only known
-- at runtime.
--
-- NOTE: Values might not be parsed in the format application code expects.
-- For example:
--
--  * The SQL data types @time@, @date@, @datetime2@, and @datetimeoffset@
--    may be returned as text values due to the protocol version requested.
--  * varchar values will be returned as 'ByteString' instead of 'Text'.
--    In this case, consider using 'T.decodeLatin1' on the value if you know
--    that your SQL database's encoding is compatible with that format.
data SqlValue
    = SqlNullValue
    | SqlBooleanValue           !Bool
        -- ^ This is used for @datetime@ and @datetime2@ values from SQL.
        --
        --   **NOTE:** The value might not actually be in UTC.  The time zone interpretation
        --   is application-specific.  But UTCTime is the best translation in terms of
        --   internal representation.
    | SqlInt8Value              !Int8
    | SqlInt16Value             !Int16
    | SqlInt32Value             !Int32
    | SqlInt64Value             !Int64
    | SqlFloatValue             !Float
    | SqlDoubleValue            !Double
    | SqlDecimalValue           !Decimal
    | SqlMoneyValue             !Money
    | SqlGuidValue              !UUID
    | SqlDateTimeValue          !UTCTime

    -- TODO: Implement support for these.  datetimeoffset, date, and time are returned
    -- as text values unless we request TDS protocol 7.3 or later, but currently
    -- we request version 7.1 (see defaultLogin7).
    | SqlDateTimeOffsetValue    !ZonedTime
        -- ^ Not implemented yet
    | SqlDateValue              !Day
        -- ^ Not implemented yet
    | SqlTimeOfDayValue         !TimeOfDay
        -- ^ Not implemented yet

    | SqlTextValue              !Text
    | SqlBinaryValue            !ByteString
    deriving Show

-- | NOTE: Values might not be parsed in the format application code expects.  For example:
--
--  * The SQL data types @time@, @date@, @datetime2@, and @datetimeoffset@
--    are returned as text values due to the protocol version mssql-simple requests.
--  * varchar values will be returned as ByteString instead of Text.
--    In this case, consider using @Data.Text.Encoding.decodeLatin1@ on the value
--    if you know that your SQL database's encoding is compatible with that format.
instance Data SqlValue where
    fromRawBytes ti = case ti of
        TINull              -> getNull

        -- See DataStream.getIntegral
        TIBit               -> getWith bitToBoolean Get.getWord8
        TIInt1              -> getWith SqlInt8Value Get.getInt8
        TIInt2              -> getWith SqlInt16Value Get.getInt16le
        TIInt4              -> getWith SqlInt32Value Get.getInt32le
        TIInt8              -> getWith SqlInt64Value Get.getInt64le
        TIMoney4            -> getWith SqlMoneyValue getMoney4
        TIMoney8            -> getWith SqlMoneyValue getMoney8
        TIDateTime4         -> getWith SqlDateTimeValue getUTCTime4
        TIDateTime8         -> getWith SqlDateTimeValue getUTCTime8
        TIFlt4              -> getWith SqlFloatValue getFloat4
        TIFlt8              -> getWith SqlDoubleValue getFloat8
        TIBitN              -> getWith bitToBoolean Get.getWord8
        TIIntN1             -> getWith SqlInt8Value Get.getInt8
        TIIntN2             -> getWith SqlInt16Value Get.getInt16le
        TIIntN4             -> getWith SqlInt32Value Get.getInt32le
        TIIntN8             -> getWith SqlInt64Value Get.getInt64le
        TIMoneyN4           -> getWith SqlMoneyValue getMoney4
        TIMoneyN8           -> getWith SqlMoneyValue getMoney8
        TIDateTimeN4        -> getWith SqlDateTimeValue getUTCTime4
        TIDateTimeN8        -> getWith SqlDateTimeValue getUTCTime8
        TIFltN4             -> getWith SqlFloatValue getFloat4
        TIFltN8             -> getWith SqlDoubleValue getFloat8
        TIGUID              -> getWith SqlGuidValue getUUID
        TIDecimalN _precision scale -> getDecimal scale
        TINumericN _precision scale -> getDecimal scale
        TIChar{}            -> getBytestring
        TIVarChar{}         -> getBytestring
        TIBigChar{}         -> getBytestring
        TIBigVarChar{}      -> getBytestring
        TIText{}            -> getBytestring
        TINChar{}           -> getText
        TINVarChar{}        -> getText
        TINText{}           -> getText
        TIBinary{}          -> getBytestring
        TIVarBinary{}       -> getBytestring
        TIBigBinary{}       -> getBytestring
        TIBigVarBinary{}    -> getBytestring
        TIImage{}           -> getBytestring

    -- Parameterized queries can be handled with RpcQuery instead.
    toRawBytes = error "SqlValue.toRawBytes is not implemented"

getNull :: Maybe LB.ByteString -> SqlValue
getNull Nothing = SqlNullValue
getNull (Just _) = error "SqlValue.fromRawBytes: Null-typed column has a value"

getWith :: (a -> SqlValue) -> Get a -> Maybe LB.ByteString -> SqlValue
getWith wrap get = f
  where
    f Nothing   = SqlNullValue
    f (Just bs) = wrap (runGet get bs)

getBytestring :: Maybe LB.ByteString -> SqlValue
getBytestring Nothing = SqlNullValue
getBytestring (Just bs) = SqlBinaryValue (LB.toStrict bs)

getText :: Maybe LB.ByteString -> SqlValue
getText Nothing = SqlNullValue
getText (Just bs) = SqlTextValue (T.decodeUtf16LE (LB.toStrict bs))

getDecimal :: Scale -> Maybe LB.ByteString -> SqlValue
getDecimal scale = f
  where
    f Nothing = SqlNullValue
    f (Just bs) = SqlDecimalValue $ bytesToDecimal scale (LB.toStrict bs)

bitToBoolean :: Word8 -> SqlValue
bitToBoolean 0 = SqlBooleanValue False
bitToBoolean 1 = SqlBooleanValue True
bitToBoolean n = error $ "SqlValue.fromRawBytes: Invalid bit value " ++ show n
    -- If this errors in practice, it might be best to just return True here.
    -- I'm curious if SQL will return other values besides 1 for the bit data type.

-- TDS serializes the first three groups in little endian instead of network byte order,
-- so we can't use the UUID type's Binary instance.
getUUID :: Get UUID
getUUID = do
    (d1,d2,d3,d4) <- (,,,) <$> Get.getWord32le <*> Get.getWord16le <*> Get.getWord16le <*> Get.getByteString 8
    let networkByteOrder = runPut $ Put.putWord32be d1 >> Put.putWord16be d2 >> Put.putWord16be d3 >> Put.putByteString d4
    case UUID.fromByteString networkByteOrder of
        Nothing   -> error $ "SqlValue.fromRawBytes: Invalid GUID value"
        Just uuid -> pure uuid
