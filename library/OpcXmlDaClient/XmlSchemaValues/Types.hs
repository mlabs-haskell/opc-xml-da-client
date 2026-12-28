module OpcXmlDaClient.XmlSchemaValues.Types where

import qualified Data.Time as Time
import qualified Domain
import qualified DomainOptics
import OpcXmlDaClient.Base.Prelude

Domain.declare
  (Just (True, False))
  ( mconcat
      [ Domain.enumDeriver,
        Domain.boundedDeriver,
        Domain.showDeriver,
        Domain.eqDeriver,
        Domain.genericDeriver,
        Domain.dataDeriver,
        Domain.typeableDeriver,
        Domain.hasFieldDeriver,
        Domain.constructorIsLabelDeriver,
        Domain.accessorIsLabelDeriver,
        DomainOptics.labelOpticDeriver
      ]
  )
  =<< Domain.loadSchema "domain/xml-schema-values.domain.yaml"

deriving instance Ord Date

-- |
-- Structural, same as the equality: compares the local times first and then the time zones.
-- It is not the chronological order.
deriving instance Ord DateTime

deriving instance Ord Time

instance Ord Duration where
  compare = on compare (\(Duration a (CalendarDiffTime b c)) -> (a, b, c))

-- * Conversions of DateTime

-- |
-- Preserves the local time and the time zone.
--
-- Every 'Time.ZonedTime' is a 'DateTime', but not the other way around,
-- because the time zone of a 'DateTime' is optional.
--
-- Note that the equality of 'DateTime' is structural:
-- @12:00+02:00@ and @10:00Z@ are different values, although they are the same instant.
-- So are @10:00Z@ and @10:00+00:00@, since the time zones differ in their names.
-- To compare instants, convert the values to 'UTCTime'.
zonedTimeDateTime :: Time.ZonedTime -> DateTime
zonedTimeDateTime (Time.ZonedTime a b) = DateTime a (Just b)

-- |
-- Time in the UTC time zone.
utcTimeDateTime :: UTCTime -> DateTime
utcTimeDateTime = zonedTimeDateTime . Time.utcToZonedTime Time.utc

-- |
-- Inverse of 'zonedTimeDateTime'.
-- Is 'Nothing' if the value has no time zone:
-- it does not determine an instant and the library assumes nothing about the zone.
--
-- A present time zone is provided as sent by the server, whether it is right or not.
-- E.g., there are servers which mark their local time as UTC.
dateTimeZonedTime :: DateTime -> Maybe Time.ZonedTime
dateTimeZonedTime (DateTime a b) = Time.ZonedTime a <$> b

-- |
-- Interpret a value without a time zone as being in the given one.
-- If the value has a time zone, the given one is ignored.
--
-- It is the caller who makes the assumption about the time zone. The library makes none.
--
-- A 'TimeZone' is a fixed offset. For a server in a zone with daylight saving time
-- the offset depends on the date, so a constant one is wrong for part of the year.
dateTimeZonedTimeAssuming :: TimeZone -> DateTime -> Time.ZonedTime
dateTimeZonedTimeAssuming assumed (DateTime a b) = Time.ZonedTime a (fromMaybe assumed b)

-- |
-- Same as 'dateTimeZonedTimeAssuming', but converted to UTC.
--
-- It is the caller who makes the assumption about the time zone. The library makes none.
dateTimeUtcTimeAssuming :: TimeZone -> DateTime -> UTCTime
dateTimeUtcTimeAssuming assumed = Time.zonedTimeToUTC . dateTimeZonedTimeAssuming assumed
