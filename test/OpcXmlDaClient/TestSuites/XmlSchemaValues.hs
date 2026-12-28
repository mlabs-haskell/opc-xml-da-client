module OpcXmlDaClient.TestSuites.XmlSchemaValues where

import qualified Data.Attoparsec.Text as At
import Data.Time (ZonedTime (..), localTimeToUTC, minutesToTimeZone, timeZoneMinutes, utc, utcToZonedTime, zonedTimeToUTC)
import OpcXmlDaClient.Base.Prelude
import qualified OpcXmlDaClient.QuickCheckUtil.Gens as Gens
import qualified OpcXmlDaClient.XmlSchemaValues.Attoparsec as Attoparsec
import qualified OpcXmlDaClient.XmlSchemaValues.Rendering as Rendering
import OpcXmlDaClient.XmlSchemaValues.Types
import Test.QuickCheck
import Test.QuickCheck.Instances ()
import Test.Tasty.QuickCheck
import qualified TextBuilder as Tb

tests =
  [ testProperty "Rendered date parses into the same value" $ do
      _date <- Date <$> Gens.day <*> Gens.maybeOf Gens.timeZone
      let _rendering = Tb.toText $ Rendering.date _date
          _parsingResult = At.parseOnly Attoparsec.date _rendering
       in return $ Right _date === _parsingResult,
    testProperty "Rendered dateTime parses into the same local time and offset" $
      forAll Gens.dateTime $ \_dateTime ->
        -- The name of a time zone is not transmitted
        let _comparable x = (#localTime x :: LocalTime, timeZoneMinutes <$> #timeZone x)
            _rendering = Tb.toText $ Rendering.dateTime _dateTime
         in counterexample (show _rendering) $
              Right (_comparable _dateTime) === fmap _comparable (At.parseOnly Attoparsec.dateTime _rendering),
    testProperty "ZonedTime survives the conversion to DateTime and back" $
      forAll (ZonedTime <$> Gens.localTime <*> Gens.timeZoneInMinutes) $ \_zonedTime ->
        -- ZonedTime has no Eq instance
        let _comparable (ZonedTime a b) = (a, b)
         in fmap _comparable (dateTimeZonedTime (zonedTimeDateTime _zonedTime)) === Just (_comparable _zonedTime),
    testProperty "UTCTime survives the conversion to DateTime and back" $
      forAll Gens.recentTime $ \_utcTime ->
        fmap zonedTimeToUTC (dateTimeZonedTime (utcTimeDateTime _utcTime)) === Just _utcTime,
    testProperty "UTCTime is converted to DateTime via ZonedTime in UTC" $
      forAll Gens.recentTime $ \_utcTime ->
        utcTimeDateTime _utcTime === zonedTimeDateTime (utcToZonedTime utc _utcTime),
    testProperty "DateTime without a time zone is not a ZonedTime" $
      forAll Gens.localTime $ \_localTime ->
        isNothing (dateTimeZonedTime (DateTime _localTime Nothing)),
    testProperty "Assumed time zone is applied when there is none" $
      forAll ((,) <$> Gens.localTime <*> Gens.timeZoneInMinutes) $ \(_localTime, _assumed) ->
        let _dateTime = DateTime _localTime Nothing
            ZonedTime _resultLocalTime _resultTimeZone = dateTimeZonedTimeAssuming _assumed _dateTime
         in (_resultLocalTime, _resultTimeZone) === (_localTime, _assumed)
              .&&. dateTimeUtcTimeAssuming _assumed _dateTime === localTimeToUTC _assumed _localTime,
    testProperty "Assumed time zone is ignored when there is one" $
      forAll ((,,) <$> Gens.localTime <*> Gens.timeZoneInMinutes <*> Gens.timeZoneInMinutes) $ \(_localTime, _timeZone, _assumed) ->
        let _dateTime = DateTime _localTime (Just _timeZone)
            ZonedTime _resultLocalTime _resultTimeZone = dateTimeZonedTimeAssuming _assumed _dateTime
         in (_resultLocalTime, _resultTimeZone) === (_localTime, _timeZone)
              .&&. dateTimeUtcTimeAssuming _assumed _dateTime === localTimeToUTC _timeZone _localTime,
    testProperty "Same instant in different time zones is not equal" $
      let _local = read "2024-05-01 12:00:00"
          _a = DateTime _local (Just (minutesToTimeZone 120))
          _b = DateTime (read "2024-05-01 10:00:00") (Just utc)
       in dateTimeUtcTimeAssuming utc _a === dateTimeUtcTimeAssuming utc _b .&&. _a =/= _b
  ]
