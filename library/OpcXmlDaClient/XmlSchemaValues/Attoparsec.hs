module OpcXmlDaClient.XmlSchemaValues.Attoparsec
  ( dateTime,
    time,
    date,
    duration,
    float,
    double,
    decimal,
  )
where

import qualified Attoparsec.Data as Ad
import Data.Attoparsec.Text hiding (decimal, double)
import qualified Data.Text as Text
import Data.Time (LocalTime (..), localTimeToUTC, utc)
import qualified Data.Time.Format.ISO8601 as Iso8601
import GHC.Float (double2Float)
import OpcXmlDaClient.Base.Prelude
import OpcXmlDaClient.XmlSchemaValues.Types
import qualified OpcXmlDaClient.XmlSchemaValues.Util.TimeMath as TimeMath

-- |
-- XML Schema dateTime.
--
-- The timezone is optional. A value without one is interpreted as UTC.
-- This is an assumption: OPC XML-DA timestamps are UTC by convention,
-- whereas XML Schema leaves such values \"local\" to an unstated zone.
--
-- Consumes the whole input, ignoring surrounding whitespace.
--
-- https://www.w3.org/TR/xmlschema-2/#dateTime
dateTime :: Parser UTCTime
dateTime = do
  skipSpace
  _day <- Ad.dayInISO8601
  char 'T'
  _timeOfDay <- Ad.timeOfDayInISO8601
  _timeZone <- optional Ad.timeZoneInISO8601
  skipSpace
  endOfInput
  return $ localTimeToUTC (fromMaybe utc _timeZone) (LocalTime _day _timeOfDay)

-- |
-- XML Schema time.
--
-- https://www.w3.org/TR/xmlschema-2/#time
time :: Parser Time
time = do
  _timeOfDay <- Ad.timeOfDayInISO8601
  _timeZone <- optional Ad.timeZoneInISO8601
  return $ Time _timeOfDay _timeZone

-- |
-- XML Schema date.
--
-- https://www.w3.org/TR/xmlschema-2/#date
date :: Parser Date
date = do
  _applyNeg <- fmap TimeMath.negateDay <$ char '-' <|> pure id
  _day <- _applyNeg Ad.dayInISO8601
  _timeZone <- optional Ad.timeZoneInISO8601
  return $ Date _day _timeZone

-- |
-- XML Schema duration.
--
-- https://www.w3.org/TR/xmlschema-2/#duration
duration :: Parser Duration
duration = do
  _pos <- False <$ char '-' <|> pure True
  _textRemainder <- takeText
  _diff <- Iso8601.iso8601ParseM $ Text.unpack _textRemainder
  return $ Duration _pos _diff

-- |
-- XML Schema float.
--
-- Same as 'double', rounded to the precision of 'Float'.
--
-- https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#float
float :: Parser Float
float =
  -- Not "realToFrac", since that one loses NaN and the sign of zero unless it is optimized
  double2Float <$> double

-- |
-- XML Schema double.
--
-- Besides the numbers there are the special values @INF@, @-INF@ and @NaN@.
-- XML Schema 1.0 does not have @+INF@, which was introduced in 1.1.
--
-- Consumes the whole input, ignoring surrounding whitespace.
-- Otherwise values like @1,5@ would silently be read as 1.
--
-- https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#double
double :: Parser Double
double =
  skipSpace *> (special <|> optionalIntegerPart number) <* skipSpace <* endOfInput
  where
    special =
      asum
        [ (1 / 0) <$ string "INF",
          (-1 / 0) <$ string "-INF",
          (0 / 0) <$ string "NaN"
        ]
    -- The sign is handled separately to preserve it in the negative zero
    number = do
      _negative <- (== Just '-') <$> peekChar
      _value <- Ad.double
      return $ if _negative then negate (abs _value) else _value

-- |
-- XML Schema decimal.
--
-- Is lenient: accepts an exponent and ignores whatever follows the number.
--
-- https://www.w3.org/TR/2004/REC-xmlschema-2-20041028/#decimal
decimal :: Parser Scientific
decimal =
  skipSpace *> optionalIntegerPart Ad.scientific

-- |
-- Let the parser of a number also accept the ones starting with a decimal point: @-.5@.
optionalIntegerPart :: Parser a -> Parser a
optionalIntegerPart _number =
  _number <|> do
    _sign <- string "-" <|> string "+" <|> pure ""
    char '.'
    _fraction <- takeWhile1 isDigit
    _exponent <- fmap fst $ match $ optional $ satisfy (inClass "eE") *> Ad.signedIntegral @Integer
    either fail return $ parseOnly _number $ _sign <> "0." <> _fraction <> _exponent
