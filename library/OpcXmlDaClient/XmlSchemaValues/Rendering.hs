module OpcXmlDaClient.XmlSchemaValues.Rendering
  ( dateTime,
    time,
    date,
    duration,
  )
where

import qualified Data.Time.Format.ISO8601 as Iso8601
import OpcXmlDaClient.Base.Prelude
import OpcXmlDaClient.XmlSchemaValues.Types
import TextBuilder

dateTime :: UTCTime -> TextBuilder
dateTime = iso8601Show

time :: Time -> TextBuilder
time (Time a b) = iso8601Show a <> foldMap iso8601Show b

date :: Date -> TextBuilder
date (Date a b) = iso8601Show a <> foldMap iso8601Show b

duration :: Duration -> TextBuilder
duration (Duration a b) = bool (mappend "-") id a $ iso8601Show b

iso8601Show :: Iso8601.ISO8601 a => a -> TextBuilder
iso8601Show = fromString . Iso8601.iso8601Show
