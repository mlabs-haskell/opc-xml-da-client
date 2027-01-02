module OpcXmlDaClient.XmlSchemaValues.Rendering
  ( dateTime,
    time,
    date,
    duration,
  )
where

import Data.Time (timeZoneMinutes)
import qualified Data.Time.Format.ISO8601 as Iso8601
import OpcXmlDaClient.Base.Prelude
import OpcXmlDaClient.XmlSchemaValues.Types
import TextBuilder

-- |
-- A zero offset is rendered as @Z@.
-- A value without a timezone is rendered without a designator.
dateTime :: DateTime -> TextBuilder
dateTime (DateTime a b) = iso8601Show a <> foldMap designator b
  where
    designator x = if timeZoneMinutes x == 0 then "Z" else iso8601Show x

time :: Time -> TextBuilder
time (Time a b) = iso8601Show a <> foldMap iso8601Show b

date :: Date -> TextBuilder
date (Date a b) = iso8601Show a <> foldMap iso8601Show b

duration :: Duration -> TextBuilder
duration (Duration a b) = bool (mappend "-") id a $ iso8601Show b

iso8601Show :: Iso8601.ISO8601 a => a -> TextBuilder
iso8601Show = fromString . Iso8601.iso8601Show
