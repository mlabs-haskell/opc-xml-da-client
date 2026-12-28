module OpcXmlDaClient.TestSuites.XmlSchemaValues where

import qualified Data.Attoparsec.Text as At
import Data.Time (timeZoneMinutes)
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
              Right (_comparable _dateTime) === fmap _comparable (At.parseOnly Attoparsec.dateTime _rendering)
  ]
