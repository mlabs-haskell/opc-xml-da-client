module Main where

import OpcXmlDaClient.Base.Prelude
import qualified OpcXmlDaClient.TestSuites.Mocking as MockingSuite
import qualified OpcXmlDaClient.TestSuites.Protocol as ProtocolSuite
import qualified OpcXmlDaClient.TestSuites.SoapFault as SoapFaultSuite
import qualified OpcXmlDaClient.TestSuites.ValueParsing as ValueParsingSuite
import qualified OpcXmlDaClient.TestSuites.XmlSchemaValues as XmlSchemaValuesSuite
import Test.QuickCheck.Instances ()
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main =
  defaultMain . testGroup ""
    =<< sequence
      [ testGroup "Protocol" <$> ProtocolSuite.initTests,
        pure $ testGroup "XML Schema" XmlSchemaValuesSuite.tests,
        pure $ testGroup "SOAP fault" SoapFaultSuite.tests,
        pure $ testGroup "Value parsing" ValueParsingSuite.tests,
        testGroup "Mocking server interactions" <$> MockingSuite.initTests
      ]
