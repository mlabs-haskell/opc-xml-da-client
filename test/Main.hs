module Main where

import OpcXmlDaClient.Base.Prelude
import qualified OpcXmlDaClient.TestSuites.HttpBinding as HttpBindingSuite
import qualified OpcXmlDaClient.TestSuites.Mocking as MockingSuite
import qualified OpcXmlDaClient.TestSuites.Protocol as ProtocolSuite
import qualified OpcXmlDaClient.TestSuites.SoapFault as SoapFaultSuite
import qualified OpcXmlDaClient.TestSuites.ValueParsing as ValueParsingSuite
import qualified OpcXmlDaClient.TestSuites.RequestEncoding as RequestEncodingSuite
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
        pure $ testGroup "HTTP binding" HttpBindingSuite.tests,
        pure $ testGroup "Request encoding" RequestEncodingSuite.tests,
        testGroup "Mocking server interactions" <$> MockingSuite.initTests
      ]
