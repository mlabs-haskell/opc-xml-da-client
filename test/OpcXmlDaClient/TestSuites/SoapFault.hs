module OpcXmlDaClient.TestSuites.SoapFault (tests) where

import OpcXmlDaClient.Base.Prelude
import OpcXmlDaClient.Protocol.Types
import qualified OpcXmlDaClient.Protocol.XmlParsing as XmlParsing
import Test.Tasty
import Test.Tasty.HUnit
import qualified XmlParser as Xp

-- |
-- Parsing of SOAP faults of both versions of the protocol,
-- including the malformed ones, which are tolerated on purpose.
tests :: [TestTree]
tests =
  [ testGroup
      "Namespace scope of codes"
      [ testCase "QName in an attribute is resolved in the scope of its element" $ do
          let parser = do
                scope <- XmlParsing.extendedNamespaceScope XmlParsing.emptyNamespaceScope
                Xp.childrenByName $
                  Xp.byName Nothing "b" $ do
                    scope <- XmlParsing.extendedNamespaceScope scope
                    Xp.attributesByName $ Xp.byName Nothing "type" $ XmlParsing.scopedQNameContent scope
          assertEqual "own prefix" (Right (NamespacedQName "urn:inner" "x")) $
            Xp.parseByteString parser "<a xmlns:p=\"urn:outer\"><b xmlns:p=\"urn:inner\" type=\"p:x\"/></a>"
          assertEqual "inherited prefix" (Right (NamespacedQName "urn:outer" "x")) $
            Xp.parseByteString parser "<a xmlns:p=\"urn:outer\"><b type=\"p:x\"/></a>"
          assertEqual "no prefix" (Right (UnnamespacedQName "x")) $
            Xp.parseByteString parser "<a xmlns:p=\"urn:outer\"><b type=\"x\"/></a>"
          assertEqual "unknown prefix" (Left "/b/@type: Namespace not found: q") $
            Xp.parseByteString parser "<a xmlns:p=\"urn:outer\"><b type=\"q:x\"/></a>"
      ]
  ]
