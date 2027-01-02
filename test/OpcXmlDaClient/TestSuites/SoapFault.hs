module OpcXmlDaClient.TestSuites.SoapFault (tests) where

import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified OpcXmlDaClient
import OpcXmlDaClient.Base.Prelude
import OpcXmlDaClient.Protocol.Types
import qualified OpcXmlDaClient.Protocol.XmlParsing as XmlParsing
import Test.Tasty
import Test.Tasty.HUnit
import qualified Text.XML as Xml
import qualified XmlParser as Xp

-- |
-- Parsing of SOAP faults of both versions of the protocol,
-- including the malformed ones, which are tolerated on purpose.
tests :: [TestTree]
tests =
  [ testGroup
      "Codes"
      [ testCase "Standard code" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" plain12Sender,
        testCase "All standard codes" $
          for_
            [ ("VersionMismatch", VersionMismatchStdSoapFaultCode),
              ("MustUnderstand", MustUnderstandStdSoapFaultCode),
              ("DataEncodingUnknown", DataEncodingUnknownStdSoapFaultCode),
              ("Sender", SenderStdSoapFaultCode),
              ("Receiver", ReceiverStdSoapFaultCode)
            ]
            $ \(name, code) ->
              assertFault (#std code) "" $
                soap12Fault ("<env:Code><env:Value>env:" <> name <> "</env:Value></env:Code>"),
        testCase "Whitespace around the code" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" whitespaceAroundQName,
        testCase "Header present in the response" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" withHeader,
        testCase "OPC code in place of a standard one" $
          assertFault (#custom (NamespacedQName opcNs "E_NOSUBSCRIPTION")) "No subscription" legacyOpcCodeInValue,
        testCase "OPC code in place of a standard one has no subcodes" $ do
          assertSubcodes [] legacyOpcCodeInValue
          assertSubcodes [] localPrefixOnCodeValueOpc
          assertSubcodes [] localPrefixOnFaultcodeOpc
          let input = soap11Fault "<faultcode>E_NOSUBSCRIPTION</faultcode><faultstring>No subscription</faultstring>"
          assertFault (#custom (UnnamespacedQName "E_NOSUBSCRIPTION")) "No subscription" input
          assertSubcodes [] input,
        testCase "Unknown code in the envelope namespace preserves the reason" $ do
          fault <- expectFault unknownCodeInSoapNamespace
          assertEqual "reason" "Bad request" (#reason fault),
        testCase "Unknown code in the envelope namespace is custom" $ do
          assertFault (#custom (NamespacedQName soap12Ns "Client")) "Bad request" unknownCodeInSoapNamespace
          assertFault (#custom (NamespacedQName soap11Ns "Sender.Foo")) "Bad request" $
            soap11Fault "<faultcode>soap:Sender.Foo</faultcode><faultstring>Bad request</faultstring>"
          assertSubcodes [] $
            soap11Fault "<faultcode>soap:Sender.Foo</faultcode><faultstring>Bad request</faultstring>"
      ],
    testGroup
      "Subcodes"
      [ testCase "None" $ do
          assertSubcodes [] plain12Sender
          assertSubcodes [] plain11Client,
        testCase "One level" $ do
          assertSubcodes [opcName "E_BUSY"] subcodeBusy
          assertSubcodes [opcName "E_NOSUBSCRIPTION"] subcodeNoSubscription,
        testCase "Two levels are ordered from the outermost" $ do
          assertSubcodes [opcName "E_BUSY", NamespacedQName "urn:example:vendor" "QueueFull"] nestedSubcodeQueueFull
          assertSubcodes [opcName "E_BUSY", NamespacedQName "urn:example:vendor" "DiskFull"] nestedSubcodeDiskFull,
        testCase "Faults differing only in the subcode are different" $
          assertDistinctFaults (#std SenderStdSoapFaultCode) subcodeBusy subcodeNoSubscription,
        testCase "Faults differing only in the second-level subcode are different" $
          assertDistinctFaults (#std ReceiverStdSoapFaultCode) nestedSubcodeQueueFull nestedSubcodeDiskFull,
        testCase "OPC errors of a conformant server" $
          for_ ["E_NOSUBSCRIPTION", "E_BUSY", "E_TIMEDOUT"] $ \name -> do
            assertFault (#std SenderStdSoapFaultCode) "..." (conformantOpcFault name)
            assertSubcodes [opcName name] (conformantOpcFault name),
        testCase "Subcode without a value is skipped" $
          assertSubcodes [opcName "E_BUSY"] $
            subcodeFault "<env:Subcode><env:Subcode><env:Value xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">opc:E_BUSY</env:Value></env:Subcode></env:Subcode>",
        testCase "Malformed subcode is preserved as is" $ do
          assertSubcodes [UnnamespacedQName "opc:E_BUSY"] $
            subcodeFault "<env:Subcode><env:Value>opc:E_BUSY</env:Value></env:Subcode>"
          assertSubcodes [UnnamespacedQName "server is busy"] $
            subcodeFault "<env:Subcode><env:Value> server is busy </env:Value></env:Subcode>"
          assertSubcodes [] $
            subcodeFault "<env:Subcode><env:Value/></env:Subcode>"
      ],
    testGroup
      "Namespace scope of codes"
      [ testCase "Prefix declared on Code/Value, standard code" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" localPrefixOnCodeValue,
        testCase "Prefix declared on Code/Value, OPC code" $
          assertFault (#custom (NamespacedQName opcNs "E_NOSUBSCRIPTION")) "No subscription" localPrefixOnCodeValueOpc,
        testCase "Declaration on any of the enclosing elements" $ do
          let expected = NamespacedQName "urn:scope" "Foo"
              prefix = (" xmlns:p=\"urn:scope\"", "p:Foo")
              byDefault = (" xmlns=\"urn:scope\"", "Foo")
          for_ (liftA2 (,) [prefix, byDefault] [1 .. 5]) $ \((declaration, name), level) ->
            assertFault (#custom expected) "" $
              declaredAtLevel level declaration $
                "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"{1}><env:Body{2}><env:Fault{3}><env:Code{4}><env:Value{5}>" <> name <> "</env:Value></env:Code></env:Fault></env:Body></env:Envelope>"
          for_ (liftA2 (,) [prefix, byDefault] [1 .. 7]) $ \((declaration, name), level) ->
            assertSubcodes [expected] $
              declaredAtLevel level declaration $
                "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"{1}><env:Body{2}><env:Fault{3}><env:Code{4}><env:Value>env:Sender</env:Value><env:Subcode{5}><env:Subcode{6}><env:Value{7}>" <> name <> "</env:Value></env:Subcode></env:Subcode></env:Code></env:Fault></env:Body></env:Envelope>"
          -- With a default namespace declared on it "faultcode" would be a different element.
          for_ (fmap (prefix,) [1 .. 4] <> fmap (byDefault,) [1 .. 3]) $ \((declaration, name), level) ->
            assertFault (#custom expected) "" $
              declaredAtLevel level declaration $
                "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"{1}><soap:Body{2}><soap:Fault{3}><faultcode{4}>" <> name <> "</faultcode></soap:Fault></soap:Body></soap:Envelope>",
        testCase "Unprefixed OPC code with and without a default namespace" $
          for_
            [ "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"{1}><env:Body><env:Fault><env:Code><env:Value>E_NOSUBSCRIPTION</env:Value></env:Code></env:Fault></env:Body></env:Envelope>",
              "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"{1}><soap:Body><soap:Fault><faultcode>E_NOSUBSCRIPTION</faultcode></soap:Fault></soap:Body></soap:Envelope>"
            ]
            $ \template -> do
              assertFault (#custom (UnnamespacedQName "E_NOSUBSCRIPTION")) "" $
                declaredAtLevel 1 "" template
              assertFault (#custom (opcName "E_NOSUBSCRIPTION")) "" $
                declaredAtLevel 1 " xmlns=\"http://opcfoundation.org/webservices/XMLDA/1.0/\"" template,
        testCase "Prefix declared on Subcode/Value does not affect the code" $
          assertFault (#std SenderStdSoapFaultCode) "No subscription" localPrefixOnSubcodeNoSubscription,
        testCase "Prefix declared on Subcode/Value, different subcodes" $
          assertDistinctFaults (#std SenderStdSoapFaultCode) localPrefixOnSubcodeBusy localPrefixOnSubcodeNoSubscription,
        testCase "Prefix rebound on Code/Value" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" reboundPrefix,
        testCase "Prefix rebound on Subcode/Value" $
          assertSubcodes [NamespacedQName "urn:inner" "Code"] $
            subcodeFault "<env:Subcode xmlns:p=\"urn:outer\"><env:Value xmlns:p=\"urn:inner\">p:Code</env:Value></env:Subcode>",
        testCase "Declarations do not leak out of the element" $
          assertSubcodes [NamespacedQName "urn:inner" "First", NamespacedQName "urn:outer" "Second"] $
            subcodeFault "<env:Subcode xmlns:p=\"urn:outer\"><env:Value xmlns:p=\"urn:inner\">p:First</env:Value><env:Subcode><env:Value>p:Second</env:Value></env:Subcode></env:Subcode>",
        testCase "Unprefixed standard code takes the default namespace" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" defaultNamespaceQName,
        testCase "Unprefixed subcode takes the default namespace" $
          assertSubcodes [opcName "E_BUSY"] $
            subcodeFault "<env:Subcode><env:Value xmlns=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">E_BUSY</env:Value></env:Subcode>",
        testCase "Unprefixed subcode without a default namespace" $ do
          assertSubcodes [UnnamespacedQName "E_BUSY"] $
            subcodeFault "<env:Subcode><env:Value>E_BUSY</env:Value></env:Subcode>"
          assertSubcodes [UnnamespacedQName "E_BUSY"] $
            subcodeFault "<env:Subcode xmlns=\"urn:outer\"><env:Value xmlns=\"\">E_BUSY</env:Value></env:Subcode>",
        testCase "The xml prefix needs no declaration" $ do
          let expected = #custom (NamespacedQName "http://www.w3.org/XML/1998/namespace" "code")
          assertFault expected "" $ soap12Fault "<env:Code><env:Value>xml:code</env:Value></env:Code>"
          assertFault expected "" $ soap11Fault "<faultcode>xml:code</faultcode>",
        testCase "QName in an attribute is resolved in the scope of its element" $ do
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
      ],
    testGroup
      "Reasons"
      [ testCase "The main one is the first one in the document" $ do
          assertFault (#std SenderStdSoapFaultCode) "Ungueltige Anfrage" germanThenEnglish
          assertFault (#std SenderStdSoapFaultCode) "Bad request" englishThenGerman,
        testCase "All with their languages" $ do
          assertReasons [SoapFaultReason (Just "de") "Ungueltige Anfrage", SoapFaultReason (Just "en") "Bad request"] germanThenEnglish
          assertReasons [SoapFaultReason (Just "en") "Bad request", SoapFaultReason (Just "de") "Ungueltige Anfrage"] englishThenGerman
          assertReasons [SoapFaultReason Nothing "Bad request"] $
            soap12Fault "<env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text>Bad request</env:Text></env:Reason>"
          assertReasons [SoapFaultReason Nothing "Bad request"] plain11Client,
        testCase "Faults differing only in the second reason are different" $
          assertDistinctFaults (#std SenderStdSoapFaultCode) germanThenEnglish germanThenOtherEnglish,
        testCase "Faults differing only in the language are different" $
          assertDistinctFaults (#std SenderStdSoapFaultCode) textTaggedEnglish textTaggedGerman,
        testCase "Missing" $ do
          assertFault (#std SenderStdSoapFaultCode) "" missingReason
          assertReasons [] missingReason
          assertReasons [SoapFaultReason (Just "en") ""] emptyReasonText,
        testCase "Missing is distinguishable from empty" $
          assertDistinctFaults (#std SenderStdSoapFaultCode) missingReason emptyReasonText
      ],
    testGroup
      "Detail, node and role"
      [ testCase "Detail" $
          assertDetail (Just (Xml.Element (soap12Name "Detail") mempty [Xml.NodeElement (Xml.Element (Xml.Name "MaxTime" (Just "http://www.example.org/timeouts") (Just "m")) (fromList [("xmlns:m", "http://www.example.org/timeouts")]) [Xml.NodeContent "P5M"])])) detailFiveMinutes,
        testCase "Attributes of the detail" $
          assertDetail (Just (Xml.Element (soap12Name "Detail") (fromList [("a", "b")]) [])) $
            soap12Fault "<env:Code><env:Value>env:Sender</env:Value></env:Code><env:Detail a=\"b\"/>",
        testCase "Missing detail is distinguishable from empty" $ do
          assertDetail Nothing plain12Sender
          assertDetail (Just (Xml.Element (soap12Name "Detail") mempty [])) $
            soap12Fault "<env:Code><env:Value>env:Sender</env:Value></env:Code><env:Detail/>",
        testCase "Faults differing only in the detail are different" $
          assertDistinctFaults (#std SenderStdSoapFaultCode) detailFiveMinutes detailTenMinutes,
        testCase "Node and role" $ do
          assertNodeAndRole (Just "http://example.org/proxy") (Just "http://www.w3.org/2003/05/soap-envelope/role/next") nodeProxyRoleNext
          assertNodeAndRole Nothing Nothing plain12Sender,
        testCase "Faults differing only in the node are different" $
          assertDistinctFaults (#std ReceiverStdSoapFaultCode) nodeProxyRoleNext nodeGatewayRoleNext,
        testCase "Faults differing only in the role are different" $
          assertDistinctFaults (#std ReceiverStdSoapFaultCode) nodeProxyRoleNext nodeProxyRoleUltimate
      ],
    testGroup
      "SOAP 1.1"
      [ testCase "Standard code" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" plain11Client,
        testCase "All standard codes" $
          for_
            [ ("VersionMismatch", VersionMismatchStdSoapFaultCode),
              ("MustUnderstand", MustUnderstandStdSoapFaultCode),
              ("Client", SenderStdSoapFaultCode),
              ("Server", ReceiverStdSoapFaultCode)
            ]
            $ \(name, code) ->
              assertFault (#std code) "" $
                soap11Fault ("<faultcode>soap:" <> name <> "</faultcode>"),
        testCase "Refined code preserves the reason" $ do
          fault <- expectFault dottedFaultcode
          assertEqual "reason" "Login required" (#reason fault),
        testCase "Refined code is a standard one" $
          assertFault (#std SenderStdSoapFaultCode) "Login required" dottedFaultcode,
        testCase "Refinements of the code are subcodes" $ do
          assertSubcodes [NamespacedQName soap11Ns "Authentication"] dottedFaultcode
          let input = soap11Fault "<faultcode>soap:Server.Database.Timeout</faultcode>"
          assertFault (#std ReceiverStdSoapFaultCode) "" input
          assertSubcodes [NamespacedQName soap11Ns "Database", NamespacedQName soap11Ns "Timeout"] input,
        testCase "Prefix declared on faultcode, standard code" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" localPrefixOnFaultcode,
        testCase "Prefix declared on faultcode, OPC code" $
          assertFault (#custom (NamespacedQName opcNs "E_NOSUBSCRIPTION")) "No subscription" localPrefixOnFaultcodeOpc,
        testCase "Default namespace undeclared on the children of Fault" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" undeclaredDefaultNamespace,
        testCase "Qualification of the children of Fault" $ do
          let undeclared = " xmlns=\"\""
              other = " xmlns=\"urn:other\""
              soap11Default = " xmlns=\"http://schemas.xmlsoap.org/soap/envelope/\""
          for_
            [ ("no default namespace", "", "", "", "", ""),
              ("undeclared without a default namespace", "", "", "", "", undeclared),
              ("undeclared default namespace", "", other, "", "", undeclared),
              ("default namespace undeclared on Body", "", undeclared, "", "", ""),
              ("default namespace of Envelope undeclared on Fault", other, "", undeclared, "", ""),
              ("default namespace of Body undeclared on Fault", "", other, undeclared, "", ""),
              ("envelope namespace undeclared on Fault", soap11Default, "", undeclared, "", ""),
              ("different default namespaces, undeclared on the children", other, "", " xmlns=\"urn:another\"", "", undeclared),
              ("default namespace of Fault", "", "", other, "", ""),
              ("envelope namespace by default", "", soap11Default, "", "", ""),
              ("envelope namespace by prefix", "", "", "", "soap:", "")
            ]
            $ \(title, envelopeAttributes, bodyAttributes, faultAttributes, prefix, attributes) -> do
              let child name content =
                    "<" <> prefix <> name <> attributes <> ">" <> content <> "</" <> prefix <> name <> ">"
                  input =
                    "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"" <> envelopeAttributes <> "><soap:Body" <> bodyAttributes <> "><soap:Fault" <> faultAttributes <> ">"
                      <> child "faultcode" "soap:Client"
                      <> child "faultstring" "Bad request"
                      <> child "faultactor" "urn:actor"
                      <> child "detail" "Details"
                      <> "</soap:Fault></soap:Body></soap:Envelope>"
              fault <- expectFault input
              assertEqual (title <> ": name of the detail") (Just "detail") (fmap (Xml.nameLocalName . Xml.elementName) (#detail fault))
              let detail = Xml.Element (maybe "" Xml.elementName (#detail fault)) (maybe mempty Xml.elementAttributes (#detail fault)) [Xml.NodeContent "Details"]
              assertEqual
                title
                (SoapFault (#std SenderStdSoapFaultCode) "Bad request" mempty (pure (SoapFaultReason Nothing "Bad request")) Nothing (Just "urn:actor") (Just detail))
                fault,
        testCase "Detail" $
          assertDetail (Just (Xml.Element "detail" mempty [Xml.NodeContent "E_BUSY"])) $
            soap11Fault "<faultcode>soap:Server</faultcode><faultstring>Busy</faultstring><detail>E_BUSY</detail>",
        testCase "Actor is the role" $ do
          assertNodeAndRole Nothing (Just "http://example.org/proxy") $
            soap11Fault "<faultcode>soap:Server</faultcode><faultstring>Busy</faultstring><faultactor> http://example.org/proxy </faultactor>"
          assertNodeAndRole Nothing Nothing plain11Client
      ],
    testGroup
      "Leniency"
      [ testCase "Comment before the code" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" commentBeforeValue,
        testCase "Text after a child element is not a part of the code" $ do
          for_ ["env:Sender<env:Other/>Foo", "<!-- c -->env:Sender<env:Other/> some text", "env:<?p i?>Sender<env:Other/>Foo", "env:Sender<!-- c --> some text"] $ \content ->
            assertFault (#std SenderStdSoapFaultCode) "" $
              soap12Fault ("<env:Code><env:Value>" <> content <> "</env:Value></env:Code>")
          for_ ["soap:Client<soap:other/>Foo", "soap:Client<soap:other/>.Foo", "<!-- c -->soap:Client<soap:other/> some text"] $ \content -> do
            let input = soap11Fault ("<faultcode>" <> content <> "</faultcode>")
            assertFault (#std SenderStdSoapFaultCode) "" input
            assertSubcodes [] input
          assertSubcodes [UnnamespacedQName "E_BUSY"] $
            subcodeFault "<env:Subcode><env:Value><!-- c -->E_BUSY<env:Other/>Foo</env:Value></env:Subcode>",
        testCase "Unicode space, which is not a white space in XML, is a part of the code" $ do
          assertFault (#custom (UnnamespacedQName "E\x1680X")) "" $
            soap12Fault "<env:Code><env:Value>E&#x1680;X</env:Value></env:Code>"
          assertFault (#custom (UnnamespacedQName "E\x1680X")) "" $
            soap11Fault "<faultcode>E&#x1680;X</faultcode>"
          assertFault (#custom (UnnamespacedQName "E\x1680")) "" $
            soap12Fault "<env:Code><env:Value>E&#x1680; </env:Value></env:Code>"
          assertFault (#custom (NamespacedQName soap12Ns "\x1680")) "" $
            soap11Fault "<faultcode xmlns:p=\"http://www.w3.org/2003/05/soap-envelope\">p:&#x1680;</faultcode>",
        testCase "Unicode spaces around the code" $ do
          assertFault (#std SenderStdSoapFaultCode) "" $
            soap12Fault "<env:Code><env:Value>&#xA0;env:Sender&#xA0;</env:Value></env:Code>"
          assertFault (#std SenderStdSoapFaultCode) "" $
            soap12Fault "<env:Code><env:Value>&#x1680;env:Sender &#x1680;</env:Value></env:Code>",
        testCase "Comment before the reason" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" commentBeforeText,
        testCase "Comment inside of the reason" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" commentInsideText,
        testCase "Processing instruction and CDATA" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" $
            soap12Fault "<env:Code><env:Value>env:<?p i?>Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\"><?p i?>Bad <![CDATA[req]]><!-- c -->uest</env:Text></env:Reason>",
        testCase "Comment inside of the SOAP 1.1 code and reason" $
          assertFault (#std SenderStdSoapFaultCode) "Bad request" $
            soap11Fault "<faultcode><!-- c -->soap:<!-- c -->Client</faultcode><faultstring><!-- c -->Bad <!-- c -->request</faultstring>"
      ],
    testGroup
      "Rendering"
      [ testCase "Error mentions the subcodes" $ do
          let render = fmap (showText . OpcXmlDaClient.SoapError) . expectFault
          withSubcode <- render (conformantOpcFault "E_NOSUBSCRIPTION")
          assertBool (Text.unpack withSubcode) (Text.isInfixOf "E_NOSUBSCRIPTION" withSubcode)
          withoutSubcode <- render plain12Sender
          assertEqual "" "SOAP fault response with code: StdSoapFaultCode SenderStdSoapFaultCode. Reason: Bad request" withoutSubcode
      ]
  ]

-- * Assertions

parseResponse :: ByteString -> Either Text (Either SoapFault SubscriptionCancelResponse)
parseResponse =
  Xp.parseByteString XmlParsing.subscriptionCancelResponse

expectFault :: ByteString -> IO SoapFault
expectFault input =
  case parseResponse input of
    Right (Left fault) -> return fault
    result -> assertFailure ("Expected a SOAP fault, but got: " <> show result)

assertFault :: SoapFaultCode -> Text -> ByteString -> Assertion
assertFault code reason input = do
  fault <- expectFault input
  assertEqual "code" code (#code fault)
  assertEqual "reason" reason (#reason fault)

assertDistinctFaults :: SoapFaultCode -> ByteString -> ByteString -> Assertion
assertDistinctFaults code input1 input2 = do
  fault1 <- expectFault input1
  fault2 <- expectFault input2
  assertEqual "code of the first fault" code (#code fault1)
  assertEqual "code of the second fault" code (#code fault2)
  assertBool ("Expected different faults, but both are: " <> show fault1) (fault1 /= fault2)

assertSubcodes :: [QName] -> ByteString -> Assertion
assertSubcodes subcodes input = do
  fault <- expectFault input
  assertEqual "subcodes" subcodes (toList (#subcodes fault))

assertReasons :: [SoapFaultReason] -> ByteString -> Assertion
assertReasons reasons input = do
  fault <- expectFault input
  assertEqual "reasons" reasons (toList (#reasons fault))

assertNodeAndRole :: Maybe Text -> Maybe Text -> ByteString -> Assertion
assertNodeAndRole node role input = do
  fault <- expectFault input
  assertEqual "node" node (#node fault)
  assertEqual "role" role (#role fault)

assertDetail :: Maybe Xml.Element -> ByteString -> Assertion
assertDetail detail input = do
  fault <- expectFault input
  assertEqual "detail" detail (#detail fault)

-- * Fixtures

opcNs :: Text
opcNs =
  "http://opcfoundation.org/webservices/XMLDA/1.0/"

soap12Ns :: Text
soap12Ns =
  "http://www.w3.org/2003/05/soap-envelope"

soap11Ns :: Text
soap11Ns =
  "http://schemas.xmlsoap.org/soap/envelope/"

soap12Name :: Text -> Xml.Name
soap12Name name =
  Xml.Name name (Just soap12Ns) (Just "env")

opcName :: Text -> QName
opcName =
  NamespacedQName opcNs

-- |
-- SOAP 1.2 response with the provided contents of Fault.
soap12Fault :: ByteString -> ByteString
soap12Fault contents =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault>" <> contents <> "</env:Fault></env:Body></env:Envelope>"

-- |
-- SOAP 1.1 response with the provided contents of Fault.
soap11Fault :: ByteString -> ByteString
soap11Fault contents =
  "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"><soap:Body><soap:Fault>" <> contents <> "</soap:Fault></soap:Body></soap:Envelope>"

-- |
-- Fill the numbered placeholders of a template:
-- the one with the provided number gets the declaration and the others get nothing.
declaredAtLevel :: Int -> Text -> Text -> ByteString
declaredAtLevel level declaration =
  TextEncoding.encodeUtf8 . flip (foldr fill) [1 .. 7]
  where
    fill n = Text.replace ("{" <> showText n <> "}") (if n == level then declaration else "")

-- |
-- Sender fault with the provided Subcode element.
subcodeFault :: ByteString -> ByteString
subcodeFault subcode =
  soap12Fault ("<env:Code><env:Value>env:Sender</env:Value>" <> subcode <> "</env:Code><env:Reason><env:Text xml:lang=\"en\">...</env:Text></env:Reason>")

-- |
-- The form, in which a conformant server reports OPC error codes.
conformantOpcFault :: Text -> ByteString
conformantOpcFault name =
  subcodeFault ("<env:Subcode><env:Value xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">opc:" <> TextEncoding.encodeUtf8 name <> "</env:Value></env:Subcode>")

plain12Sender :: ByteString
plain12Sender =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

plain11Client :: ByteString
plain11Client =
  "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"><soap:Body><soap:Fault><faultcode>soap:Client</faultcode><faultstring>Bad request</faultstring></soap:Fault></soap:Body></soap:Envelope>"

legacyOpcCodeInValue :: ByteString
legacyOpcCodeInValue =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\" xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\"><env:Body><env:Fault><env:Code><env:Value>opc:E_NOSUBSCRIPTION</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">No subscription</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

whitespaceAroundQName :: ByteString
whitespaceAroundQName =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>\n  env:Sender\n  </env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

withHeader :: ByteString
withHeader =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Header><h:Trace xmlns:h=\"urn:example:ext\">1</h:Trace></env:Header><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

subcodeBusy :: ByteString
subcodeBusy =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\" xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value><env:Subcode><env:Value>opc:E_BUSY</env:Value></env:Subcode></env:Code><env:Reason><env:Text xml:lang=\"en\">Failed</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

subcodeNoSubscription :: ByteString
subcodeNoSubscription =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\" xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value><env:Subcode><env:Value>opc:E_NOSUBSCRIPTION</env:Value></env:Subcode></env:Code><env:Reason><env:Text xml:lang=\"en\">Failed</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

nestedSubcodeQueueFull :: ByteString
nestedSubcodeQueueFull =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\" xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\" xmlns:v=\"urn:example:vendor\"><env:Body><env:Fault><env:Code><env:Value>env:Receiver</env:Value><env:Subcode><env:Value>opc:E_BUSY</env:Value><env:Subcode><env:Value>v:QueueFull</env:Value></env:Subcode></env:Subcode></env:Code><env:Reason><env:Text xml:lang=\"en\">Busy</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

nestedSubcodeDiskFull :: ByteString
nestedSubcodeDiskFull =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\" xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\" xmlns:v=\"urn:example:vendor\"><env:Body><env:Fault><env:Code><env:Value>env:Receiver</env:Value><env:Subcode><env:Value>opc:E_BUSY</env:Value><env:Subcode><env:Value>v:DiskFull</env:Value></env:Subcode></env:Subcode></env:Code><env:Reason><env:Text xml:lang=\"en\">Busy</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

localPrefixOnSubcodeNoSubscription :: ByteString
localPrefixOnSubcodeNoSubscription =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value><env:Subcode><env:Value xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">opc:E_NOSUBSCRIPTION</env:Value></env:Subcode></env:Code><env:Reason><env:Text xml:lang=\"en\">No subscription</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

localPrefixOnSubcodeBusy :: ByteString
localPrefixOnSubcodeBusy =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value><env:Subcode><env:Value xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">opc:E_BUSY</env:Value></env:Subcode></env:Code><env:Reason><env:Text xml:lang=\"en\">No subscription</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

localPrefixOnCodeValue :: ByteString
localPrefixOnCodeValue =
  "<s:Envelope xmlns:s=\"http://www.w3.org/2003/05/soap-envelope\"><s:Body><s:Fault><s:Code><s:Value xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\">env:Sender</s:Value></s:Code><s:Reason><s:Text xml:lang=\"en\">Bad request</s:Text></s:Reason></s:Fault></s:Body></s:Envelope>"

localPrefixOnCodeValueOpc :: ByteString
localPrefixOnCodeValueOpc =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">opc:E_NOSUBSCRIPTION</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">No subscription</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

localPrefixOnFaultcode :: ByteString
localPrefixOnFaultcode =
  "<s:Envelope xmlns:s=\"http://schemas.xmlsoap.org/soap/envelope/\"><s:Body><s:Fault><faultcode xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\">soap:Client</faultcode><faultstring>Bad request</faultstring></s:Fault></s:Body></s:Envelope>"

localPrefixOnFaultcodeOpc :: ByteString
localPrefixOnFaultcodeOpc =
  "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"><soap:Body><soap:Fault><faultcode xmlns:opc=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">opc:E_NOSUBSCRIPTION</faultcode><faultstring>No subscription</faultstring></soap:Fault></soap:Body></soap:Envelope>"

reboundPrefix :: ByteString
reboundPrefix =
  "<s:Envelope xmlns:s=\"http://www.w3.org/2003/05/soap-envelope\" xmlns:c=\"http://opcfoundation.org/webservices/XMLDA/1.0/\"><s:Body><s:Fault><s:Code><s:Value xmlns:c=\"http://www.w3.org/2003/05/soap-envelope\">c:Sender</s:Value></s:Code><s:Reason><s:Text xml:lang=\"en\">Bad request</s:Text></s:Reason></s:Fault></s:Body></s:Envelope>"

defaultNamespaceQName :: ByteString
defaultNamespaceQName =
  "<Envelope xmlns=\"http://www.w3.org/2003/05/soap-envelope\"><Body><Fault><Code><Value>Sender</Value></Code><Reason><Text xml:lang=\"en\">Bad request</Text></Reason></Fault></Body></Envelope>"

commentBeforeValue :: ByteString
commentBeforeValue =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value><!-- c -->env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

commentBeforeText :: ByteString
commentBeforeText =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\"><!-- c -->Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

commentInsideText :: ByteString
commentInsideText =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad <!-- c -->request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

unknownCodeInSoapNamespace :: ByteString
unknownCodeInSoapNamespace =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Client</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

germanThenEnglish :: ByteString
germanThenEnglish =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"de\">Ungueltige Anfrage</env:Text><env:Text xml:lang=\"en\">Bad request</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

germanThenOtherEnglish :: ByteString
germanThenOtherEnglish =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"de\">Ungueltige Anfrage</env:Text><env:Text xml:lang=\"en\">Unknown item</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

englishThenGerman :: ByteString
englishThenGerman =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Bad request</env:Text><env:Text xml:lang=\"de\">Ungueltige Anfrage</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

textTaggedEnglish :: ByteString
textTaggedEnglish =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Timeout</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

textTaggedGerman :: ByteString
textTaggedGerman =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"de\">Timeout</env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

detailFiveMinutes :: ByteString
detailFiveMinutes =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Timeout</env:Text></env:Reason><env:Detail><m:MaxTime xmlns:m=\"http://www.example.org/timeouts\">P5M</m:MaxTime></env:Detail></env:Fault></env:Body></env:Envelope>"

detailTenMinutes :: ByteString
detailTenMinutes =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Timeout</env:Text></env:Reason><env:Detail><m:MaxTime xmlns:m=\"http://www.example.org/timeouts\">P10M</m:MaxTime></env:Detail></env:Fault></env:Body></env:Envelope>"

nodeProxyRoleNext :: ByteString
nodeProxyRoleNext =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Receiver</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Upstream down</env:Text></env:Reason><env:Node>http://example.org/proxy</env:Node><env:Role>http://www.w3.org/2003/05/soap-envelope/role/next</env:Role></env:Fault></env:Body></env:Envelope>"

nodeGatewayRoleNext :: ByteString
nodeGatewayRoleNext =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Receiver</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Upstream down</env:Text></env:Reason><env:Node>http://example.org/gateway</env:Node><env:Role>http://www.w3.org/2003/05/soap-envelope/role/next</env:Role></env:Fault></env:Body></env:Envelope>"

nodeProxyRoleUltimate :: ByteString
nodeProxyRoleUltimate =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Receiver</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\">Upstream down</env:Text></env:Reason><env:Node>http://example.org/proxy</env:Node><env:Role>http://www.w3.org/2003/05/soap-envelope/role/ultimateReceiver</env:Role></env:Fault></env:Body></env:Envelope>"

missingReason :: ByteString
missingReason =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code></env:Fault></env:Body></env:Envelope>"

emptyReasonText :: ByteString
emptyReasonText =
  "<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\"><env:Body><env:Fault><env:Code><env:Value>env:Sender</env:Value></env:Code><env:Reason><env:Text xml:lang=\"en\"></env:Text></env:Reason></env:Fault></env:Body></env:Envelope>"

dottedFaultcode :: ByteString
dottedFaultcode =
  "<soap:Envelope xmlns:soap=\"http://schemas.xmlsoap.org/soap/envelope/\"><soap:Body><soap:Fault><faultcode>soap:Client.Authentication</faultcode><faultstring>Login required</faultstring></soap:Fault></soap:Body></soap:Envelope>"

undeclaredDefaultNamespace :: ByteString
undeclaredDefaultNamespace =
  "<Envelope xmlns=\"http://schemas.xmlsoap.org/soap/envelope/\" xmlns:e=\"http://schemas.xmlsoap.org/soap/envelope/\"><Body><Fault><faultcode xmlns=\"\">e:Client</faultcode><faultstring xmlns=\"\">Bad request</faultstring></Fault></Body></Envelope>"
