{-# LANGUAGE OverloadedLists #-}

-- |
-- How values in successful responses are parsed.
module OpcXmlDaClient.TestSuites.ValueParsing where

import qualified Data.Attoparsec.Text as Atto
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Vector as Vector
import OpcXmlDaClient.Base.Prelude hiding (Read)
import qualified OpcXmlDaClient.Protocol.Namespaces as Ns
import OpcXmlDaClient.Protocol.Types
import qualified OpcXmlDaClient.Protocol.XmlParsing as XmlParsing
import qualified OpcXmlDaClient.XmlSchemaValues.Attoparsec as XmlSchemaValuesAttoparsec
import OpcXmlDaClient.XmlSchemaValues.Types
import Test.Tasty
import Test.Tasty.HUnit
import qualified XmlParser as Xp

tests :: [TestTree]
tests =
  [ testGroup "dateTime" dateTimeTests,
    testGroup "character data" commentTests
  ]

-- * xsd:dateTime

-- Reading a value without a timezone as UTC is an assumption. XML Schema leaves
-- the zone of such a value undetermined, and a server may well mean its local time.

dateTimeTests :: [TestTree]
dateTimeTests =
  [ testCase "parser: no timezone is read as UTC" $
      parsesAs "2024-05-01 12:00:00 UTC" "2024-05-01T12:00:00",
    testCase "parser: no timezone, 3 fractional digits" $
      parsesAs "2024-05-01 12:00:00.123 UTC" "2024-05-01T12:00:00.123",
    testCase "parser: no timezone, 7 fractional digits (.NET)" $
      parsesAs "2024-05-01 12:00:00.1234567 UTC" "2024-05-01T12:00:00.1234567",
    testCase "response: item Timestamp with 7 fractional digits and no timezone" $
      assertItems
        (fmap #timestamp)
        [Just (utcTime "2024-05-01 11:59:59.1234567 UTC")]
        sevenDigitTimestampXml,
    testCase "response: zone-less RcvTime and ReplyTime" $
      assertRead
        (fmap (\r -> (#rcvTime r, #replyTime r)) . #readResult)
        (Just (utcTime "2024-05-01 12:00:00 UTC", utcTime "2024-05-01 12:00:01 UTC"))
        zonelessReplyBaseXml,
    testCase "response: zone-less item Timestamp" $
      assertItems
        (fmap #timestamp)
        [Just (utcTime "2024-05-01 11:59:59 UTC")]
        zonelessTimestampXml,
    testCase "response: zone-less StartTime in GetStatusResponse" $
      assertEqual
        ""
        (Right (Right (Just (utcTime "2024-05-01 08:00:00 UTC"))))
        ((fmap . fmap) (fmap #startTime . #status) (Xp.parseByteString XmlParsing.getStatusResponse zonelessStartTimeXml)),
    testCase "response: zone-less xsd:dateTime value" $
      assertItems
        (fmap #value)
        [Just (DateTimeValue (utcTime "2024-05-01 12:00:00.123 UTC"))]
        zonelessDateTimeValueXml,
    testCase "response: zone-less element in ArrayOfDateTime" $
      assertItems
        (fmap #value)
        [ Just
            ( ArrayOfDateTimeValue
                [utcTime "2024-05-01 12:00:00 UTC", utcTime "2024-05-01 13:00:00 UTC"]
            )
        ]
        zonelessArrayOfDateTimeXml,
    testCase "parser: Z" $
      parsesAs "2024-05-01 12:00:00 UTC" "2024-05-01T12:00:00Z",
    testCase "parser: +02:00" $
      parsesAs "2024-05-01 10:00:00 UTC" "2024-05-01T12:00:00+02:00",
    testCase "parser: -05:30" $
      parsesAs "2024-05-01 17:30:00 UTC" "2024-05-01T12:00:00-05:30",
    testCase "response: offsets in RcvTime and Timestamp" $
      assertRead
        (\r -> (fmap #rcvTime (#readResult r), fmap #timestamp (itemsOf r)))
        (Just (utcTime "2024-05-01 12:00:00 UTC"), [Just (utcTime "2024-05-01 11:59:59 UTC")])
        offsetTimesXml,
    -- Dropping the malformed timezone would silently give a wrong time
    testCase "parser: malformed timezone +1:00 is rejected" $
      rejects "2024-05-01T12:00:00+1:00",
    testCase "response: malformed timezone +1:00 fails the whole response" $
      assertFails
        (Xp.parseByteString XmlParsing.readResponse malformedZoneXml),
    testCase "parser: trailing junk after Z is rejected" $
      rejects "2024-05-01T12:00:00Zjunk",
    testCase "response: trailing junk after Z fails the whole response" $
      assertFails
        (Xp.parseByteString XmlParsing.readResponse junkAfterZoneXml),
    testCase "parser: surrounding whitespace is ignored" $
      parsesAs "2024-05-01 12:00:00 UTC" " 2024-05-01T12:00:00 \n",
    -- Behaviour deliberately left as is: XML Schema allows 24:00:00, meaning 00:00:00 of the next day
    testCase "parser: 24:00:00 is rejected" $
      rejects "2024-05-01T24:00:00Z",
    -- Behaviour deliberately left as is: XML Schema allows these years, but they are of little relevance
    testCase "parser: negative year is rejected" $
      rejects "-0001-05-01T12:00:00Z",
    testCase "parser: year above 9999 is rejected" $
      rejects "10000-05-01T12:00:00Z"
  ]

-- * Comments inside text

commentTests :: [TestTree]
commentTests =
  [ testCase "comment inside a string value" $
      assertItems (fmap #value) [Just (StringValue "Hello world")] commentInStringXml,
    testCase "comment inside an error Text" $
      assertRead
        (fmap #text . Vector.toList . #errors)
        [Just "Bad request"]
        commentInErrorTextXml,
    testCase "comment inside an int value" $
      assertItems (fmap #value) [Just (IntValue 1234)] commentInIntXml,
    testCase "processing instruction inside a string value" $
      assertItems (fmap #value) [Just (StringValue "Hello world")] $
        itemXml "<Value xsi:type='xsd:string'>Hello <?pi x?>world</Value>",
    testCase "CDATA and comments inside a string value" $
      assertItems (fmap #value) [Just (StringValue "a<b> c")] $
        itemXml "<Value xsi:type='xsd:string'><!-- c -->a<![CDATA[<b>]]><!-- c --> c<?pi?></Value>",
    testCase "string value of nothing but a comment is empty" $
      assertItems (fmap #value) [Just (StringValue "")] $
        itemXml "<Value xsi:type='xsd:string'><!-- c --></Value>",
    testCase "processing instruction, comment and CDATA inside an int value" $
      assertItems (fmap #value) [Just (IntValue 1234)] $
        itemXml "<Value xsi:type='xsd:int'><!-- c -->1<?pi?>2<![CDATA[3]]><!-- c -->4</Value>",
    testCase "comment inside a dateTime value" $
      assertItems (fmap #value) [Just (DateTimeValue (utcTime "2024-05-01 12:00:00 UTC"))] $
        itemXml "<Value xsi:type='xsd:dateTime'>2024-05-01<!-- c -->T12:00:00Z</Value>",
    testCase "comments inside array elements" $
      assertItems (fmap #value) [Just (ArrayOfIntValue [12, 34])] $
        itemXml "<Value xsi:type='o:ArrayOfInt'><int>1<!-- c -->2</int><!-- c --><int><?pi?>34</int></Value>",
    testCase "comment inside an anyType element" $
      assertItems (fmap #value) [Just (ArrayOfAnyTypeValue [Just (StringValue "ab")])] $
        itemXml "<Value xsi:type='o:ArrayOfAnyType'><anyType xsi:type='xsd:string'>a<!-- c -->b</anyType></Value>",
    testCase "processing instruction and CDATA inside an error Text" $
      assertRead (fmap #text . Vector.toList . #errors) [Just "Bad <request>"] $
        readXml "<Errors ID='E_FAIL'><Text><!-- c -->Bad<?pi?> <![CDATA[<request>]]></Text></Errors>",
    testCase "comment inside DiagnosticInfo" $
      assertItems (fmap #diagnosticInfo) [Just "Bad sensor"] $
        itemXml "<DiagnosticInfo>Bad <!-- c -->sensor</DiagnosticInfo>",
    testCase "comments inside the server status" $
      assertEqual
        ""
        (Right (Right (Just (Just "All well", Just "Vendor", ["en-US"], ["XML_DA_Version_1_0"]))))
        ( (fmap . fmap)
            (fmap (\x -> (#statusInfo x, #vendorInfo x, Vector.toList (#supportedLocaleIds x), Vector.toList (#supportedInterfaceVersions x))) . #status)
            ( Xp.parseByteString XmlParsing.getStatusResponse $
                bodyXml
                  "<GetStatusResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'><Status StartTime='2024-05-01T08:00:00Z'>\
                  \<StatusInfo>All <!-- c -->well</StatusInfo><VendorInfo>Ven<?pi?>dor</VendorInfo>\
                  \<SupportedLocaleIDs>en<!-- c -->-US</SupportedLocaleIDs>\
                  \<SupportedInterfaceVersions><!-- c -->XML_DA_Version_1_0</SupportedInterfaceVersions>\
                  \</Status></GetStatusResponse>"
            )
        ),
    -- Behaviour deliberately left as is: text after a child element is ignored
    testCase "child element ends the text of a value" $
      assertItems (fmap #value) [Just (IntValue 12)] $
        itemXml "<Value xsi:type='xsd:int'>1<!-- c -->2<x/>34</Value>",
    testCase "child element in place of the text fails" $
      assertItemsFail
        [ "<Value xsi:type='xsd:string'><x/>a</Value>",
          "<Value xsi:type='xsd:string'><!-- c --><x/>a</Value>"
        ],
    testCase "comment before the timezone of a dateTime" $
      assertItems
        (fmap #value)
        [ Just (DateTimeValue (utcTime "2024-05-01 10:00:00 UTC")),
          Just (ArrayOfDateTimeValue [utcTime "2024-05-01 10:00:00 UTC"])
        ]
        $ readXml
          "<RItemList>\
          \<Items><Value xsi:type='xsd:dateTime'>2024-05-01T12:00:00<!-- c -->+02:00</Value></Items>\
          \<Items><Value xsi:type='o:ArrayOfDateTime'><dateTime>2024-05-01T12:00:00<!-- c -->+02:00</dateTime></Value></Items>\
          \</RItemList>",
    -- Settling for the text before the comment would silently give a wrong time
    testCase "malformed text after a comment in a dateTime fails" $
      assertItemsFail
        [ "<Value xsi:type='xsd:dateTime'>2024-05-01T12:00:00<!-- c -->+1:00</Value>",
          "<Value xsi:type='xsd:dateTime'>2024-05-01T12:00:00Z<!-- c -->junk</Value>",
          "<Value xsi:type='o:ArrayOfDateTime'><dateTime>2024-05-01T12:00:00<!-- c -->+1:00</dateTime></Value>"
        ],
    -- Behaviour deliberately left as is for these types, so that no response starts failing
    testCase "malformed text after a comment is ignored" $
      assertItems
        (fmap #value)
        [ Just (Base64BinaryValue "ABC"),
          Just (QNameValue (NamespacedQName Ns.xsd "int")),
          Just (IntValue 12)
        ]
        $ readXml
          "<RItemList>\
          \<Items><Value xsi:type='xsd:base64Binary'>QUJD<!-- c -->!</Value></Items>\
          \<Items><Value xsi:type='xsd:QName'>xsd:int<!-- c -->:a</Value></Items>\
          \<Items><Value xsi:type='xsd:int'>12<!-- c -->a</Value></Items>\
          \</RItemList>",
    testCase "comment inside a duration" $
      assertItems (fmap #value) [Just (DurationValue (Duration True (CalendarDiffTime 0 86400)))] $
        itemXml "<Value xsi:type='xsd:duration'>P1<!-- c -->D</Value>",
    testCase "malformed text after a comment in a duration is ignored" $
      assertItems (fmap #value) [Just (DurationValue (Duration True (CalendarDiffTime 0 86400)))] $
        itemXml "<Value xsi:type='xsd:duration'>P1D<!-- c -->junk</Value>",
    testCase "comments inside handles" $ do
      assertEqual
        ""
        (Right (Right ["a1"]))
        ( (fmap . fmap)
            (Vector.toList . #invalidServerSubHandles)
            (Xp.parseByteString XmlParsing.subscriptionPolledRefreshResponse (opcXml "SubscriptionPolledRefreshResponse" "<InvalidServerSubHandles>a<!-- c -->1</InvalidServerSubHandles>"))
        )
      assertEqual
        ""
        (Right (Right (Just "a1")))
        ( (fmap . fmap)
            #clientRequestHandle
            (Xp.parseByteString XmlParsing.subscriptionCancelResponse (opcXml "SubscriptionCancelResponse" "<ClientRequestHandle>a<!-- c -->1</ClientRequestHandle>"))
        ),
    testCase "CDATA without comments" $
      assertItems (fmap #value) [Just (StringValue "a<b>c")] $
        itemXml "<Value xsi:type='xsd:string'>a<![CDATA[<b>]]>c</Value>"
  ]

-- * Helpers

utcTime :: String -> UTCTime
utcTime = read

parsesAs :: String -> Text -> Assertion
parsesAs expected input =
  assertEqual "" (Right (utcTime expected)) (Atto.parseOnly XmlSchemaValuesAttoparsec.dateTime input)

rejects :: Text -> Assertion
rejects input =
  case Atto.parseOnly XmlSchemaValuesAttoparsec.dateTime input of
    Left _ -> return ()
    Right time -> assertFailure ("Parsed as " <> show time)

assertRead :: (Eq a, Show a) => (ReadResponse -> a) -> a -> ByteString -> Assertion
assertRead project expected input =
  assertEqual
    ""
    (Right (Right expected))
    ((fmap . fmap) project (Xp.parseByteString XmlParsing.readResponse input))

assertItems :: (Eq a, Show a) => ([ItemValue] -> a) -> a -> ByteString -> Assertion
assertItems project = assertRead (project . itemsOf)

itemsOf :: ReadResponse -> [ItemValue]
itemsOf = maybe [] (Vector.toList . #items) . #rItemList

-- | None of the elements is acceptable as the content of an item.
assertItemsFail :: [ByteString] -> Assertion
assertItemsFail =
  traverse_ (assertFails . Xp.parseByteString XmlParsing.readResponse . itemXml)

assertFails :: Show a => Either Text a -> Assertion
assertFails = \case
  Left _ -> return ()
  Right result -> assertFailure ("Parsed as " <> show result)

-- * Documents

-- | A read response with a single item, which contains the given element.
itemXml :: ByteString -> ByteString
itemXml element =
  readXml ("<RItemList><Items ItemName='Name1'>" <> element <> "</Items></RItemList>")

-- | A read response with the given content and OPC as the default namespace.
readXml :: ByteString -> ByteString
readXml =
  opcXml "ReadResponse"

-- | A response of the given name with the given content and OPC as the default namespace.
opcXml :: ByteString -> ByteString -> ByteString
opcXml name content =
  bodyXml ("<" <> name <> " xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>" <> content <> "</" <> name <> ">")

-- | An envelope with the given body, without a default namespace.
bodyXml :: ByteString -> ByteString
bodyXml content =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:o='http://opcfoundation.org/webservices/XMLDA/1.0/' xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "<e:Body>" <> content <> "</e:Body>",
      "</e:Envelope>"
    ]

zonelessReplyBaseXml :: ByteString
zonelessReplyBaseXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00' ReplyTime='2024-05-01T12:00:01' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

zonelessTimestampXml :: ByteString
zonelessTimestampXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

sevenDigitTimestampXml :: ByteString
sevenDigitTimestampXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59.1234567'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

zonelessStartTimeXml :: ByteString
zonelessStartTimeXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <GetStatusResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <GetStatusResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <Status StartTime='2024-05-01T08:00:00'/>",
      "    </GetStatusResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

zonelessDateTimeValueXml :: ByteString
zonelessDateTimeValueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:dateTime'>2024-05-01T12:00:00.123</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

zonelessArrayOfDateTimeXml :: ByteString
zonelessArrayOfDateTimeXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:o='http://opcfoundation.org/webservices/XMLDA/1.0/' xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1'>",
      "          <Value xsi:type='o:ArrayOfDateTime'><dateTime>2024-05-01T12:00:00Z</dateTime><dateTime>2024-05-01T13:00:00</dateTime></Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

offsetTimesXml :: ByteString
offsetTimesXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T14:00:00+02:00' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T06:29:59-05:30'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

junkAfterZoneXml :: ByteString
junkAfterZoneXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Zjunk'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

malformedZoneXml :: ByteString
malformedZoneXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59+1:00'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

commentInStringXml :: ByteString
commentInStringXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:string'>Hello <!-- c -->world</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

commentInIntXml :: ByteString
commentInIntXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:int'>12<!-- c -->34</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

commentInErrorTextXml :: ByteString
commentInErrorTextXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:int'>1234</Value>",
      "        </Items>",
      "      </RItemList>",
      "      <Errors ID='E_FAIL'>",
      "        <Text>Bad <!-- c -->request</Text>",
      "      </Errors>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]
