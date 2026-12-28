{-# LANGUAGE OverloadedLists #-}

-- |
-- How values and errors in successful responses are parsed.
module OpcXmlDaClient.TestSuites.ValueParsing where

import qualified Data.Attoparsec.Text as Atto
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (minutesToTimeZone, utc)
import qualified Data.Vector as Vector
import qualified Data.Vector.Unboxed as Unboxed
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
    testGroup "nil" nilTests,
    testGroup "namespace scope of QNames" qNameTests,
    testGroup "character data" commentTests,
    testGroup "floating point" floatTests,
    testGroup "other primitives" numberTests,
    testGroup "Errors element" errorsElementTests
  ]

-- * xsd:dateTime

-- XML Schema leaves the zone of a value without a timezone undetermined.
-- We must report that and leave the interpretation to the application.

dateTimeTests :: [TestTree]
dateTimeTests =
  [ testCase "parser: no timezone is reported as absent" $
      parsesAs (zoneless "2024-05-01 12:00:00") "2024-05-01T12:00:00",
    testCase "parser: no timezone, 3 fractional digits" $
      parsesAs (zoneless "2024-05-01 12:00:00.123") "2024-05-01T12:00:00.123",
    testCase "parser: no timezone, 7 fractional digits (.NET)" $
      parsesAs (zoneless "2024-05-01 12:00:00.1234567") "2024-05-01T12:00:00.1234567",
    testCase "response: item Timestamp with 7 fractional digits and no timezone" $
      assertItems
        (fmap #timestamp)
        [Just (zoneless "2024-05-01 11:59:59.1234567")]
        sevenDigitTimestampXml,
    testCase "response: zone-less RcvTime and ReplyTime" $
      assertRead
        (fmap (\r -> (#rcvTime r, #replyTime r)) . #readResult)
        (Just (zoneless "2024-05-01 12:00:00", zoneless "2024-05-01 12:00:01"))
        zonelessReplyBaseXml,
    testCase "response: zone-less item Timestamp" $
      assertItems
        (fmap #timestamp)
        [Just (zoneless "2024-05-01 11:59:59")]
        zonelessTimestampXml,
    testCase "response: zone-less StartTime in GetStatusResponse" $
      assertEqual
        ""
        (Right (Right (Just (zoneless "2024-05-01 08:00:00"))))
        ((fmap . fmap) (fmap #startTime . #status) (Xp.parseByteString XmlParsing.getStatusResponse zonelessStartTimeXml)),
    testCase "response: zone-less xsd:dateTime value" $
      assertItems
        (fmap #value)
        [Just (DateTimeValue (zoneless "2024-05-01 12:00:00.123"))]
        zonelessDateTimeValueXml,
    testCase "response: zone-less element in ArrayOfDateTime" $
      assertItems
        (fmap #value)
        [ Just
            ( ArrayOfDateTimeValue
                [inUtc "2024-05-01 12:00:00", zoneless "2024-05-01 13:00:00"]
            )
        ]
        zonelessArrayOfDateTimeXml,
    testCase "parser: Z" $
      parsesAs (inUtc "2024-05-01 12:00:00") "2024-05-01T12:00:00Z",
    testCase "parser: +02:00" $
      parsesAs (withOffset 120 "2024-05-01 12:00:00") "2024-05-01T12:00:00+02:00",
    testCase "parser: -05:30" $
      parsesAs (withOffset (-330) "2024-05-01 12:00:00") "2024-05-01T12:00:00-05:30",
    testCase "parser: a value without a timezone differs from the same one in UTC" $ do
      let parse = Atto.parseOnly XmlSchemaValuesAttoparsec.dateTime
      assertBool "Not distinguishable" (parse "2024-05-01T12:00:00" /= parse "2024-05-01T12:00:00Z"),
    testCase "response: offsets in RcvTime and Timestamp" $
      assertRead
        (\r -> (fmap #rcvTime (#readResult r), fmap #timestamp (itemsOf r)))
        (Just (withOffset 120 "2024-05-01 14:00:00"), [Just (withOffset (-330) "2024-05-01 06:29:59")])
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
      parsesAs (zoneless "2024-05-01 12:00:00") " 2024-05-01T12:00:00 \n",
    -- Behaviour deliberately left as is: XML Schema allows 24:00:00, meaning 00:00:00 of the next day
    testCase "parser: 24:00:00 is rejected" $
      rejects "2024-05-01T24:00:00Z",
    -- Behaviour deliberately left as is: XML Schema allows these years, but they are of little relevance
    testCase "parser: negative year is rejected" $
      rejects "-0001-05-01T12:00:00Z",
    testCase "parser: year above 9999 is rejected" $
      rejects "10000-05-01T12:00:00Z"
  ]

-- * xsi:nil

nilTests :: [TestTree]
nilTests =
  [ testCase "xsi:nil=true without xsi:type" $
      assertNilItem nilTrueXml,
    testCase "xsi:nil=1 without xsi:type" $
      assertNilItem nilOneXml,
    testCase "xsi:nil=true with xsi:type=xsd:int" $
      assertNilItem nilIntXml,
    testCase "xsi:nil=true with xsi:type=xsd:string" $
      assertNilItem nilStringXml,
    testCase "xsi:nil=true in an ItemProperty value" $
      -- The unprefixed property names belong to the default namespace.
      assertEqual
        ""
        (Right (Right [[(NamespacedQName Ns.opc "value", Nothing), (NamespacedQName Ns.opc "scanRate", Just (FloatValue 100))]]))
        ( (fmap . fmap)
            (fmap (fmap (\p -> (#name p, #value p)) . Vector.toList . #properties) . Vector.toList . #propertyLists)
            (Xp.parseByteString XmlParsing.getPropertiesResponse nilPropertyXml)
        ),
    testCase "nil element in ArrayOfAnyType" $
      assertItems
        (fmap #value)
        [Just (ArrayOfAnyTypeValue [Nothing])]
        nilAnyTypeXml,
    testCase "marker of an anyType element with surrounding whitespace" $
      assertItems (fmap #value) [Just (ArrayOfAnyTypeValue [Nothing, Nothing])] $
        itemXml "<Value xsi:type='o:ArrayOfAnyType'><anyType xsi:nil=' true '/><anyType xsi:nil=' 1 ' xsi:type='xsd:int'/></Value>",
    -- Behaviour deliberately left as is: with a stricter marker the first element would fail for lack of a type
    testCase "lenient marker of an anyType element" $
      assertItems (fmap #value) [Just (ArrayOfAnyTypeValue [Nothing, Nothing])] $
        itemXml "<Value xsi:type='o:ArrayOfAnyType'><anyType xsi:nil='yes'/><anyType xsi:nil='yes' xsi:type='xsd:int'/></Value>",
    testCase "xsi:nil=true with an array type" $
      assertItems
        (fmap #value)
        [Nothing]
        (itemXml "<Value xsi:type='o:ArrayOfInt' xsi:nil='true'/>"),
    testCase "xsi:nil=false leaves a typed value intact" $
      assertItems
        (fmap #value)
        [Just (IntValue 5)]
        (itemXml "<Value xsi:type='xsd:int' xsi:nil='false'>5</Value>"),
    testCase "unreadable xsi:nil leaves a typed value intact" $
      assertItems
        (fmap #value)
        [Just (IntValue 5)]
        (itemXml "<Value xsi:type='xsd:int' xsi:nil='maybe'>5</Value>"),
    testCase "xsi:nil, which is not exactly true or 1, leaves a typed value intact" $
      assertItems
        (Vector.fromList . fmap #value)
        (Vector.replicate (Vector.length notNilMarkers) (Just (IntValue 5)))
        (nilMarkersXml notNilMarkers),
    testCase "true and 1 with surrounding whitespace are nil regardless of the content" $
      assertItems (fmap #value) [Nothing, Nothing, Nothing, Nothing] $
        nilMarkersXml ["true", "1", " true ", "&#9;1&#10;"],
    testCase "xsi:nil with surrounding whitespace and without xsi:type" $
      assertItems (fmap #value) [Nothing] $
        itemXml "<Value xsi:nil=' true '/>",
    -- Behaviour deliberately left as is: arguably an empty element could be read as no value
    testCase "empty Value without xsi:nil and xsi:type fails" $
      assertFails
        (Xp.parseByteString XmlParsing.readResponse emptyValueXml),
    -- Behaviour deliberately left as is: without a type there is no basis for choosing a value
    testCase "untyped Value with text fails" $
      assertFails
        (Xp.parseByteString XmlParsing.readResponse untypedTextValueXml)
  ]

notNilMarkers :: Vector ByteString
notNilMarkers =
  ["false", "0", " false ", "", "tango", "yes", "y", "t", "10", "1x", "truthy", "TRUE", "True", "true false", "maybe", "2", "-1", "no", "FALSE"]

-- | An item with the same integer value for each of the values of @xsi:nil@.
nilMarkersXml :: Vector ByteString -> ByteString
nilMarkersXml markers =
  readXml ("<RItemList>" <> foldMap item markers <> "</RItemList>")
  where
    item marker =
      "<Items><Value xsi:type='xsd:int' xsi:nil='" <> marker <> "'>5</Value></Items>"

-- * QNames in xsi:type

qNameTests :: [TestTree]
qNameTests =
  [ testCase "prefix xsd declared on the Envelope" $
      assertItems (fmap #value) [Just (IntValue 5)] prefixOnEnvelopeXml,
    testCase "prefix xsd declared on the Value element" $
      assertItems (fmap #value) [Just (IntValue 5)] xsdOnValueXml,
    testCase "prefix xsi declared on the Value element" $
      assertItems (fmap #value) [Just (IntValue 5)] xsiOnValueXml,
    testCase "prefixes xsi and xsd declared on the Value element" $
      assertItems (fmap #value) [Just (IntValue 5)] xsdAndXsiOnValueXml,
    -- In xsi:type an unprefixed name belongs to the default namespace.
    testCase "unprefixed ArrayOfInt under the default OPC namespace" $
      assertItems (fmap #value) [Just (ArrayOfIntValue [7])] unprefixedArrayOfIntXml,
    testCase "unprefixed int under the default XML Schema namespace" $
      assertItems (fmap #value) [Just (IntValue 5)] unprefixedXsdIntXml,
    -- Here the name is {OPC}int, which is not xsd:int and not a type we know.
    -- The namespace used to be lost: UnnamespacedQName "int".
    testCase "unprefixed int under the default OPC namespace is not xsd:int" $
      assertItems (fmap nonStandardType) [Just (NamespacedQName Ns.opc "int")] unprefixedIntUnderOpcXml,
    testCase "prefix xsd declared on RItemList" $
      assertItems (fmap #value) [Just (IntValue 5)] $
        readXml "<RItemList xmlns:s='http://www.w3.org/2001/XMLSchema'><Items><Value xsi:type='s:int'>5</Value></Items></RItemList>",
    testCase "prefix xsd declared on Items" $
      assertItems (fmap #value) [Just (IntValue 5)] $
        readXml "<RItemList><Items xmlns:s='http://www.w3.org/2001/XMLSchema'><Value xsi:type='s:int'>5</Value></Items></RItemList>",
    testCase "declarations on an item do not leak into the next one" $
      assertFails . Xp.parseByteString XmlParsing.readResponse $
        readXml "<RItemList><Items xmlns:s='http://www.w3.org/2001/XMLSchema'/><Items><Value xsi:type='s:int'>5</Value></Items></RItemList>",
    testCase "prefix rebound on Value" $
      assertItems (fmap #value) [Just (IntValue 5)] $
        itemXml "<Value xmlns:o='http://www.w3.org/2001/XMLSchema' xsi:type='o:int'>5</Value>",
    testCase "prefix rebound from XML Schema on Value" $
      assertItems (fmap nonStandardType) [Just (NamespacedQName "urn:other" "int")] $
        itemXml "<Value xmlns:xsd='urn:other' xsi:type='xsd:int'>5</Value>",
    testCase "undeclared prefix fails" $
      assertFails . Xp.parseByteString XmlParsing.readResponse $
        itemXml "<Value xsi:type='absent:int'>5</Value>",
    testCase "prefix declared on an anyType element" $
      assertItems (fmap #value) [Just (ArrayOfAnyTypeValue [Just (IntValue 5), Nothing, Just (StringValue "a")])] $
        itemXml
          "<Value xsi:type='o:ArrayOfAnyType'>\
          \<anyType xmlns:s='http://www.w3.org/2001/XMLSchema' xsi:type='s:int'>5</anyType>\
          \<anyType xsi:nil='true'/>\
          \<o:anyType xmlns='http://www.w3.org/2001/XMLSchema' xsi:type='string'>a</o:anyType>\
          \</Value>",
    testCase "unprefixed OPCQuality under the default OPC namespace" $
      assertItems (fmap #value) [Just (OpcQualityValue (OpcQuality #bad #none 0))] $
        itemXml "<Value xsi:type='OPCQuality' QualityField='bad'/>",
    testCase "undeclared default namespace leaves the type unnamespaced" $
      assertItems (fmap nonStandardType) [Just (UnnamespacedQName "int")] $
        itemXml "<o:Value xmlns='' xsi:type='int'>5</o:Value>",
    -- These types used to be taken for non-standard ones, whatever the content was.
    testCase "unknown or malformed value of a type with the default namespace or a locally declared prefix is non-standard" $
      assertItems
        (fmap nonStandardType)
        [ Just (NamespacedQName Ns.opc "Custom"),
          Just (NamespacedQName Ns.xsd "anyURI"),
          Just (NamespacedQName Ns.opc "ArrayOfInt"),
          Just (NamespacedQName Ns.xsd "int"),
          Just (NamespacedQName Ns.xsd "int")
        ]
        $ readXml
          "<RItemList>\
          \<Items><Value xsi:type='Custom'>a</Value></Items>\
          \<Items><o:Value xmlns='http://www.w3.org/2001/XMLSchema' xsi:type='anyURI'>a</o:Value></Items>\
          \<Items><Value xsi:type='ArrayOfInt'><int>a</int></Value></Items>\
          \<Items><o:Value xmlns='http://www.w3.org/2001/XMLSchema' xsi:type='int'>a</o:Value></Items>\
          \<Items xmlns:p='urn:other'><Value xmlns:p='http://www.w3.org/2001/XMLSchema' xsi:type='p:int'>a</Value></Items>\
          \</RItemList>",
    -- Used to be taken for xsd:string
    testCase "prefix rebound from XML Schema to OPC on Value, giving an unknown type" $
      assertItems (fmap nonStandardType) [Just (NamespacedQName Ns.opc "string")] $
        itemXml "<Value xmlns:xsd='http://opcfoundation.org/webservices/XMLDA/1.0/' xsi:type='xsd:string'>a</Value>",
    testCase "unknown or malformed value of a type with a prefix from an ancestor fails" $
      assertItemsFail
        [ "<Value xsi:type='o:ArrayOfInt'><int>a</int></Value>",
          "<Value xsi:type='xsd:int'>a</Value>",
          "<Value xsi:type='o:Custom'>a</Value>",
          "<Value xsi:type='xsd:anyURI'>a</Value>"
        ],
    testCase "QName attributes of an item: prefix declared on the element" $
      assertItems
        (fmap (\item -> (#resultId item, #valueTypeQualifier item)))
        [(Just (NamespacedQName "urn:vendor" "E_CUSTOM"), Just (NamespacedQName "urn:vendor" "T"))]
        (readXml "<RItemList><Items xmlns:v='urn:vendor' ResultID='v:E_CUSTOM' ValueTypeQualifier='v:T'/></RItemList>"),
    testCase "QName attributes of an item: default namespace" $
      assertItems
        (fmap (\item -> (#resultId item, #valueTypeQualifier item)))
        [(Just (NamespacedQName Ns.opc "E_FAIL"), Just (NamespacedQName Ns.opc "ArrayOfInt"))]
        (readXml "<RItemList><Items ResultID='E_FAIL' ValueTypeQualifier='ArrayOfInt'/></RItemList>"),
    testCase "QName attributes: no default namespace" $
      assertEqual
        ""
        (Right (Right ([Just (UnnamespacedQName "E_FAIL")], [UnnamespacedQName "E_FAIL"])))
        ( (fmap . fmap)
            (\r -> (fmap #resultId (itemsOf r), fmap #id (Vector.toList (#errors r))))
            ( Xp.parseByteString XmlParsing.readResponse $
                bodyXml "<o:ReadResponse><o:RItemList><o:Items ResultID='E_FAIL'/></o:RItemList><o:Errors ID='E_FAIL'/></o:ReadResponse>"
            )
        ),
    testCase "ID of OPCError: prefix declared on the element and default namespace" $
      assertRead
        (fmap #id . Vector.toList . #errors)
        [NamespacedQName "urn:vendor" "E_CUSTOM", NamespacedQName Ns.opc "E_FAIL"]
        (readXml "<Errors xmlns:v='urn:vendor' ID='v:E_CUSTOM'/><Errors ID='E_FAIL'/>"),
    testCase "Name and ResultID of properties: prefix declared on the element and default namespace" $
      assertEqual
        ""
        ( Right
            ( Right
                [ ( Just (NamespacedQName "urn:list" "E_LIST"),
                    [ (NamespacedQName "urn:vendor" "custom", Just (NamespacedQName "urn:list" "E_CUSTOM")),
                      (NamespacedQName Ns.opc "value", Just (NamespacedQName Ns.opc "E_FAIL"))
                    ]
                  )
                ]
            )
        )
        ( (fmap . fmap)
            (fmap (\l -> (#resultId l, fmap (\p -> (#name p, #resultId p)) (Vector.toList (#properties l)))) . Vector.toList . #propertyLists)
            ( Xp.parseByteString XmlParsing.getPropertiesResponse $
                bodyXml
                  "<GetPropertiesResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>\
                  \<PropertyLists xmlns:l='urn:list' ResultID='l:E_LIST'>\
                  \<Properties xmlns:v='urn:vendor' Name='v:custom' ResultID='l:E_CUSTOM'/>\
                  \<Properties Name='value' ResultID='E_FAIL'/>\
                  \</PropertyLists></GetPropertiesResponse>"
            )
        ),
    testCase "Properties of a browse element: prefix declared on Elements" $
      assertEqual
        ""
        (Right (Right [[(NamespacedQName "urn:vendor" "custom", Just (IntValue 5))]]))
        ( (fmap . fmap)
            (fmap (fmap (\p -> (#name p, #value p)) . Vector.toList . #properties) . Vector.toList . #elements)
            ( Xp.parseByteString XmlParsing.browseResponse $
                bodyXml
                  "<BrowseResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>\
                  \<Elements xmlns:v='urn:vendor' xmlns:s='http://www.w3.org/2001/XMLSchema' IsItem='true' HasChildren='false'>\
                  \<Properties Name='v:custom'><Value xsi:type='s:int'>5</Value></Properties>\
                  \</Elements></BrowseResponse>"
            )
        ),
    testCase "Subscribe response: prefix declared on ItemValue" $
      assertEqual
        ""
        (Right (Right (Just [Just (IntValue 5)])))
        ( (fmap . fmap)
            (fmap (fmap (#value . #itemValue) . Vector.toList . #items) . #rItemList)
            ( Xp.parseByteString XmlParsing.subscribeResponse $
                bodyXml
                  "<SubscribeResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'><RItemList><Items>\
                  \<ItemValue xmlns:s='http://www.w3.org/2001/XMLSchema'><Value xsi:type='s:int'>5</Value></ItemValue>\
                  \</Items></RItemList></SubscribeResponse>"
            )
        ),
    testCase "Polled refresh response: prefix declared on RItemList" $
      assertEqual
        ""
        (Right (Right [[Just (IntValue 5)]]))
        ( (fmap . fmap)
            (fmap (fmap #value . Vector.toList . #items) . Vector.toList . #rItemList)
            ( Xp.parseByteString XmlParsing.subscriptionPolledRefreshResponse $
                bodyXml
                  "<SubscriptionPolledRefreshResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>\
                  \<RItemList xmlns:s='http://www.w3.org/2001/XMLSchema'><Items><Value xsi:type='s:int'>5</Value></Items></RItemList>\
                  \</SubscriptionPolledRefreshResponse>"
            )
        ),
    testGroup "namespace declared at a single level" $
      flip fmap qNamesByLevel $ \(name, result) ->
        testCase name $ assertEqual "" (Right (Right [NamespacedQName "urn:vendor" "a"])) result,
    testCase "xsd:QName value: prefix from an ancestor, from Value and default namespace" $
      assertItems
        (fmap #value)
        [ Just (QNameValue (NamespacedQName Ns.xsd "int")),
          Just (QNameValue (NamespacedQName "urn:vendor" "a")),
          Just (QNameValue (NamespacedQName Ns.opc "a"))
        ]
        $ readXml
          "<RItemList>\
          \<Items><Value xsi:type='xsd:QName'>xsd:int</Value></Items>\
          \<Items><Value xmlns:v='urn:vendor' xsi:type='xsd:QName'> v:a </Value></Items>\
          \<Items><Value xsi:type='xsd:QName'>a</Value></Items>\
          \</RItemList>",
    testGroup "parsers of inner elements used on their own" innerParserTests
  ]

-- | They only know the default namespace, if it is declared on the very element.
innerParserTests :: [TestTree]
innerParserTests =
  [ testCase "value: prefix from an ancestor" $ do
      assertInner (Right (IntValue 5)) XmlParsing.value "<o:Value xsi:type='xsd:int'>5</o:Value>"
      assertInner (Right (ArrayOfAnyTypeValue [Just (IntValue 5)])) XmlParsing.value $
        "<o:Value xsi:type='o:ArrayOfAnyType'><o:anyType xsi:type='xsd:int'>5</o:anyType></o:Value>"
      assertInner (Right (QNameValue (NamespacedQName Ns.xsd "int"))) XmlParsing.value $
        "<o:Value xsi:type='xsd:QName'>xsd:int</o:Value>",
    testCase "value: non-standard type with a prefix from an ancestor" $
      assertInner (Right (NamespacedQName "urn:custom" "Foo")) (nonStandardType <$> XmlParsing.value) $
        "<o:Value xsi:type='c:Foo'><c:child/></o:Value>",
    testCase "value: prefix declared on the element" $ do
      assertInner (Right (IntValue 5)) XmlParsing.value "<o:Value xmlns:s='http://www.w3.org/2001/XMLSchema' xsi:type='s:int'>5</o:Value>"
      -- The innermost declaration wins
      assertInner (Right (IntValue 5)) XmlParsing.value "<o:Value xmlns:c='http://www.w3.org/2001/XMLSchema' xsi:type='c:int'>5</o:Value>",
    testCase "value: default namespace declared on the element" $
      assertInner (Right (ArrayOfIntValue [5])) XmlParsing.value $
        "<Value xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/' xsi:type='ArrayOfInt'><int>5</int></Value>",
    testCase "value: undeclared prefix fails" $
      case parseInner XmlParsing.value "<o:Value xsi:type='nope:int'>5</o:Value>" of
        Left _ -> return ()
        Right x -> assertFailure ("Parsed as " <> show x),
    testCase "the others: prefix from an ancestor" $ do
      let a = NamespacedQName "urn:custom" "a"
          item = "<o:Items ResultID='c:a'><o:Value xsi:type='xsd:int'>5</o:Value></o:Items>"
          property = "<o:Properties Name='c:a'><o:Value xsi:type='xsd:int'>5</o:Value></o:Properties>"
          itemResult x = (#value x, #resultId x)
          propertyResult x = (#value x, #name x)
          five = Just (IntValue 5)
      assertInner (Right a) (#id <$> XmlParsing.opcError) "<o:Errors ID='c:a'/>"
      assertInner (Right (five, Just a)) (itemResult <$> XmlParsing.itemValue) item
      assertInner (Right [(five, Just a)]) (fmap itemResult . Vector.toList . #items <$> XmlParsing.replyItemList) $
        "<o:RItemList>" <> item <> "</o:RItemList>"
      assertInner (Right [(five, Just a)]) (fmap itemResult . Vector.toList . #items <$> XmlParsing.subscribePolledRefreshReplyItemList) $
        "<o:RItemList>" <> item <> "</o:RItemList>"
      assertInner (Right (five, Just a)) (itemResult . #itemValue <$> XmlParsing.subscribeItemValue) $
        "<o:Items><o:ItemValue ResultID='c:a'><o:Value xsi:type='xsd:int'>5</o:Value></o:ItemValue></o:Items>"
      assertInner (Right [five]) (fmap (#value . #itemValue) . Vector.toList . #items <$> XmlParsing.subscribeReplyItemList) $
        "<o:RItemList><o:Items><o:ItemValue><o:Value xsi:type='xsd:int'>5</o:Value></o:ItemValue></o:Items></o:RItemList>"
      assertInner (Right (five, a)) (propertyResult <$> XmlParsing.itemProperty) property
      assertInner (Right [(five, a)]) (fmap propertyResult . Vector.toList . #properties <$> XmlParsing.propertyReplyList) $
        "<o:PropertyLists>" <> property <> "</o:PropertyLists>"
      assertInner (Right [(five, a)]) (fmap propertyResult . Vector.toList . #properties <$> XmlParsing.browseElement) $
        "<o:Elements IsItem='true' HasChildren='false'>" <> property <> "</o:Elements>",
    testCase "opcResponse with a parser without a scope" $
      assertEqual "" (Right (Right (NamespacedQName "urn:custom" "a"))) $
        Xp.parseByteString (XmlParsing.opcResponse "Errors" (#id <$> XmlParsing.opcError)) $
          bodyXml "<Errors xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/' xmlns:c='urn:custom' ID='c:a'/>"
  ]
  where
    nonStandardType = \case
      NonStandardValue x -> #type x
      _ -> UnnamespacedQName "standard"

-- |
-- For every path from a response to an element with a QName and for every element on that path:
-- the QNames found in a document, where their prefix is declared on that element only,
-- and the same with a default namespace instead of the prefix.
--
-- Responses to GetStatus and SubscriptionCancel do not contain QNames.
qNamesByLevel :: [(TestName, Either Text (Either SoapFault [QName]))]
qNamesByLevel =
  fold @[]
    [ foldMap @[]
        (levels XmlParsing.readResponse (\r -> foldMap (foldMap itemQNames . #items) (#rItemList r) <> foldMap errorQNames (#errors r)))
        [ [("ReadResponse", ""), ("RItemList", ""), ("Items", ""), qNameValue],
          [("ReadResponse", ""), ("RItemList", ""), ("Items", ""), ("Value", "xsi:type='o:ArrayOfAnyType'"), ("anyType", "xsi:type='xsd:QName'")],
          [("ReadResponse", ""), ("Errors", "ID='v:a'")]
        ],
      foldMap @[]
        (levels XmlParsing.writeResponse (\r -> foldMap (foldMap itemQNames . #items) (#rItemList r) <> foldMap errorQNames (#errors r)))
        [ [("WriteResponse", ""), ("RItemList", ""), ("Items", "ResultID='v:a'")],
          [("WriteResponse", ""), ("Errors", "ID='v:a'")]
        ],
      foldMap @[]
        (levels XmlParsing.subscribeResponse (\r -> foldMap (foldMap (itemQNames . #itemValue) . #items) (#rItemList r) <> foldMap errorQNames (#errors r)))
        [ [("SubscribeResponse", ""), ("RItemList", ""), ("Items", ""), ("ItemValue", ""), qNameValue],
          [("SubscribeResponse", ""), ("Errors", "ID='v:a'")],
          [("SubscribeResponse", ""), ("OPCError", "ID='v:a'")]
        ],
      foldMap @[]
        (levels XmlParsing.subscriptionPolledRefreshResponse (\r -> foldMap (foldMap itemQNames . #items) (#rItemList r) <> foldMap errorQNames (#errors r)))
        [ [("SubscriptionPolledRefreshResponse", ""), ("RItemList", ""), ("Items", ""), qNameValue],
          [("SubscriptionPolledRefreshResponse", ""), ("Errors", "ID='v:a'")],
          [("SubscriptionPolledRefreshResponse", ""), ("OPCError", "ID='v:a'")]
        ],
      foldMap @[]
        (levels XmlParsing.browseResponse (\r -> foldMap (foldMap propertyQNames . #properties) (#elements r) <> foldMap errorQNames (#errors r)))
        [ [("BrowseResponse", ""), ("Elements", "IsItem='true' HasChildren='false'"), ("Properties", "Name='v:a'")],
          [("BrowseResponse", ""), ("Errors", "ID='v:a'")]
        ],
      foldMap @[]
        (levels XmlParsing.getPropertiesResponse (\r -> foldMap (\l -> maybeToList (#resultId l) <> foldMap propertyQNames (#properties l)) (#propertyLists r) <> foldMap errorQNames (#errors r)))
        [ [("GetPropertiesResponse", ""), ("PropertyLists", "ResultID='v:a'")],
          [("GetPropertiesResponse", ""), ("PropertyLists", ""), ("Properties", "Name='o:value'"), qNameValue],
          [("GetPropertiesResponse", ""), ("Errors", "ID='v:a'")]
        ]
    ]
  where
    qNameValue = ("Value", "xsi:type='xsd:QName'")
    itemQNames :: ItemValue -> [QName]
    itemQNames item = maybeToList (#resultId item) <> foldMap valueQNames (#value item)
    errorQNames :: OpcError -> [QName]
    errorQNames opcError = [#id opcError]
    -- Without the name, unless it's the one we are looking for
    propertyQNames :: ItemProperty -> [QName]
    propertyQNames property =
      filter (/= NamespacedQName Ns.opc "value") [#name property] <> foldMap valueQNames (#value property)
    valueQNames :: Value -> [QName]
    valueQNames = \case
      QNameValue name -> [name]
      ArrayOfAnyTypeValue elements -> foldMap (foldMap valueQNames) elements
      _ -> []
    levels ::
      Xp.Element (Either SoapFault response) ->
      (response -> [QName]) ->
      [(String, String)] ->
      [(TestName, Either Text (Either SoapFault [QName]))]
    levels parser qNames path =
      [ ( intercalate "/" (fmap fst path) <> ": " <> kind <> " on " <> fst (path !! level),
          (fmap . fmap) qNames $
            Xp.parseByteString parser $
              bodyXml $ TextEncoding.encodeUtf8 $ adapted $ fromString $ nestedXml level path
        )
        | level <- [0 .. length path - 1],
          (kind, adapted) <-
            [ ("prefix", id),
              ("default namespace", Text.replace "v:a" "a" . Text.replace "xmlns:v=" "xmlns=")
            ]
      ]
    nestedXml :: Int -> [(String, String)] -> String
    nestedXml level = \case
      [] -> "v:a"
      (name, attributes) : descendants ->
        "<o:" <> name <> " " <> attributes <> (if level == 0 then " xmlns:v='urn:vendor'" else "") <> ">"
          <> nestedXml (level - 1) descendants
          <> "</o:"
          <> name
          <> ">"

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
      assertItems (fmap #value) [Just (DateTimeValue (inUtc "2024-05-01 12:00:00"))] $
        itemXml "<Value xsi:type='xsd:dateTime'>2024-05-01<!-- c -->T12:00:00Z</Value>",
    testCase "comment inside a QName value" $
      assertItems (fmap #value) [Just (QNameValue (NamespacedQName Ns.xsd "int"))] $
        itemXml "<Value xsi:type='xsd:QName'>xsd<!-- c -->:int</Value>",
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
        [ Just (DateTimeValue (withOffset 120 "2024-05-01 12:00:00")),
          Just (ArrayOfDateTimeValue [withOffset 120 "2024-05-01 12:00:00"])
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
    testCase "malformed QName with a locally declared prefix fails" $
      assertItemsFail
        ["<Value xmlns:v='urn:vendor' xsi:type='xsd:QName'>v:a<!-- c -->:b</Value>"],
    testCase "comment inside a duration" $
      assertItems (fmap #value) [Just (DurationValue (Duration True (CalendarDiffTime 0 86400)))] $
        itemXml "<Value xsi:type='xsd:duration'>P1<!-- c -->D</Value>",
    testCase "malformed text after a comment in a duration is ignored" $
      assertItems (fmap #value) [Just (DurationValue (Duration True (CalendarDiffTime 0 86400)))] $
        itemXml "<Value xsi:type='xsd:duration'>P1D<!-- c -->junk</Value>",
    testCase "malformed text after a comment fails, if the type has a locally declared prefix" $
      assertItemsFail
        [ "<Value xmlns:s='http://www.w3.org/2001/XMLSchema' xsi:type='s:base64Binary'>QUJD<!-- c -->!</Value>",
          "<Value xmlns:s='http://www.w3.org/2001/XMLSchema' xsi:type='s:duration'>P1D<!-- c -->junk</Value>",
          "<Value xmlns:s='http://www.w3.org/2001/XMLSchema' xsi:type='s:QName'>xsd:int<!-- c -->:a</Value>"
        ],
    testCase "malformed text after a comment is not lost, if the type has the default namespace" $
      assertItems
        (fmap nonStandardType)
        [ Just (NamespacedQName Ns.xsd "base64Binary"),
          Just (NamespacedQName Ns.xsd "duration"),
          Just (NamespacedQName Ns.xsd "QName")
        ]
        $ readXml
          "<RItemList>\
          \<Items><o:Value xmlns='http://www.w3.org/2001/XMLSchema' xsi:type='base64Binary'>QUJD<!-- c -->!</o:Value></Items>\
          \<Items><o:Value xmlns='http://www.w3.org/2001/XMLSchema' xsi:type='duration'>P1D<!-- c -->junk</o:Value></Items>\
          \<Items><o:Value xmlns='http://www.w3.org/2001/XMLSchema' xsi:type='QName'>xsd:int<!-- c -->:a</o:Value></Items>\
          \</RItemList>",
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

-- * Floating point

floatTests :: [TestTree]
floatTests =
  [ testCase "INF, -INF and NaN" $ do
      assertItems (fmap #value) [Just (DoubleValue (1 / 0)), Just (DoubleValue (-1 / 0)), Just (FloatValue (1 / 0)), Just (FloatValue (-1 / 0))] $
        valuesXml [("double", "INF"), ("double", "-INF"), ("float", "INF"), ("float", "-INF")]
      assertItems (fmap (fmap isNaNValue . #value)) [Just True, Just True] $
        valuesXml [("double", "NaN"), ("float", "NaN")],
    testCase "INF, -INF and NaN in arrays" $ do
      assertItems (fmap #value) [Just (ArrayOfDoubleValue [1 / 0, 1.5, -1 / 0])] $
        itemXml "<Value xsi:type='o:ArrayOfDouble'><double>INF</double><double>1.5</double><double> -INF </double></Value>"
      assertItems (fmap #value) [Just (ArrayOfFloatValue [1 / 0, 1.5, -1 / 0])] $
        itemXml "<Value xsi:type='o:ArrayOfFloat'><float>INF</float><float>1.5</float><float> -INF </float></Value>"
      assertItems (fmap (fmap isNaNValue . #value)) [Just True] $
        itemXml "<Value xsi:type='o:ArrayOfDouble'><double>NaN</double></Value>",
    testCase "finite values" $
      assertItems
        (fmap #value)
        (fmap (Just . DoubleValue) [1.5, 1.5, -1.5, 0.5, -0.5, 0.05, 1, 150, 1500, 0.15, 5.0e-324, 1.7976931348623157e308, 1 / 0, 1.5])
        (valuesXml (fmap ((,) "double") ["1.5", "+1.5", "-1.5", ".5", "-.5", "+.5e-1", "1.", "1.5E2", "1.5e+3", "1.5e-1", "4.9e-324", "1.7976931348623157E308", "1e999", " 1.5\n"])),
    testCase "finite values of float" $
      assertItems
        (fmap #value)
        (fmap (Just . FloatValue) [0.1, 16777216, 3.4028235e38, 1 / 0, 0.5])
        (valuesXml (fmap ((,) "float") ["0.1", "16777217", "3.4028235E38", "1e39", " .5 "])),
    testCase "sign of zero" $ do
      assertItems (fmap (fmap isNegativeZeroValue . #value)) [Just True, Just True, Just True, Just False, Just False] $
        valuesXml [("double", "-0.0"), ("double", "-0"), ("float", "-0.0E1"), ("double", "0.0"), ("float", "+0")],
    -- Reading only the leading number would silently give a wrong value
    testCase "malformed values fail" $
      traverse_ @[]
        (assertFails . Xp.parseByteString XmlParsing.readResponse . valuesXml . pure)
        ((,) <$> ["float", "double"] <*> malformedNumbers)
  ]

malformedNumbers :: [ByteString]
malformedNumbers =
  ["1.5x", "1,5", "1.5 2", "1e", "1e1.5", "1.5.2", "0x10", "1.#INF", "--1", "+-1", "-", ".", "-.", ".e1", "e1", "", " ", "+INF", "inf", "Infinity", "-NaN", "INFx"]

isNaNValue :: Value -> Bool
isNaNValue = \case
  DoubleValue x -> isNaN x
  FloatValue x -> isNaN x
  ArrayOfDoubleValue x -> Unboxed.all isNaN x
  _ -> False

isNegativeZeroValue :: Value -> Bool
isNegativeZeroValue = \case
  DoubleValue x -> isNegativeZero x
  FloatValue x -> isNegativeZero x
  _ -> False

-- * Other primitives

numberTests :: [TestTree]
numberTests =
  [ testCase "surrounding whitespace is ignored" $
      assertItems
        (fmap #value)
        [Just (IntValue 5), Just (UnsignedByteValue 5), Just (DecimalValue 1.5), Just (BooleanValue True), Just (BooleanValue False)]
        (valuesXml [("int", " 5 "), ("unsignedByte", "\n5"), ("decimal", " 1.5 "), ("boolean", " true "), ("boolean", " 0")]),
    testCase "decimal without an integer part" $
      assertItems
        (fmap #value)
        (fmap (Just . DecimalValue) [0.5, -0.5, 0.5])
        (valuesXml (fmap ((,) "decimal") [".5", "-.5", "+.50"])),
    -- Behaviour deliberately left as is: the text after a number is ignored
    testCase "text after an integer or a decimal is ignored" $
      assertItems
        (fmap #value)
        [Just (IntValue 5), Just (DecimalValue 1.5)]
        (valuesXml [("int", "5.0"), ("decimal", "1.5x")])
  ]

-- * Errors element

errorsElementTests :: [TestTree]
errorsElementTests =
  [ testCase "SubscribeResponse" $
      for_ responses $ \(content, expected) ->
        assertEqual "" (Right (Right expected)) $
          (fmap . fmap) (fmap #id . Vector.toList . #errors) $
            Xp.parseByteString XmlParsing.subscribeResponse (opcXml "SubscribeResponse" content),
    testCase "SubscriptionPolledRefreshResponse" $
      for_ responses $ \(content, expected) ->
        assertEqual "" (Right (Right expected)) $
          (fmap . fmap) (fmap #id . Vector.toList . #errors) $
            Xp.parseByteString XmlParsing.subscriptionPolledRefreshResponse (opcXml "SubscriptionPolledRefreshResponse" content)
  ]
  where
    responses :: [(ByteString, [QName])]
    responses =
      [ ("<Errors ID='E_A'><Text>a</Text></Errors><Errors ID='E_B'/>", [NamespacedQName Ns.opc "E_A", NamespacedQName Ns.opc "E_B"]),
        -- Not what the specification says, but we have always accepted it
        ("<OPCError ID='E_A'/><OPCError ID='E_B'/>", [NamespacedQName Ns.opc "E_A", NamespacedQName Ns.opc "E_B"]),
        ("<Errors ID='E_A'/><OPCError ID='E_B'/>", [NamespacedQName Ns.opc "E_A", NamespacedQName Ns.opc "E_B"])
      ]

-- * Helpers

zoneless :: String -> DateTime
zoneless source = DateTime (read source) Nothing

inUtc :: String -> DateTime
inUtc source = DateTime (read source) (Just utc)

-- | With an offset in minutes.
withOffset :: Int -> String -> DateTime
withOffset offset source = DateTime (read source) (Just (minutesToTimeZone offset))

parsesAs :: DateTime -> Text -> Assertion
parsesAs expected input =
  assertEqual "" (Right expected) (Atto.parseOnly XmlSchemaValuesAttoparsec.dateTime input)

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

-- | Name of the type of a non-standard value.
nonStandardType :: ItemValue -> Maybe QName
nonStandardType item = case #value item of
  Just (NonStandardValue (ValueNonStandard name _)) -> Just name
  _ -> Nothing

-- | The first item has no value, everything else is intact.
assertNilItem :: ByteString -> Assertion
assertNilItem =
  assertItems
    id
    [ ItemValue
        Nothing
        Nothing
        (Just (OpcQuality #bad #none 0))
        Nothing
        Nothing
        (Just "Name1")
        (Just "h1")
        (Just (inUtc "2024-05-01 11:59:59"))
        Nothing,
      ItemValue Nothing (Just (IntValue 5)) Nothing Nothing Nothing (Just "Name2") (Just "h2") Nothing Nothing
    ]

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

-- | Parse an element, which has all the common prefixes and "c" declared on its parent.
parseInner :: Xp.Element a -> ByteString -> Either Text a
parseInner parser element =
  Xp.parseByteString (Xp.children (Xp.elementNode parser)) $
    "<r xmlns:o='http://opcfoundation.org/webservices/XMLDA/1.0/' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xmlns:c='urn:custom'>" <> element <> "</r>"

assertInner :: (Eq a, Show a) => Either Text a -> Xp.Element a -> ByteString -> Assertion
assertInner expected parser =
  assertEqual "" expected . parseInner parser

-- | A read response with an item for each of the values, given as XML Schema type and text.
valuesXml :: [(ByteString, ByteString)] -> ByteString
valuesXml values =
  readXml ("<RItemList>" <> foldMap item values <> "</RItemList>")
  where
    item (type_, text) =
      "<Items><Value xsi:type='xsd:" <> type_ <> "'>" <> text <> "</Value></Items>"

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

nilTrueXml :: ByteString
nilTrueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' ClientItemHandle='h1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:nil='true'/>",
      "          <Quality QualityField='bad'/>",
      "        </Items>",
      "        <Items ItemName='Name2' ClientItemHandle='h2'>",
      "          <Value xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

nilOneXml :: ByteString
nilOneXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' ClientItemHandle='h1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:nil='1'/>",
      "          <Quality QualityField='bad'/>",
      "        </Items>",
      "        <Items ItemName='Name2' ClientItemHandle='h2'>",
      "          <Value xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

nilIntXml :: ByteString
nilIntXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' ClientItemHandle='h1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:int' xsi:nil='true'/>",
      "          <Quality QualityField='bad'/>",
      "        </Items>",
      "        <Items ItemName='Name2' ClientItemHandle='h2'>",
      "          <Value xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

nilStringXml :: ByteString
nilStringXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' ClientItemHandle='h1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:string' xsi:nil='true'/>",
      "          <Quality QualityField='bad'/>",
      "        </Items>",
      "        <Items ItemName='Name2' ClientItemHandle='h2'>",
      "          <Value xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

nilPropertyXml :: ByteString
nilPropertyXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <GetPropertiesResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <PropertyLists ItemName='Name1'>",
      "        <Properties Name='value'>",
      "          <Value xsi:nil='true'/>",
      "        </Properties>",
      "        <Properties Name='scanRate'>",
      "          <Value xsi:type='xsd:float'>100</Value>",
      "        </Properties>",
      "      </PropertyLists>",
      "    </GetPropertiesResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

nilAnyTypeXml :: ByteString
nilAnyTypeXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:o='http://opcfoundation.org/webservices/XMLDA/1.0/' xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1'>",
      "          <Value xsi:type='o:ArrayOfAnyType'><anyType xsi:nil='true'/></Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

emptyValueXml :: ByteString
emptyValueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value/>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

untypedTextValueXml :: ByteString
untypedTextValueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value>abc</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

prefixOnEnvelopeXml :: ByteString
prefixOnEnvelopeXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

xsdOnValueXml :: ByteString
xsdOnValueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xmlns:xsd='http://www.w3.org/2001/XMLSchema' xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

xsiOnValueXml :: ByteString
xsiOnValueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

xsdAndXsiOnValueXml :: ByteString
xsdAndXsiOnValueXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1'>",
      "          <Value xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xsi:type='xsd:int'>5</Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

unprefixedArrayOfIntXml :: ByteString
unprefixedArrayOfIntXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='ArrayOfInt'><int>7</int></Value>",
      "        </Items>",
      "      </RItemList>",
      "    </ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

unprefixedXsdIntXml :: ByteString
unprefixedXsdIntXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns='http://www.w3.org/2001/XMLSchema' xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <o:ReadResponse xmlns:o='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <o:RItemList>",
      "        <o:Items ItemName='Name1'>",
      "          <o:Value xsi:type='int'>5</o:Value>",
      "        </o:Items>",
      "      </o:RItemList>",
      "    </o:ReadResponse>",
      "  </e:Body>",
      "</e:Envelope>"
    ]

unprefixedIntUnderOpcXml :: ByteString
unprefixedIntUnderOpcXml =
  Char8.unlines
    [ "<?xml version='1.0' encoding='UTF-8'?>",
      "<e:Envelope xmlns:e='http://www.w3.org/2003/05/soap-envelope' xmlns:xsd='http://www.w3.org/2001/XMLSchema' xmlns:xsi='http://www.w3.org/2001/XMLSchema-instance'>",
      "  <e:Body>",
      "    <ReadResponse xmlns='http://opcfoundation.org/webservices/XMLDA/1.0/'>",
      "      <ReadResult RcvTime='2024-05-01T12:00:00Z' ReplyTime='2024-05-01T12:00:01Z' ServerState='running'/>",
      "      <RItemList>",
      "        <Items ItemName='Name1' Timestamp='2024-05-01T11:59:59Z'>",
      "          <Value xsi:type='int'>5</Value>",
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
