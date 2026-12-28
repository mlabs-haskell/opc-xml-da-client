-- |
-- Tests of the documents produced by the request encoders.
--
-- The encoders' output is parsed with xml-conduit. Since xml-conduit
-- accepts undeclared prefixes, drops namespace declarations,
-- does not check the legality of characters and, being a lenient parser,
-- cannot be relied on to apply XML 1.0 normalisation,
-- those checks are implemented here.
module OpcXmlDaClient.TestSuites.RequestEncoding (tests) where

import qualified Data.Attoparsec.Text as Atto
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as Lbs
import qualified Data.Map.Strict as Map
import qualified Data.Scientific as Scientific
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (minutesToTimeZone, utc)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as Uv
import OpcXmlDaClient.Base.Prelude hiding (Read, read)
import qualified OpcXmlDaClient.Protocol.Namespaces as Ns
import OpcXmlDaClient.Protocol.Types
import qualified OpcXmlDaClient.Protocol.XmlConstruction as Construction
import qualified OpcXmlDaClient.Protocol.XmlParsing as XmlParsing
import qualified OpcXmlDaClient.XmlSchemaValues.Attoparsec as XmlSchemaValuesAttoparsec
import OpcXmlDaClient.XmlSchemaValues.Types
import Test.QuickCheck (arbitrary, choose, counterexample, elements, forAll, ioProperty, listOf, (.&&.), (===))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)
import qualified Text.XML as Xml
import qualified XmlParser as Xp

tests :: [TestTree]
tests =
  [ testGroup "Envelopes and names" envelopeTests,
    testGroup "Test helpers" helperTests,
    testGroup "Escaping and white space" whitespaceTests,
    testGroup "Lexical forms" lexicalTests,
    testGroup "Timezones of dateTime" dateTimeZoneTests,
    testGroup "xsi:type" xsiTypeTests,
    testGroup "Null array elements" nilTests,
    testGroup "Round trips through the library's parser" roundTripTests
  ]

-- * Namespace-aware tree

-- | Namespace URI and local name.
type Name = (Maybe Text, Text)

data Elem = Elem
  { elemName :: Name,
    elemAttrs :: [(Name, Text)],
    -- | In-scope namespace declarations. The default namespace has the key @""@.
    elemScope :: Map Text Text,
    elemChildren :: [Elem],
    elemText :: Text
  }
  deriving (Show)

-- |
-- Parse a document, resolving the namespaces ourselves.
-- Returns the tree and the namespace well-formedness violations.
--
-- To get hold of the declarations, which xml-conduit discards,
-- they get renamed before parsing. Test values must not contain @" xmlns"@.
parseRaw :: Text -> Either String (Elem, [String])
parseRaw source =
  case Xml.parseLBS def (Lbs.fromStrict (TextEncoding.encodeUtf8 renamed)) of
    Left e -> Left (show e)
    Right (Xml.Document _ root _) -> Right (resolve (Map.singleton "xml" "http://www.w3.org/XML/1998/namespace") root)
  where
    renamed = Text.replace " xmlns" " nsdecl" source
    resolve outerScope (Xml.Element name attrs nodes) =
      ( Elem resolvedName resolvedAttrs scope children text,
        declProblems <> nameProblems <> concat attrProblems <> concat childProblems
      )
      where
        attrList = Map.toList attrs
        declaration (Xml.Name local _ prefix, v)
          | prefix == Just "nsdecl" = Just (local, v)
          | prefix == Nothing && local == "nsdecl" = Just ("", v)
          | otherwise = Nothing
        declarations = mapMaybe declaration attrList
        scope = Map.union (Map.fromList declarations) outerScope
        declProblems =
          [ "prefix " <> show p <> " declared with an empty namespace URI"
            | (p, uri) <- declarations,
              p /= "",
              uri == ""
          ]
        (resolvedName, nameProblems) = resolveName (Map.lookup "" scope) name
        (resolvedAttrs, attrProblems) =
          unzip
            [ ((n, v), problems)
              | a@(attrName, v) <- attrList,
                isNothing (declaration a),
                let (n, problems) = resolveName Nothing attrName
            ]
        resolveName defaultNs (Xml.Name local _ prefix) =
          case prefix of
            Nothing -> ((mfilter (/= "") defaultNs, local), [])
            Just p -> case Map.lookup p scope of
              Just uri -> ((Just uri, local), [])
              Nothing -> ((Nothing, local), ["undeclared prefix " <> show p <> " on " <> show local])
        (children, childProblems) = unzip [resolve scope e | Xml.NodeElement e <- nodes]
        text = mconcat [t | Xml.NodeContent t <- nodes]

isXmlChar :: Char -> Bool
isXmlChar c =
  c == '\t' || c == '\n' || c == '\r'
    || (c >= ' ' && c <= '\xD7FF')
    || (c >= '\xE000' && c <= '\xFFFD')
    || c >= '\x10000'

decode :: ByteString -> IO Text
decode = either (assertFailure . show) pure . TextEncoding.decodeUtf8'

-- | Parse, requiring XML 1.0 and namespace well-formedness.
parseStrict :: ByteString -> IO Elem
parseStrict bytes = do
  source <- decode bytes
  let illegal = filter (not . isXmlChar) (Text.unpack source)
  unless (null illegal) $
    assertFailure ("Not well-formed: characters illegal in XML 1.0: " <> show illegal <> " in " <> show source)
  case parseRaw source of
    Left e -> assertFailure ("Does not parse: " <> e <> " in " <> show source)
    Right (root, problems) -> do
      unless (null problems) $
        assertFailure ("Not namespace-well-formed: " <> show problems <> " in " <> show source)
      pure root

-- |
-- What a conformant XML 1.0 processor does before reporting content:
-- line-end normalisation (section 2.11) and
-- attribute-value normalisation of literal white space (section 3.3.3).
-- Assumes no comments and CDATA sections, which the encoders do not produce.
normalise :: Text -> Text
normalise =
  Text.pack . outside . Text.unpack . Text.replace "\r" "\n" . Text.replace "\r\n" "\n"
  where
    outside = \case
      '<' : t -> '<' : inTag t
      c : t -> c : outside t
      [] -> []
    inTag = \case
      '>' : t -> '>' : outside t
      c : t
        | c == '"' || c == '\'' -> c : inValue c t
        | otherwise -> c : inTag t
      [] -> []
    inValue q = \case
      c : t
        | c == q -> c : inTag t
        | c == '\t' || c == '\n' -> ' ' : inValue q t
        | otherwise -> c : inValue q t
      [] -> []

-- * Navigation

opc, soap, xsi, xsd :: Text -> Name
opc = (Just Ns.opc,)
soap = (Just Ns.soapEnv,)
xsi = (Just Ns.xsi,)
xsd = (Just Ns.xsd,)

unqualified :: Text -> Name
unqualified = (Nothing,)

child :: Name -> Elem -> IO Elem
child name parent =
  case filter ((== name) . elemName) (elemChildren parent) of
    [x] -> pure x
    xs ->
      assertFailure $
        "Expected one child " <> show name <> " of " <> show (elemName parent)
          <> ", got "
          <> show (length xs)

path :: [Name] -> Elem -> IO Elem
path names root = foldM (flip child) root names

attr :: Name -> Elem -> IO Text
attr name x =
  maybe
    (assertFailure ("No attribute " <> show name <> " on " <> show (elemName x) <> ", attributes: " <> show (elemAttrs x)))
    pure
    (lookup name (elemAttrs x))

descendants :: Elem -> [Elem]
descendants x = x : concatMap descendants (elemChildren x)

-- | Resolve a QName occurring in content against the in-scope declarations.
resolveQName :: Elem -> Text -> Either String Name
resolveQName x qName =
  case Text.splitOn ":" qName of
    [local] -> Right (mfilter (/= "") (Map.lookup "" (elemScope x)), local)
    [prefix, local] -> case Map.lookup prefix (elemScope x) of
      Just uri -> Right (Just uri, local)
      Nothing -> Left ("undeclared prefix in " <> show qName)
    _ -> Left ("not a QName: " <> show qName)

-- * Requests

noOptions :: RequestOptions
noOptions = RequestOptions False False False False False Nothing Nothing Nothing

fullOptions :: RequestOptions
fullOptions =
  RequestOptions True True True True True (Just sampleTime) (Just "handle") (Just "en-US")

itemValue :: Maybe Value -> ItemValue
itemValue v = ItemValue Nothing v Nothing Nothing Nothing (Just "item") Nothing Nothing Nothing

writeOf :: [ItemValue] -> Write
writeOf items =
  Write Nothing (Just (WriteRequestItemList (V.fromList items) Nothing)) False

writeBytes :: [Value] -> ByteString
writeBytes = Construction.write . writeOf . map (itemValue . Just)

readOfItemName :: Text -> ByteString
readOfItemName name =
  Construction.read . Read Nothing . Just $
    ReadRequestItemList (V.singleton (ReadRequestItem Nothing Nothing (Just name) Nothing Nothing)) Nothing Nothing Nothing

itemsPath :: [Name]
itemsPath = [soap "Body", opc "Write", opc "ItemList"]

-- | The @Value@ elements of a Write request.
valueElems :: Elem -> IO [Elem]
valueElems root = do
  itemList <- path itemsPath root
  traverse (child (opc "Value")) (elemChildren itemList)

valueElem :: Value -> IO Elem
valueElem v = do
  root <- parseStrict (writeBytes [v])
  path (itemsPath <> [opc "Items", opc "Value"]) root

sampleTime :: DateTime
sampleTime = DateTime sampleLocalTime (Just utc)

sampleLocalTime :: LocalTime
sampleLocalTime = fromMaybe (error "Bad time") (readMaybe "2021-03-04 05:06:07.25")

sampleDay :: Day
sampleDay = fromMaybe (error "Bad day") (readMaybe "2021-03-04")

sampleQuality :: OpcQuality
sampleQuality = OpcQuality GoodQualityBits NoneLimitBits 7

-- | One value of each constructor with the type name it must be tagged with.
sampleValues :: [(Value, Name)]
sampleValues =
  [ (StringValue "a", xsd "string"),
    (BooleanValue True, xsd "boolean"),
    (FloatValue 1.5, xsd "float"),
    (DoubleValue 2.5, xsd "double"),
    (DecimalValue 12.5, xsd "decimal"),
    (LongValue (-1), xsd "long"),
    (IntValue (-2), xsd "int"),
    (ShortValue (-3), xsd "short"),
    (ByteValue (-4), xsd "byte"),
    (UnsignedLongValue 1, xsd "unsignedLong"),
    (UnsignedIntValue 2, xsd "unsignedInt"),
    (UnsignedShortValue 3, xsd "unsignedShort"),
    (UnsignedByteValue 4, xsd "unsignedByte"),
    (Base64BinaryValue "bytes", xsd "base64Binary"),
    (DateTimeValue sampleTime, xsd "dateTime"),
    (TimeValue (Time (TimeOfDay 1 2 3) Nothing), xsd "time"),
    (DateValue (Date sampleDay Nothing), xsd "date"),
    (DurationValue (Duration True (CalendarDiffTime 14 90061)), xsd "duration"),
    (QNameValue (NamespacedQName "urn:q" "n"), xsd "QName"),
    (ArrayOfByteValue (Uv.fromList [1]), opc "ArrayOfByte"),
    (ArrayOfShortValue (Uv.fromList [1]), opc "ArrayOfShort"),
    (ArrayOfUnsignedShortValue (Uv.fromList [1]), opc "ArrayOfUnsignedShort"),
    (ArrayOfIntValue (Uv.fromList [1]), opc "ArrayOfInt"),
    (ArrayOfUnsignedIntValue (Uv.fromList [1]), opc "ArrayOfUnsignedInt"),
    (ArrayOfLongValue (Uv.fromList [1]), opc "ArrayOfLong"),
    (ArrayOfUnsignedLongValue (Uv.fromList [1]), opc "ArrayOfUnsignedLong"),
    (ArrayOfFloatValue (Uv.fromList [1.5]), opc "ArrayOfFloat"),
    (ArrayOfDecimalValue (V.fromList [12.5]), opc "ArrayOfDecimal"),
    (ArrayOfDoubleValue (Uv.fromList [1.5]), opc "ArrayOfDouble"),
    (ArrayOfBooleanValue (Uv.fromList [True]), opc "ArrayOfBoolean"),
    (ArrayOfStringValue (V.fromList ["a"]), opc "ArrayOfString"),
    (ArrayOfDateTimeValue (V.fromList [sampleTime]), opc "ArrayOfDateTime"),
    (ArrayOfAnyTypeValue (V.fromList [Just (IntValue 1)]), opc "ArrayOfAnyType"),
    (OpcQualityValue sampleQuality, opc "OPCQuality"),
    (NonStandardValue (ValueNonStandard (NamespacedQName "urn:custom" "Foo") []), (Just "urn:custom", "Foo"))
  ]

constructorName :: Value -> String
constructorName = showConstr . toConstr

-- * Parsing with the library's parsers

-- | Parse the first @Value@ of a Write request with the library's value parser.
parseWrittenValue :: ByteString -> Either Text Value
parseWrittenValue =
  Xp.parseLazyByteString parser . Lbs.fromStrict
  where
    parser =
      at (soap "Body") $
        at (opc "Write") $
          at (opc "ItemList") $
            at (opc "Items") $
              at (opc "Value") XmlParsing.value
    at :: Name -> Xp.Element a -> Xp.Element a
    at (ns, name) = Xp.childrenByName . Xp.byName ns name

roundTrip :: Value -> Assertion
roundTrip v =
  let bytes = writeBytes [v]
   in case parseWrittenValue bytes of
        Right v' | v' == v -> pure ()
        result -> assertFailure ("Written " <> show v <> ", parsed back as " <> show result <> " from " <> show bytes)

-- * Envelopes and names

operations :: [(Text, ByteString)]
operations =
  [ ("GetStatus", Construction.getStatus (GetStatus (Just "en-US") (Just "handle"))),
    ( "Read",
      Construction.read . Read (Just fullOptions) . Just $
        ReadRequestItemList
          (V.singleton (ReadRequestItem (Just "path") (Just reqType) (Just "item") (Just "h") (Just 1)))
          (Just "path")
          (Just reqType)
          (Just 2)
    ),
    ( "Write",
      Construction.write $
        Write
          (Just fullOptions)
          ( Just
              ( WriteRequestItemList
                  ( V.singleton
                      ( ItemValue
                          (Just "diag")
                          (Just (IntValue 1))
                          (Just sampleQuality)
                          (Just reqType)
                          (Just "path")
                          (Just "item")
                          (Just "h")
                          (Just sampleTime)
                          (Just (NamespacedQName Ns.opc "S_CLAMP"))
                      )
                  )
                  (Just "path")
              )
          )
          True
    ),
    ( "Subscribe",
      Construction.subscribe . (\list -> Subscribe (Just noOptions) (Just list) True (Just 100)) $
        SubscribeRequestItemList
          (V.singleton (SubscribeRequestItem (Just "path") (Just reqType) (Just "item") (Just "h") (Just 0.5) (Just 1) (Just True)))
          (Just "path")
          (Just reqType)
          (Just 0.5)
          (Just 2)
          (Just False)
    ),
    ( "SubscriptionPolledRefresh",
      Construction.subscriptionPolledRefresh $
        SubscriptionPolledRefresh (Just noOptions) (V.fromList ["a", "b"]) (Just sampleTime) 100 True
    ),
    ("SubscriptionCancel", Construction.subscriptionCancel (SubscriptionCancel (Just "sub") (Just "handle"))),
    ( "Browse",
      Construction.browse $
        Browse
          (V.singleton reqType)
          (Just "en-US")
          (Just "handle")
          (Just "path")
          (Just "item")
          (Just "cont")
          10
          BranchBrowseFilter
          (Just "*")
          (Just "vendor")
          True
          False
          True
    ),
    ( "GetProperties",
      Construction.getProperties $
        GetProperties
          (V.singleton (ItemIdentifier (Just "path") (Just "item")))
          (V.singleton reqType)
          (Just "en-US")
          (Just "handle")
          (Just "path")
          True
          False
          True
    )
  ]
  where
    reqType = NamespacedQName Ns.xsd "int"

envelopeTests :: [TestTree]
envelopeTests =
  [ testCase ("envelope of " <> Text.unpack operation) $ do
      root <- parseStrict bytes
      elemName root @?= soap "Envelope"
      let names = map elemName (elemChildren root)
      assertBool (show names) (names == [soap "Body"] || names == [soap "Header", soap "Body"])
      body <- child (soap "Body") root
      map elemName (elemChildren body) @?= [opc operation]
    | (operation, bytes) <- operations
  ]
    <> [ testCase "QName-valued content resolves (ReqType, ResultID, ValueTypeQualifier, PropertyNames, QName value)" $ do
           roots <- traverse (parseStrict . snd) operations
           qNameRoot <- parseStrict (writeBytes [QNameValue (NamespacedQName "urn:q" "n")])
           qNameElem <- path (itemsPath <> [opc "Items", opc "Value"]) qNameRoot
           resolveQName qNameElem (elemText qNameElem) @?= Right (Just "urn:q", "n")
           let inAttributes =
                 [ resolveQName x v
                   | x <- concatMap descendants roots,
                     ((Nothing, n), v) <- elemAttrs x,
                     n `elem` ["ReqType", "ResultID", "ValueTypeQualifier"]
                 ]
               inElements =
                 [ resolveQName x (elemText x)
                   | x <- concatMap descendants roots,
                     elemName x == opc "PropertyNames"
                 ]
           length inElements @?= 2
           assertBool "no QName attributes found" (not (null inAttributes))
           for_ (inAttributes <> inElements) \r ->
             assertBool (show r) (r `elem` [Right (xsd "int"), Right (opc "S_CLAMP")]),
         testCase "prefixed element names of a custom value keep their namespace" $ do
           bytes <- rewrite "" "<cust:child>1</cust:child>"
           void (customChild bytes)
       ]

-- * Test helpers

helperTests :: [TestTree]
helperTests =
  [ testCase "the value samples cover every Value constructor" $
      sort (map (constructorName . fst) sampleValues)
        @?= sort (map showConstr (dataTypeConstrs (dataTypeOf (StringValue "")))),
    testCase "the namespace parser of these tests detects undeclared prefixes and resolves declared ones" $
      case parseRaw "<a xmlns=\"urn:d\" xmlns:p=\"urn:p\"><p:b q:c=\"1\"/></a>" of
        Left e -> assertFailure e
        Right (root, problems) -> do
          elemName root @?= (Just "urn:d", "a")
          map elemName (elemChildren root) @?= [(Just "urn:p", "b")]
          length problems @?= 1,
    testCase "the normalisation of these tests follows XML 1.0" $
      normalise "<a b=\"x\ty\r\nz\">c\r\nd\te\r</a>" @?= "<a b=\"x y z\">c\nd\te\n</a>"
  ]

-- * Escaping and white space

-- | The string value of a Write request, as reported by the parser for the given source.
textValueIn :: Text -> IO Text
textValueIn source = do
  (root, _) <- either assertFailure pure (parseRaw source)
  elemText <$> path (itemsPath <> [opc "Items", opc "Value"]) root

itemNameIn :: Text -> IO Text
itemNameIn source = do
  (root, _) <- either assertFailure pure (parseRaw source)
  items <- path [soap "Body", opc "Read", opc "ItemList", opc "Items"] root
  attr (unqualified "ItemName") items

-- |
-- Two variants of each round trip: with xml-conduit on the bytes as they are,
-- and with XML 1.0 normalisation applied to the bytes first.
survives :: String -> (Text -> ByteString) -> (Text -> IO Text) -> Text -> [TestTree]
survives label encode extract input =
  [ testCase (label <> " (xml-conduit on the raw bytes)") $ check pure,
    testCase (label <> " (after XML 1.0 normalisation)") $ check (pure . normalise)
  ]
  where
    check preprocess = do
      let bytes = encode input
      _ <- parseStrict bytes
      source <- preprocess =<< decode bytes
      actual <- extract source
      unless (actual == input) $
        assertFailure ("sent " <> show input <> ", received " <> show actual <> "; bytes: " <> show bytes)

whitespaceTests :: [TestTree]
whitespaceTests =
  concat
    [ survives "markup characters in element text survive" inText textValueIn "a<b>&\"'c ]]> d",
      survives "markup characters in an attribute survive" readOfItemName itemNameIn "a<b>&\"'c ]]> d",
      survives "LF and TAB in element text survive" inText textValueIn "a\nb\tc",
      survives "CR in element text survives" inText textValueIn "a\rb",
      survives "CRLF in element text survives" inText textValueIn "a\r\nb",
      survives "CR in an attribute survives" readOfItemName itemNameIn "a\rb",
      survives "LF in an attribute survives" readOfItemName itemNameIn "a\nb",
      survives "TAB in an attribute survives" readOfItemName itemNameIn "a\tb",
      survives "text consisting of CRs survives" inText textValueIn "\r\r",
      survives "leading and trailing white space in an attribute survives" readOfItemName itemNameIn "\t\r\n a \r\n\t",
      [ testCase "CR, LF and TAB are written as character references" $ do
          assertContains "ItemName=\"a&#13;&#10;&#9;b\"" (readOfItemName "a\r\n\tb")
          assertContains ">a&#13;\n\tb</" (inText "a\r\n\tb"),
        testCase "markup characters, LF and TAB in a string value are read back" $ do
          let value = StringValue "<>&\"' \n\t"
          _ <- parseStrict (writeBytes [value])
          roundTrip value,
        testCase "an empty string value does not become a self-closing element" $
          assertContains "></ns2:Value>" (inText ""),
        testCase "white space in a custom value is referenced too" $ do
          bytes <- rewrite "" "<cust:child ref=\"a&#10;b\">c&#13;d</cust:child>"
          assertContains "ref=\"a&#10;b\"" bytes
          assertContains ">c&#13;d</" bytes,
        testProperty "any string of markup and white space survives in text and attributes" $
          forAll (listOf (elements "a <>&\"'\r\n\t\x85\x2028")) \chars ->
            let input = Text.pack chars
                received encode extract = do
                  source <- decode (encode input)
                  extract (normalise source)
             in ioProperty do
                  inElement <- received inText textValueIn
                  inAttribute <- received readOfItemName itemNameIn
                  pure (inElement === input .&&. inAttribute === input)
      ]
    ]
  where
    inText t = writeBytes [StringValue t]
    assertContains expected bytes = do
      source <- decode bytes
      assertBool (show expected <> " not in " <> show source) (Text.isInfixOf expected source)

-- * Custom values

-- | A server-like document carrying a value of a custom type.
customSource :: Text -> Text -> ByteString
customSource declarations content =
  TextEncoding.encodeUtf8 $
    "<e:Envelope xmlns:e=\"" <> Ns.soapEnv <> "\" xmlns:opc=\"" <> Ns.opc <> "\" xmlns:xsi=\""
      <> Ns.xsi
      <> "\" xmlns:cust=\"urn:custom\" "
      <> declarations
      <> "><e:Body><opc:Value xsi:type=\"cust:Foo\">"
      <> content
      <> "</opc:Value></e:Body></e:Envelope>"

-- | Read a custom value with the library's parser and write it back.
rewrite :: Text -> Text -> IO ByteString
rewrite declarations content =
  case Xp.parseLazyByteString parser (Lbs.fromStrict (customSource declarations content)) of
    Left e -> assertFailure ("Cannot parse the source: " <> show e)
    Right v -> pure (writeBytes [v])
  where
    parser =
      Xp.childrenByName . Xp.byName (Just Ns.soapEnv) "Body" $
        Xp.childrenByName $
          Xp.byName (Just Ns.opc) "Value" XmlParsing.value

customChild :: ByteString -> IO Elem
customChild bytes = do
  root <- parseStrict bytes
  path (itemsPath <> [opc "Items", opc "Value", (Just "urn:custom", "child")]) root

-- * xsi:type

assertQName :: ByteString -> Elem -> Text -> Name -> Assertion
assertQName bytes x qName expected =
  unless (resolveQName x qName == Right expected) $
    assertFailure $
      show qName <> " must resolve to " <> show expected <> ", got " <> show (resolveQName x qName)
        <> "; bytes: "
        <> show bytes

xsiTypeTests :: [TestTree]
xsiTypeTests =
  [ testCase "xsi:type of an OpcQualityValue resolves to {OPC}OPCQuality" $ do
      let bytes = writeBytes [OpcQualityValue sampleQuality]
      x <- valueElem (OpcQualityValue sampleQuality)
      t <- attr (xsi "type") x
      assertQName bytes x t (opc "OPCQuality"),
    testCase "library parser reads back the fields of an OpcQualityValue" $
      for_
        [ OpcQuality BadCommFailureQualityBits LowLimitBits 0,
          OpcQuality UncertainEUExceededQualityBits ConstantLimitBits 255
        ]
        (roundTrip . OpcQualityValue),
    testCase "xsi:type of every Value constructor resolves to the expected type" $ do
      root <- parseStrict (writeBytes (map fst sampleValues))
      values <- valueElems root
      length values @?= length sampleValues
      wrong <- fmap catMaybes . for (zip sampleValues values) $ \((v, expected), x) -> do
        t <- attr (xsi "type") x
        let actual = resolveQName x t
        pure
          if actual == Right expected
            then Nothing
            else Just (constructorName v <> ": xsi:type=" <> show t <> " resolves to " <> show actual <> ", expected " <> show expected)
      unless (null wrong) $ assertFailure (intercalate "\n" wrong)
  ]

-- * Null array elements

nilArray :: Value
nilArray = ArrayOfAnyTypeValue (V.fromList [Just (IntValue 1), Nothing])

nilTests :: [TestTree]
nilTests =
  [ testCase "a null array element carries xsi:nil=\"true\"" $ do
      x <- valueElem nilArray
      case elemChildren x of
        [_, nil] -> do
          elemName nil @?= opc "anyType"
          unless (lookup (xsi "nil") (elemAttrs nil) == Just "true") $
            assertFailure ("attributes of the null element: " <> show (elemAttrs nil) <> "; bytes: " <> show (writeBytes [nilArray]))
        other -> assertFailure (show other),
    testCase "library parser reads back a null array element" $
      roundTrip nilArray,
    testCase "library parser reads back null elements at any position and depth" $
      roundTrip . ArrayOfAnyTypeValue . V.fromList $
        [ Nothing,
          Just (ArrayOfAnyTypeValue (V.fromList [Nothing, Just (StringValue "a")])),
          Nothing
        ]
  ]

-- * Lexical forms

isDigits :: Text -> Bool
isDigits t = not (Text.null t) && Text.all (\c -> c >= '0' && c <= '9') t

dropSign :: Text -> Text
dropSign t = fromMaybe t (Text.stripPrefix "-" t <|> Text.stripPrefix "+" t)

isXsdDecimal :: Text -> Bool
isXsdDecimal t =
  case Text.splitOn "." (dropSign t) of
    [i] -> isDigits i
    [i, f] -> (isDigits i && (Text.null f || isDigits f)) || (Text.null i && isDigits f)
    _ -> False

isXsdDouble :: Text -> Bool
isXsdDouble t =
  t `elem` ["INF", "-INF", "NaN"]
    || case Text.split (\c -> c == 'e' || c == 'E') t of
      [m] -> isXsdDecimal m
      [m, e] -> isXsdDecimal m && isDigits (dropSign e)
      _ -> False

lexical :: String -> Value -> (Text -> Bool) -> TestTree
lexical label v valid =
  testCase label $ do
    x <- valueElem v
    assertBool ("emitted " <> show (elemText x)) (valid (elemText x))

lexicalTests :: [TestTree]
lexicalTests =
  [ lexical "decimal 0.05 is a valid xsd:decimal" (DecimalValue 0.05) isXsdDecimal,
    lexical "decimal 12345678 is a valid xsd:decimal" (DecimalValue 12345678) isXsdDecimal,
    lexical "decimal 12.5 is a valid xsd:decimal" (DecimalValue 12.5) isXsdDecimal,
    lexical "double +infinity is INF" (DoubleValue (1 / 0)) (== "INF"),
    lexical "double -infinity is -INF" (DoubleValue (-1 / 0)) (== "-INF"),
    lexical "double NaN is NaN" (DoubleValue (0 / 0)) (== "NaN"),
    lexical "double 0.05 is a valid xsd:double" (DoubleValue 0.05) isXsdDouble,
    lexical "double 1.0e300 is a valid xsd:double" (DoubleValue 1.0e300) isXsdDouble,
    lexical "float +infinity is INF" (FloatValue (1 / 0)) (== "INF"),
    lexical "float -infinity is -INF" (FloatValue (-1 / 0)) (== "-INF"),
    lexical "float NaN is NaN" (FloatValue (0 / 0)) (== "NaN"),
    lexical "float 0.05 is a valid xsd:float" (FloatValue 0.05) isXsdDouble,
    lexical "boolean True is true" (BooleanValue True) (== "true"),
    lexical "boolean False is false" (BooleanValue False) (== "false"),
    lexical "dateTime in UTC ends with Z" (DateTimeValue sampleTime) (== "2021-03-04T05:06:07.25Z"),
    lexical "dateTime with a zero offset ends with Z" (DateTimeValue (DateTime sampleLocalTime (Just (minutesToTimeZone 0)))) (== "2021-03-04T05:06:07.25Z"),
    lexical "dateTime with an offset ends with it" (DateTimeValue (DateTime sampleLocalTime (Just (minutesToTimeZone 120)))) (== "2021-03-04T05:06:07.25+02:00"),
    lexical "dateTime without a timezone has no designator" (DateTimeValue (DateTime sampleLocalTime Nothing)) (== "2021-03-04T05:06:07.25"),
    testCase "Deadband +infinity is INF" $ do
      let list = SubscribeRequestItemList V.empty Nothing Nothing (Just (1 / 0)) Nothing Nothing
      root <- parseStrict (Construction.subscribe (Subscribe Nothing (Just list) False Nothing))
      itemList <- path [soap "Body", opc "Subscribe", opc "ItemList"] root
      deadband <- attr (unqualified "Deadband") itemList
      deadband @?= "INF",
    testCase "exact lexical forms of decimals" $
      for_
        [ (0, "0.0"),
          (-0, "0.0"),
          (0.05, "0.05"),
          (-0.05, "-0.05"),
          (12.5, "12.5"),
          (100, "100.0"),
          (12345678, "12345678.0"),
          (-12345678.9, "-12345678.9"),
          (1e-20, "0.00000000000000000001"),
          (1e21, "1000000000000000000000.0"),
          (123456789012345678901234567890.000000000000000000012345, "123456789012345678901234567890.000000000000000000012345")
        ]
        \(x, expected) -> do
          element <- valueElem (DecimalValue x)
          elemText element @?= expected,
    testCase "decimal array items have no exponent" $ do
      x <- valueElem (ArrayOfDecimalValue (V.fromList [1e-7, -1e7]))
      map elemText (elemChildren x) @?= ["0.0000001", "-10000000.0"],
    testCase "array items spell the infinities INF and -INF" $ do
      floats <- valueElem (ArrayOfFloatValue (Uv.fromList [1 / 0, -1 / 0]))
      map elemText (elemChildren floats) @?= ["INF", "-INF"]
      doubles <- valueElem (ArrayOfDoubleValue (Uv.fromList [1 / 0, -1 / 0]))
      map elemText (elemChildren doubles) @?= ["INF", "-INF"],
    lexical "double -0 keeps its sign" (DoubleValue (-0)) (== "-0.0"),
    testCase "a decimal with a huge exponent does not expand into a huge document" $
      for_ [10000000, -10000000] \exponent10 -> do
        let size = ByteString.length (writeBytes [DecimalValue (Scientific.scientific 1 exponent10)])
        assertBool ("exponent " <> show exponent10 <> " gives a document of " <> show size <> " bytes") (size < 1000),
    testCase "a decimal is written in fixed notation up to an exponent of 10000" $ do
      let zeros n = Text.replicate n "0"
      for_
        [ (10000, "1" <> zeros 10000 <> ".0"),
          (-10000, "0." <> zeros 9999 <> "1"),
          (10001, "1.0e10001"),
          (-10001, "1.0e-10001")
        ]
        \(exponent10, expected) -> do
          x <- valueElem (DecimalValue (Scientific.scientific 1 exponent10))
          assertBool ("wrong lexical form for exponent " <> show exponent10) (elemText x == expected),
    testProperty "any decimal is written exactly and without exponent" $
      forAll ((,) <$> arbitrary <*> choose (-60, 60)) \(coefficient, exponent10) ->
        let x = Scientific.scientific coefficient exponent10
         in ioProperty do
              written <- elemText <$> valueElem (DecimalValue x)
              pure $
                counterexample (show written) $
                  isXsdDecimal written && readMaybe (Text.unpack written) == Just x
  ]

-- * Timezones of dateTime

-- | A dateTime from a response must go into a request with the same local time,
-- the same offset and the same presence of the zone.
dateTimeZoneTests :: [TestTree]
dateTimeZoneTests =
  [ testCase "RequestDeadline" $
      writtenBack \time -> do
        let options = RequestOptions False False False False False (Just time) Nothing Nothing
        root <- parseStrict (Construction.read (Read (Just options) Nothing))
        attr (unqualified "RequestDeadline") =<< path [soap "Body", opc "Read", opc "Options"] root,
    testCase "HoldTime" $
      writtenBack \time -> do
        root <- parseStrict (Construction.subscriptionPolledRefresh (SubscriptionPolledRefresh Nothing V.empty (Just time) 0 False))
        attr (unqualified "HoldTime") =<< path [soap "Body", opc "SubscriptionPolledRefresh"] root,
    testCase "Timestamp" $
      writtenBack \time -> do
        root <- parseStrict (Construction.write (writeOf [ItemValue Nothing Nothing Nothing Nothing Nothing (Just "item") Nothing (Just time) Nothing]))
        attr (unqualified "Timestamp") =<< path (itemsPath <> [opc "Items"]) root,
    testCase "dateTime value" $
      writtenBack \time ->
        elemText <$> valueElem (DateTimeValue time),
    testCase "ArrayOfDateTime value" $
      writtenBack \time -> do
        x <- valueElem (ArrayOfDateTimeValue (V.singleton time))
        pure (foldMap elemText (elemChildren x))
  ]
  where
    writtenBack :: (DateTime -> IO Text) -> Assertion
    writtenBack write =
      for_ ["2024-05-01T11:59:59", "2024-05-01T11:59:59.1234567", "2024-05-01T11:59:59Z", "2024-05-01T11:59:59+02:00", "2024-05-01T11:59:59.5-05:30"] \source -> do
        time <- either assertFailure pure (Atto.parseOnly XmlSchemaValuesAttoparsec.dateTime source)
        written <- write time
        written @?= source

-- * Round trips

roundTripTests :: [TestTree]
roundTripTests =
  testCase "reads back an array of values of different types" (roundTrip (ArrayOfAnyTypeValue (V.fromList [Just (IntValue 1), Just (StringValue "a")]))) :
    [ testCase ("reads back " <> constructorName v) (roundTrip v)
      | (v, _) <- sampleValues
    ]
