module OpcXmlDaClient.Protocol.XmlParsing where

import qualified Attoparsec.Data as AttoparsecData
import qualified Data.Attoparsec.Text as Atto
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Vector as Vector
import OpcXmlDaClient.Base.Prelude hiding (Read)
import qualified OpcXmlDaClient.Base.Vector as VectorUtil
import qualified OpcXmlDaClient.Protocol.Namespaces as Ns
import OpcXmlDaClient.Protocol.Types
import qualified OpcXmlDaClient.XmlSchemaValues.Attoparsec as XmlSchemaValuesAttoparsec
import OpcXmlDaClient.XmlSchemaValues.Types
import qualified Text.XML as Xml
import XmlParser

-- * Responses

-- |
-- Response with either a fault or an OPC element of the given name in its body.
--
-- The parser of the OPC element is provided with the namespace scope of that element.
scopedOpcResponse :: Text -> (NamespaceScope -> Element a) -> Element (Either SoapFault a)
scopedOpcResponse opcElementName opcElementParser = do
  elementNameIsOneOf [(Just Ns.soapEnv2, "Envelope"), (Just Ns.soapEnv, "Envelope")]
  _scope <- extendedNamespaceScope emptyNamespaceScope
  childrenByName $
    bySoapEnvName "Body" $ do
      _scope <- extendedNamespaceScope _scope
      childrenByName $
        Left <$> bySoapEnvName "Fault" (soapFault _scope)
          <|> Right <$> byOpcName _scope opcElementName opcElementParser

getStatusResponse :: Element (Either SoapFault GetStatusResponse)
getStatusResponse =
  opcResponse "GetStatusResponse" $
    childrenByName $ do
      _getStatusResult <- optional $ byName (Just Ns.opc) "GetStatusResult" $ replyBase
      _status <- optional $ byName (Just Ns.opc) "Status" $ serverStatus
      return $ GetStatusResponse _getStatusResult _status

readResponse :: Element (Either SoapFault ReadResponse)
readResponse =
  scopedOpcResponse "ReadResponse" $ \_scope ->
    childrenByName $ do
      _readResult <- optional $ byName (Just Ns.opc) "ReadResult" $ replyBase
      _rItemList <- optional $ byOpcName _scope "RItemList" scopedReplyItemList
      _errors <- VectorUtil.many $ byOpcName _scope "Errors" scopedOpcError
      return $ ReadResponse _readResult _rItemList _errors

writeResponse :: Element (Either SoapFault WriteResponse)
writeResponse =
  scopedOpcResponse "WriteResponse" $ \_scope ->
    childrenByName $ do
      _writeResult <- optional $ byName (Just Ns.opc) "WriteResult" $ replyBase
      _rItemList <- optional $ byOpcName _scope "RItemList" scopedReplyItemList
      _errors <- VectorUtil.many $ byOpcName _scope "Errors" scopedOpcError
      return $ WriteResponse _writeResult _rItemList _errors

subscribeResponse :: Element (Either SoapFault SubscribeResponse)
subscribeResponse =
  scopedOpcResponse "SubscribeResponse" $ \_scope ->
    join $
      attributesByName $ do
        _subHandle <- optional $ byName Nothing "ServerSubHandle" $ textContent
        return $
          childrenByName $ do
            _subscribeResult <- optional $ byName (Just Ns.opc) "SubscribeResult" $ replyBase
            _rItemList <- optional $ byOpcName _scope "RItemList" scopedSubscribeReplyItemList
            _errors <- subscriptionErrors _scope
            return $ SubscribeResponse _subscribeResult _rItemList _errors _subHandle

subscriptionPolledRefreshResponse :: Element (Either SoapFault SubscriptionPolledRefreshResponse)
subscriptionPolledRefreshResponse =
  scopedOpcResponse "SubscriptionPolledRefreshResponse" $ \_scope ->
    join $
      childrenByName $ do
        _subscriptionPolledRefreshResult <- optional $ byName (Just Ns.opc) "SubscriptionPolledRefreshResult" $ replyBase
        _invalidServerSubHandles <- VectorUtil.many $ byName (Just Ns.opc) "InvalidServerSubHandles" $ contentElement textContent
        _rItemList <- VectorUtil.many $ byOpcName _scope "RItemList" scopedSubscribePolledRefreshReplyItemList
        _errors <- subscriptionErrors _scope
        return $
          attributesByName $ do
            _dataBufferOverflow <- byName Nothing "DataBufferOverflow" booleanContent <|> pure False
            return $ SubscriptionPolledRefreshResponse _subscriptionPolledRefreshResult _invalidServerSubHandles _rItemList _errors _dataBufferOverflow

subscriptionCancelResponse :: Element (Either SoapFault SubscriptionCancelResponse)
subscriptionCancelResponse =
  opcResponse "SubscriptionCancelResponse" $
    childrenByName $ do
      _clientRequestHandle <- optional $ byName (Just Ns.opc) "ClientRequestHandle" $ contentElement textContent
      return $ SubscriptionCancelResponse _clientRequestHandle

browseResponse :: Element (Either SoapFault BrowseResponse)
browseResponse =
  scopedOpcResponse "BrowseResponse" $ \_scope ->
    join $
      childrenByName $ do
        _browseResult <- optional $ byName (Just Ns.opc) "BrowseResult" $ replyBase
        _elements <- VectorUtil.many $ byOpcName _scope "Elements" scopedBrowseElement
        _errors <- VectorUtil.many $ byOpcName _scope "Errors" scopedOpcError
        return $
          attributesByName $ do
            _continuationPoint <- optional $ byName Nothing "ContinuationPoint" $ textContent
            _moreElements <- byName Nothing "MoreElements" booleanContent <|> pure False
            return $ BrowseResponse _browseResult _elements _errors _continuationPoint _moreElements

getPropertiesResponse :: Element (Either SoapFault GetPropertiesResponse)
getPropertiesResponse =
  scopedOpcResponse "GetPropertiesResponse" $ \_scope ->
    childrenByName $ do
      _getPropertiesResult <- optional $ byName (Just Ns.opc) "GetPropertiesResult" $ replyBase
      _propertiesList <- VectorUtil.many $ byOpcName _scope "PropertyLists" scopedPropertyReplyList
      _errors <- VectorUtil.many $ byOpcName _scope "Errors" scopedOpcError
      return $ GetPropertiesResponse _getPropertiesResult _propertiesList _errors

-- * SOAP faults

-- |
-- Fault of either SOAP version.
--
-- Only the top-level code is required and has to be well-formed.
-- Everything else is optional and never makes the parser fail,
-- so that a sloppy server does not cost the user the whole fault.
--
-- A code without a prefix belongs to the default namespace, if there is one in scope:
-- @E_NOSUBSCRIPTION@ is 'UnnamespacedQName' only without it and 'NamespacedQName' otherwise.
soapFault :: NamespaceScope -> Element SoapFault
soapFault _outerScope = do
  _scope <- extendedNamespaceScope _outerScope
  childrenByName $ soapV1P2Fault _scope <|> soapV1P1Fault _outerScope _scope

-- |
-- Reference: <https://www.w3.org/TR/soap12-part1/#soapfault>.
soapV1P2Fault :: NamespaceScope -> ByName Element SoapFault
soapV1P2Fault _scope = do
  (_code, _subcodes) <- bySoapEnvName "Code" $ do
    _scope <- extendedNamespaceScope _scope
    childrenByName $ do
      _code <- bySoapEnvName "Value" $ soapV1P2FaultCode <$> qNameElement _scope
      _subcodes <- soapFaultSubcodes _scope
      return (_code, _subcodes)
  _reasons <-
    bySoapEnvName "Reason" (childrenByName (VectorUtil.many (bySoapEnvName "Text" (soapFaultReason id))))
      <|> pure mempty
  _node <- optional $ bySoapEnvName "Node" $ Text.strip <$> characterData
  _role <- optional $ bySoapEnvName "Role" $ Text.strip <$> characterData
  _detail <- optional $ bySoapEnvName "Detail" astElement
  return $ SoapFault _code (firstReasonText _reasons) (fromList _subcodes) _reasons _node _role _detail

-- |
-- Reference: <https://www.w3.org/TR/2000/NOTE-SOAP-20000508/#_Toc478383507>.
--
-- Takes the scope of the parent of the Fault element and the scope of the element itself.
soapV1P1Fault :: NamespaceScope -> NamespaceScope -> ByName Element SoapFault
soapV1P1Fault _outerScope _scope = do
  (_code, _subcodes) <- byFaultChildName "faultcode" $ soapV1P1FaultCode <$> qNameElement _scope
  _reasons <- fmap pure (byFaultChildName "faultstring" (soapFaultReason Text.strip)) <|> pure mempty
  _role <- optional $ byFaultChildName "faultactor" $ Text.strip <$> characterData
  _detail <- optional $ byFaultChildName "detail" astElement
  return $ SoapFault _code (firstReasonText _reasons) (fromList _subcodes) _reasons Nothing _role _detail
  where
    -- SOAP 1.1 leaves these elements unqualified,
    -- but \"xml-parser\" reports an unqualified child as belonging to
    -- the default namespace, which is in scope outside of Fault,
    -- even if that is undeclared with @xmlns=""@ on Fault or on the child.
    -- Besides that we tolerate them being in the default namespace declared on Fault or
    -- in the envelope namespace.
    byFaultChildName :: Text -> Element a -> ByName Element a
    byFaultChildName _name _parser =
      byName Nothing _name _parser
        <|> byName (declaredDefaultNamespace _outerScope) _name _parser
        <|> byName (declaredDefaultNamespace _scope) _name _parser
        <|> bySoapEnvName _name _parser

-- |
-- Subcodes in the order of nesting, starting from the outermost.
--
-- Subcodes, which have no value, are skipped.
-- A value, which is not a resolvable QName, is preserved verbatim as an unnamespaced name.
soapFaultSubcodes :: NamespaceScope -> ByName Element [QName]
soapFaultSubcodes _scope =
  bySoapEnvName "Subcode" subcode <|> pure []
  where
    subcode = do
      _scope <- extendedNamespaceScope _scope
      childrenByName $ do
        _value <- optional $ bySoapEnvName "Value" $ subcodeValue _scope
        _subcodes <- soapFaultSubcodes _scope
        return $ maybe id (:) (join _value) _subcodes
    subcodeValue _scope = do
      _scope <- extendedNamespaceScope _scope
      _text <- Text.strip . nodesQNameText <$> childNodes
      return $
        if Text.null _text
          then Nothing
          else Just $ either (const (UnnamespacedQName _text)) id $ resolvedQName _scope _text

soapFaultReason :: (Text -> Text) -> Element SoapFaultReason
soapFaultReason _textMapper = do
  _lang <- attributesByName $ optional $ byName (Just Ns.xml) "lang" textContent
  _text <- _textMapper <$> characterData
  return $ SoapFaultReason _lang _text

firstReasonText :: Vector SoapFaultReason -> Text
firstReasonText =
  maybe mempty #text . (Vector.!? 0)

-- |
-- Codes besides the standard ones are not allowed by SOAP 1.2,
-- but there are servers, which put their own codes here instead of a subcode.
soapV1P2FaultCode :: QName -> SoapFaultCode
soapV1P2FaultCode = \case
  NamespacedQName ns name
    | ns == Ns.soapEnv,
      Just code <- standardCode name ->
      StdSoapFaultCode code
  qName -> CustomSoapFaultCode qName
  where
    standardCode = \case
      "VersionMismatch" -> Just #versionMismatch
      "MustUnderstand" -> Just #mustUnderstand
      "DataEncodingUnknown" -> Just #dataEncodingUnknown
      "Sender" -> Just #sender
      "Receiver" -> Just #receiver
      _ -> Nothing

-- |
-- Code and subcodes of a SOAP 1.1 fault.
--
-- SOAP 1.1 has no subcodes. Instead it lets the standard codes be refined
-- using the dot-notation: @Client.Authentication@.
-- We interpret the part before the first dot as the code and
-- each of the following parts as a subcode in the same namespace.
soapV1P1FaultCode :: QName -> (SoapFaultCode, [QName])
soapV1P1FaultCode = \case
  NamespacedQName ns name
    | ns == Ns.soapEnv2,
      baseName : refinements <- Text.splitOn "." name,
      Just code <- standardCode baseName ->
      (StdSoapFaultCode code, NamespacedQName ns <$> filter (not . Text.null) refinements)
  qName -> (CustomSoapFaultCode qName, [])
  where
    standardCode = \case
      "VersionMismatch" -> Just #versionMismatch
      "MustUnderstand" -> Just #mustUnderstand
      "Client" -> Just #sender
      "Server" -> Just #receiver
      _ -> Nothing

-- * Details

replyBase :: Element ReplyBase
replyBase =
  attributesByName $ do
    _rcvTime <- byName Nothing "RcvTime" dateTimeContent
    _replyTime <- byName Nothing "ReplyTime" dateTimeContent
    _clientRequestHandle <- optional $ byName Nothing "ClientRequestHandle" textContent
    _revisedLocaleID <- optional $ byName Nothing "RevisedLocaleID" textContent
    _serverState <- byName Nothing "ServerState" serverStateContent
    return $ ReplyBase _rcvTime _replyTime _clientRequestHandle _revisedLocaleID _serverState

scopedSubscribeReplyItemList :: NamespaceScope -> Element SubscribeReplyItemList
scopedSubscribeReplyItemList _scope =
  join $
    attributesByName $ do
      _revisedSamplingRate <- optional $ byName Nothing "RevisedSamplingRate" $ attoparsedContent Atto.decimal
      return $ do
        _items <- childrenByName $ VectorUtil.many $ byOpcName _scope "Items" scopedSubscribeItemValue
        return (SubscribeReplyItemList _items _revisedSamplingRate)

scopedSubscribeItemValue :: NamespaceScope -> Element SubscribeItemValue
scopedSubscribeItemValue _scope =
  join $
    attributesByName $ do
      _revisedSamplingRate <- optional $ byName Nothing "RevisedSamplingRate" $ attoparsedContent Atto.decimal
      return $ do
        _itemValue <- childrenByName $ byOpcName _scope "ItemValue" scopedItemValue
        return (SubscribeItemValue _itemValue _revisedSamplingRate)

scopedOpcError :: NamespaceScope -> Element OpcError
scopedOpcError _scope =
  join $
    attributesByName $ do
      _id <- byName Nothing "ID" $ scopedQNameContent _scope
      return $
        childrenByName $ do
          _text <- optional $ byName (Just Ns.opc) "Text" $ contentElement textContent
          return $ OpcError _text _id

-- |
-- Errors of the responses to Subscribe and SubscriptionPolledRefresh.
--
-- The specification names the element \"Errors\" there as in all the other responses.
-- \"OPCError\" is the name of its type, which we also accept as the name of the element.
subscriptionErrors :: NamespaceScope -> ByName Element (Vector OpcError)
subscriptionErrors _scope =
  VectorUtil.many $
    byOpcName _scope "Errors" scopedOpcError <|> byOpcName _scope "OPCError" scopedOpcError

scopedItemValue :: NamespaceScope -> Element ItemValue
scopedItemValue _scope =
  join $
    attributesByName $ do
      _valueTypeQualifier <- optional $ byName Nothing "ValueTypeQualifier" $ scopedQNameContent _scope
      _itemPath <- optional $ byName Nothing "ItemPath" $ textContent
      _itemName <- optional $ byName Nothing "ItemName" $ textContent
      _clientItemHandle <- optional $ byName Nothing "ClientItemHandle" $ textContent
      _timestamp <- optional $ byName Nothing "Timestamp" $ dateTimeContent
      _resultId <- optional $ byName Nothing "ResultID" $ scopedQNameContent _scope
      return $ do
        childrenByName $ do
          _diagnosticInfo <- optional $ byName (Just Ns.opc) "DiagnosticInfo" $ contentElement textContent
          -- Both an absent and a nil Value give Nothing
          _value <- fmap join $ optional $ byOpcName _scope "Value" nillableValue
          _opcQuality <- optional $ byName (Just Ns.opc) "Quality" $ opcQuality
          return (ItemValue _diagnosticInfo _value _opcQuality _valueTypeQualifier _itemPath _itemName _clientItemHandle _timestamp _resultId)

-- |
-- A value element, which may be marked with @xsi:nil@.
--
-- A nil element gives 'Nothing', regardless of its @xsi:type@ and content.
-- Any marker besides @true@ and @1@ means that the element is not nil.
nillableValue :: NamespaceScope -> Element (Maybe Value)
nillableValue _scope = do
  _isNil <-
    attributesByName $
      -- Not "booleanContent", since that one takes anything starting with "t", "y" or "1" for true
      byName (Just Ns.xsi) "nil" (flip elem ["true", "1"] . Text.strip <$> textContent) <|> pure False
  if _isNil
    then return Nothing
    else fmap Just $ scopedValue _scope

-- |
-- A value of the type specified in @xsi:type@.
--
-- Values of types from foreign namespaces are provided as non-standard.
scopedValue :: NamespaceScope -> Element Value
scopedValue _scope = do
  (_type, _outerType) <-
    attributesByName $
      byName (Just Ns.xsi) "type" $
        (,) <$> scopedQNameContent _scope <*> optional adaptedQNameContent
  -- Types used to be resolved without regard for the default namespace and
  -- the declarations on this very element, and what was not a standard type in that view
  -- was provided as non-standard. So where the resolution now has a different outcome,
  -- an unknown type or malformed content must not make the whole response fail.
  if maybe False (/= _type) _outerType
    then do
      _element <- astElement
      either (const (nonStandardValue _type)) return $
        parseElementAst (typedValue False _scope) _element
    else typedValue (isJust _outerType) _scope

-- |
-- The flag tells whether to settle for the text before a comment, if the whole text is malformed.
-- That's how it used to be, so it is for the types that used to be recognized.
-- For the others it would turn an error or a non-standard value into a wrong value.
typedValue :: Bool -> NamespaceScope -> Element Value
typedValue _settleForFirstText _scope = do
  join $
    attributesByName $
      byName (Just Ns.xsi) "type" $ do
        _type <- scopedQNameContent _scope
        case _type of
          NamespacedQName _typeNs _typeName ->
            if _typeNs == Ns.xsd
              then case _typeName of
                "string" -> primitive #string stringContent
                "boolean" -> primitive #boolean booleanContent
                "float" -> primitive #float floatContent
                "double" -> primitive #double doubleContent
                "decimal" -> primitive #decimal decimalContent
                "long" -> primitive #long longContent
                "int" -> primitive #int intContent
                "short" -> primitive #short shortContent
                "byte" -> primitive #byte byteContent
                "unsignedLong" -> primitive #unsignedLong unsignedLongContent
                "unsignedInt" -> primitive #unsignedInt unsignedIntContent
                "unsignedShort" -> primitive #unsignedShort unsignedShortContent
                "unsignedByte" -> primitive #unsignedByte unsignedByteContent
                "base64Binary" -> return $ fmap #base64Binary $ contentElementOr base64BinaryContent base64BinaryContent
                "dateTime" -> primitive #dateTime dateTimeContent
                "time" -> primitive #time timeContent
                "date" -> primitive #date dateContent
                "duration" -> return $ fmap #duration $ contentElementOr durationContent durationContent
                "QName" -> return $ fmap #qName $ contentElementOr (scopedQNameContent _scope) (qNameContent *> scopedQNameContent _scope)
                _ -> fail $ "Unexpected XSD type: " <> show _typeName
              else
                if _typeNs == Ns.opc
                  then case _typeName of
                    "ArrayOfByte" -> arrayOfPrimitive "byte" #arrayOfByte byteContent
                    "ArrayOfShort" -> arrayOfPrimitive "short" #arrayOfShort shortContent
                    "ArrayOfUnsignedShort" -> arrayOfPrimitive "unsignedShort" #arrayOfUnsignedShort unsignedShortContent
                    "ArrayOfInt" -> arrayOfPrimitive "int" #arrayOfInt intContent
                    "ArrayOfUnsignedInt" -> arrayOfPrimitive "unsignedInt" #arrayOfUnsignedInt unsignedIntContent
                    "ArrayOfLong" -> arrayOfPrimitive "long" #arrayOfLong longContent
                    "ArrayOfUnsignedLong" -> arrayOfPrimitive "unsignedLong" #arrayOfUnsignedLong unsignedLongContent
                    "ArrayOfFloat" -> arrayOfPrimitive "float" #arrayOfFloat floatContent
                    "ArrayOfDecimal" -> arrayOfPrimitive "decimal" #arrayOfDecimal decimalContent
                    "ArrayOfDouble" -> arrayOfPrimitive "double" #arrayOfDouble doubleContent
                    "ArrayOfBoolean" -> arrayOfPrimitive "boolean" #arrayOfBoolean booleanContent
                    "ArrayOfString" -> arrayOfPrimitive "string" #arrayOfString stringContent
                    "ArrayOfDateTime" -> arrayOfPrimitive "dateTime" #arrayOfDateTime dateTimeContent
                    "ArrayOfAnyType" ->
                      return $
                        fmap #arrayOfAnyType $
                          childrenByName $
                            VectorUtil.many $
                              byOpcName _scope "anyType" $ \_scope -> do
                                _isNil <- attributesByName isNil
                                if _isNil
                                  then return Nothing
                                  else fmap Just $ scopedValue _scope
                    "OPCQuality" -> return $ fmap #opcQuality $ opcQuality
                    _ -> fail $ "Unexpected OPC type: " <> show _typeName
                  else nonStandard _type
          UnnamespacedQName _ -> nonStandard _type
  where
    contentElementOr :: Content a -> Content a -> Element a
    contentElementOr _content _firstTextContent =
      if _settleForFirstText
        then contentElementOrFirstText _content _firstTextContent
        else contentElement _content
    primitive constructor contentParser =
      return $ fmap constructor $ contentElement contentParser
    arrayOfPrimitive elementName constructor contentParser =
      return $ fmap constructor $ childrenByName $ VectorUtil.many $ byName (Just Ns.opc) elementName $ contentElement contentParser
    nonStandard =
      return . nonStandardValue

nonStandardValue :: QName -> Element Value
nonStandardValue _type =
  fmap (#nonStandard . ValueNonStandard _type) childNodes

opcQuality :: Element OpcQuality
opcQuality =
  attributesByName $ do
    _qualityField <- byName Nothing "QualityField" qualityBitsContent <|> pure #good
    _limitField <- byName Nothing "LimitField" limitBitsContent <|> pure #none
    _vendorField <- byName Nothing "VendorField" unsignedByteContent <|> pure 0
    return (OpcQuality _qualityField _limitField _vendorField)

serverStatus :: Element ServerStatus
serverStatus =
  join $
    childrenByName $ do
      _statusInfo <- optional $ byName (Just Ns.opc) "StatusInfo" $ contentElement textContent
      _vendorInfo <- optional $ byName (Just Ns.opc) "VendorInfo" $ contentElement textContent
      _supportedLocaleIds <- VectorUtil.many $ byName (Just Ns.opc) "SupportedLocaleIDs" $ contentElement textContent
      _supportedInterfaceVersions <- VectorUtil.many $ byName (Just Ns.opc) "SupportedInterfaceVersions" $ contentElement textContent
      return $
        attributesByName $ do
          _startTime <- byName Nothing "StartTime" $ dateTimeContent
          _productVersion <- optional $ byName Nothing "ProductVersion" $ textContent
          return $ ServerStatus _statusInfo _vendorInfo _supportedLocaleIds _supportedInterfaceVersions _startTime _productVersion

scopedReplyItemList :: NamespaceScope -> Element ReplyItemList
scopedReplyItemList _scope =
  join $
    childrenByName $ do
      _items <- VectorUtil.many $ byOpcName _scope "Items" scopedItemValue
      return $
        attributesByName $ do
          _reserved <- optional $ byName Nothing "Reserved" $ textContent
          return $ ReplyItemList _items _reserved

scopedSubscribePolledRefreshReplyItemList :: NamespaceScope -> Element SubscribePolledRefreshReplyItemList
scopedSubscribePolledRefreshReplyItemList _scope =
  join $
    childrenByName $ do
      _items <- VectorUtil.many $ byOpcName _scope "Items" scopedItemValue
      return $
        attributesByName $ do
          _subscriptionHandle <- optional $ byName Nothing "SubscriptionHandle" $ textContent
          return $ SubscribePolledRefreshReplyItemList _items _subscriptionHandle

scopedBrowseElement :: NamespaceScope -> Element BrowseElement
scopedBrowseElement _scope =
  join $
    childrenByName $ do
      _properties <- VectorUtil.many $ byOpcName _scope "Properties" scopedItemProperty
      return $
        attributesByName $ do
          _name <- optional $ byName Nothing "Name" textContent
          _itemPath <- optional $ byName Nothing "ItemPath" textContent
          _itemName <- optional $ byName Nothing "ItemName" textContent
          _isItem <- byName Nothing "IsItem" booleanContent
          _hasChildren <- byName Nothing "HasChildren" booleanContent
          return $ BrowseElement _properties _name _itemPath _itemName _isItem _hasChildren

scopedItemProperty :: NamespaceScope -> Element ItemProperty
scopedItemProperty _scope =
  join $
    childrenByName $ do
      -- Both an absent and a nil Value give Nothing
      _value <- fmap join $ optional $ byOpcName _scope "Value" nillableValue
      return $
        attributesByName $ do
          _name <- byName Nothing "Name" $ scopedQNameContent _scope
          _description <- optional $ byName Nothing "Description" textContent
          _itemPath <- optional $ byName Nothing "ItemPath" textContent
          _itemName <- optional $ byName Nothing "ItemName" textContent
          _resultId <- optional $ byName Nothing "ResultID" $ scopedQNameContent _scope
          return $ ItemProperty _value _name _description _itemPath _itemName _resultId

scopedPropertyReplyList :: NamespaceScope -> Element PropertyReplyList
scopedPropertyReplyList _scope = do
  join $
    childrenByName $ do
      _properties <- VectorUtil.many $ byOpcName _scope "Properties" scopedItemProperty
      return $
        attributesByName $ do
          _itemPath <- optional $ byName Nothing "ItemPath" $ textContent
          _itemName <- optional $ byName Nothing "ItemName" $ textContent
          _resultId <- optional $ byName Nothing "ResultID" $ scopedQNameContent _scope
          return $ PropertyReplyList _properties _itemPath _itemName _resultId

-- * Content

qualityBitsContent :: Content QualityBits
qualityBitsContent =
  enumContent
    [ ("bad", #bad),
      ("badConfigurationError", #badConfigurationError),
      ("badNotConnected", #badNotConnected),
      ("badDeviceFailure", #badDeviceFailure),
      ("badSensorFailure", #badSensorFailure),
      ("badLastKnownValue", #badLastKnownValue),
      ("badCommFailure", #badCommFailure),
      ("badOutOfService", #badOutOfService),
      ("badWaitingForInitialData", #badWaitingForInitialData),
      ("uncertain", #uncertain),
      ("uncertainLastUsableValue", #uncertainLastUsableValue),
      ("uncertainSensorNotAccurate", #uncertainSensorNotAccurate),
      ("uncertainEUExceeded", #uncertainEUExceeded),
      ("uncertainSubNormal", #uncertainSubNormal),
      ("good", #good),
      ("goodLocalOverride", #goodLocalOverride)
    ]

limitBitsContent :: Content LimitBits
limitBitsContent =
  enumContent
    [ ("none", #none),
      ("low", #low),
      ("high", #high),
      ("constant", #constant)
    ]

serverStateContent :: Content ServerState
serverStateContent =
  enumContent
    [ ("running", #running),
      ("failed", #failed),
      ("noConfig", #noConfig),
      ("suspended", #suspended),
      ("test", #test),
      ("commFault", #commFault)
    ]

-- |
-- A sequence of UNICODE characters.
stringContent :: Content Text
stringContent = textContent

-- |
-- A binary logic value (true or false).
booleanContent :: Content Bool
booleanContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- An IEEE single-precision 32-bit floating point value.
floatContent :: Content Float
floatContent = attoparsedContent XmlSchemaValuesAttoparsec.float

-- |
-- An IEEE double-precision 64-bit floating point value.
doubleContent :: Content Double
doubleContent = attoparsedContent XmlSchemaValuesAttoparsec.double

-- |
-- A fixed-point decimal value with arbitrary precision.
-- Application development environments impose practical limitations on the precision supported by this type. XML-DA compliant applications must support at least the range supported by the VT_CY type.
decimalContent :: Content Scientific
decimalContent = attoparsedContent XmlSchemaValuesAttoparsec.decimal

-- |
-- A 64-bit signed integer value.
longContent :: Content Int64
longContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- A 32-bit signed integer value.
intContent :: Content Int32
intContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- A 16-bit signed integer value.
shortContent :: Content Int16
shortContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- An 8-bit signed integer value.
-- Note this differs from the definition of ‘byte’ used in most programming laguages.
byteContent :: Content Int8
byteContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- A 64-bit unsigned integer value.
unsignedLongContent :: Content Word64
unsignedLongContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- A 32-bit unsigned integer value.
unsignedIntContent :: Content Word32
unsignedIntContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- A 16-bit unsigned integer value.
unsignedShortContent :: Content Word16
unsignedShortContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- An 8-bit unsigned integer value.
unsignedByteContent :: Content Word8
unsignedByteContent = attoparsedContent $ Atto.skipSpace *> AttoparsecData.lenientParser

-- |
-- A sequence of 8-bit values represented in XML with Base-64 Encoding.
base64BinaryContent :: Content ByteString
base64BinaryContent = refinedContent $ Base64.decodeBase64Untyped . TextEncoding.encodeUtf8

-- |
-- A local time with an optional time zone.
-- It is a specific instant only if the zone is present.
dateTimeContent :: Content DateTime
dateTimeContent = attoparsedContent XmlSchemaValuesAttoparsec.dateTime

-- |
-- An instant of time that recurs every day.
timeContent :: Content Time
timeContent = attoparsedContent XmlSchemaValuesAttoparsec.time

-- |
-- A Gregorian calendar date.
dateContent :: Content Date
dateContent = attoparsedContent XmlSchemaValuesAttoparsec.date

-- |
-- A duration of time as specified by Gregorian year, month, day, hour, minute, and second components.
durationContent :: Content Duration
durationContent = attoparsedContent XmlSchemaValuesAttoparsec.duration

-- |
-- An XML qualified name comprising of a name and a namespace.
-- The name must be a valid XML element name and the namespace must be a valid URI.
-- QNames are equal only if the name and the namespace are equal.
--
-- Disregards the default namespace and the declarations on the very element, which the content belongs to.
-- See 'scopedQNameContent' for the parser that does not.
adaptedQNameContent :: Content QName
adaptedQNameContent =
  qNameContent <&> \(ns, name) -> case ns of
    Just ns -> NamespacedQName ns name
    Nothing -> UnnamespacedQName name

-- * Attributes

isNil :: ByName Content Bool
isNil =
  byName (Just Ns.xsi) "nil" booleanContent <|> pure False

xsiType :: ByName Content QName
xsiType =
  byName (Just Ns.xsi) "type" adaptedQNameContent

-- * Value parsers

-- |
-- Parse array of any type by passing in a parser for elements
-- in the context of a QName of the element type.
arrayOfAnyType :: (QName -> ByName Element element) -> ByName Element (Vector (Maybe element))
arrayOfAnyType elementParser =
  VectorUtil.many $
    byName (Just Ns.opc) "anyType" $
      join $
        attributesByName $ do
          _isNil <- isNil
          if _isNil
            then return (return Nothing)
            else do
              _type <- xsiType
              return $ childrenByName $ fmap Just $ elementParser _type

-- * Parsers without a scope

-- $
-- For parsing the elements on their own.
-- They do not see a default namespace declared on an ancestor, only one declared on the very element.
-- Prefixes declared on the ancestors are resolved, with one exception:
-- when a value element itself redeclares the prefix of its @xsi:type@,
-- or declares the default namespace, which an unprefixed @xsi:type@ belongs to,
-- prefixes from the ancestors are not available in its content, so the value may end up non-standard.

-- |
-- Provide a parser with a scope of nothing but the declarations on the element itself.
inOwnScope :: (NamespaceScope -> Element a) -> Element a
inOwnScope _parser =
  extendedNamespaceScope emptyNamespaceScope >>= _parser

opcResponse :: Text -> Element a -> Element (Either SoapFault a)
opcResponse _opcElementName _opcElementParser =
  scopedOpcResponse _opcElementName (const _opcElementParser)

subscribeReplyItemList :: Element SubscribeReplyItemList
subscribeReplyItemList =
  inOwnScope scopedSubscribeReplyItemList

subscribeItemValue :: Element SubscribeItemValue
subscribeItemValue =
  inOwnScope scopedSubscribeItemValue

opcError :: Element OpcError
opcError =
  inOwnScope scopedOpcError

itemValue :: Element ItemValue
itemValue =
  inOwnScope scopedItemValue

value :: Element Value
value =
  inOwnScope scopedValue

replyItemList :: Element ReplyItemList
replyItemList =
  inOwnScope scopedReplyItemList

subscribePolledRefreshReplyItemList :: Element SubscribePolledRefreshReplyItemList
subscribePolledRefreshReplyItemList =
  inOwnScope scopedSubscribePolledRefreshReplyItemList

browseElement :: Element BrowseElement
browseElement =
  inOwnScope scopedBrowseElement

itemProperty :: Element ItemProperty
itemProperty =
  inOwnScope scopedItemProperty

propertyReplyList :: Element PropertyReplyList
propertyReplyList =
  inOwnScope scopedPropertyReplyList

-- * Namespace scope

-- |
-- Namespace declarations, which are in scope at some element:
-- URIs by prefix, with 'Nothing' standing for the default namespace.
--
-- A workaround for \"xml-parser\" resolving the prefixes in contents and attributes of an element
-- without regard for the declarations on that very element and for the default namespace.
-- Since it does not expose the declarations either,
-- we have to collect them on the way from the root.
newtype NamespaceScope
  = NamespaceScope (Map (Maybe Text) Text)

-- |
-- Scope outside of the root element.
-- It only has the \"xml\" prefix, which is bound without a declaration.
emptyNamespaceScope :: NamespaceScope
emptyNamespaceScope =
  NamespaceScope (Map.singleton (Just "xml") Ns.xml)

-- |
-- Extend the scope of the parent element with the declarations on the current one.
extendedNamespaceScope :: NamespaceScope -> Element NamespaceScope
extendedNamespaceScope (NamespaceScope outer) = do
  Xml.Element _ _attributes _ <- astElement
  return $ NamespaceScope $ Map.fromList (mapMaybe declaration (Map.toList _attributes)) <> outer
  where
    declaration (Xml.Name _localName _namespace _, _uri)
      | isJust _namespace = Nothing
      | _localName == "xmlns" = Just (Nothing, _uri)
      | otherwise = (\_prefix -> (Just _prefix, _uri)) <$> Text.stripPrefix "xmlns:" _localName

-- |
-- Innermost declaration of the default namespace as is.
-- I.e., it is an empty string if the default namespace is undeclared with @xmlns=""@.
declaredDefaultNamespace :: NamespaceScope -> Maybe Text
declaredDefaultNamespace (NamespaceScope declarations) =
  Map.lookup Nothing declarations

-- |
-- Resolve a textual QName according to the rules of XML Schema:
-- a name without a prefix belongs to the default namespace, if there is one.
--
-- Characters of the name are not validated besides them not being spaces
-- (except U+1680, which XML allows in names).
resolvedQName :: NamespaceScope -> Text -> Either Text QName
resolvedQName (NamespaceScope declarations) input =
  case Atto.parseOnly (Atto.skipSpace *> qName <* Atto.skipSpace <* Atto.endOfInput) input of
    Right (Nothing, name) ->
      Right $ case Map.lookup Nothing declarations of
        Just uri | not (Text.null uri) -> NamespacedQName uri name
        _ -> UnnamespacedQName name
    Right (Just prefix, name) ->
      case Map.lookup (Just prefix) declarations of
        Just uri -> Right $ NamespacedQName uri name
        Nothing -> Left $ "Namespace not found: " <> prefix
    Left _ -> Left $ "Not a QName: " <> showText input
  where
    qName = (,) <$> optional (ncName <* Atto.char ':') <*> ncName
    ncName = Atto.takeWhile1 isNameChar
    -- Accepts everything that \"xml-parser\" does and more.
    -- U+1680 is the only character, which both satisfies 'isSpace' and is allowed in XML names.
    isNameChar x = x /= ':' && (not (isSpace x) || x == '\x1680')

-- |
-- An XML qualified name comprising of a name and a namespace.
-- QNames are equal only if the name and the namespace are equal.
--
-- Interprets content, such as the value of an attribute, in the provided scope.
-- The scope must be that of the element, which the content belongs to:
-- see 'extendedNamespaceScope'.
--
-- Prefixes missing in the scope are left to \"xml-parser\", which knows those declared on the ancestors.
-- That only matters when the scope does not start at the root: see 'inOwnScope'.
scopedQNameContent :: NamespaceScope -> Content QName
scopedQNameContent _scope =
  refinedContent (resolvedQName _scope) <|> adaptedQNameContent

-- |
-- Element with QName as its content, given the scope of its parent.
-- Declarations on the element itself are taken into account.
qNameElement :: NamespaceScope -> Element QName
qNameElement _scope = do
  _scope <- extendedNamespaceScope _scope
  _nodes <- childNodes
  -- When the whole text is malformed we settle for the part of it
  -- preceding any other node: <Value>env:Sender<!-- comment --> text</Value>.
  case (resolvedQName _scope (nodesQNameText _nodes), resolvedQName _scope (nodesCharacterData (take 1 _nodes))) of
    (Right qName, _) -> return qName
    (_, Right qName) -> return qName
    (Left err, _) -> fail $ Text.unpack err

-- * Helpers

childNodes :: Element [Xml.Node]
childNodes = do
  Xml.Element _ _ _nodes <- astElement
  return _nodes

-- |
-- Element with nothing but text as its content.
--
-- In contrast to @'children' . 'contentNode'@
-- the text is not cut off at comments and processing instructions.
-- Otherwise it is the same: the text extends up to the first child element,
-- and it is an error, if there is an element in place of the text.
contentElement :: Content a -> Element a
contentElement _content = do
  Xml.Element _name _attributes _nodes <- astElement
  if all isData _nodes
    then _parser
    else
      either (fail . Text.unpack) return $
        parseElementAst _parser (Xml.Element _name _attributes (joinedText (filter isData _nodes)))
  where
    _parser = children $ contentNode _content
    isData = \case
      Xml.NodeComment _ -> False
      Xml.NodeInstruction _ -> False
      _ -> True
    joinedText _nodes = case span isText _nodes of
      ([], _) -> _nodes
      (_textNodes, _otherNodes) -> Xml.NodeContent (nodesCharacterData _textNodes) : _otherNodes
    isText = \case
      Xml.NodeContent _ -> True
      _ -> False

-- |
-- Same as 'contentElement', but when the whole text is malformed
-- it settles for the part preceding any other node, parsing it with the second parser:
-- @\<Value>QUJD\<!-- comment -->!\</Value>@.
--
-- That is how all the text used to be parsed.
-- The second parser must only accept what used to be accepted,
-- otherwise an error would turn into a wrong value.
contentElementOrFirstText :: Content a -> Content a -> Element a
contentElementOrFirstText _content _firstTextContent = do
  _element <- astElement
  either (const (children (contentNode _firstTextContent))) return $
    parseElementAst (contentElement _content) _element

-- |
-- Concatenated text of the immediate children of an element.
-- In contrast to @'children' ('contentNode' 'textContent')@
-- it is not affected by comments and processing instructions and never fails.
characterData :: Element Text
characterData =
  nodesCharacterData <$> childNodes

-- |
-- Text of an element, which is expected to have a QName as its content.
-- There must be no child elements in it, so we ignore them along with everything that follows.
nodesQNameText :: [Xml.Node] -> Text
nodesQNameText =
  nodesCharacterData . takeWhile (\case Xml.NodeElement _ -> False; _ -> True)

nodesCharacterData :: [Xml.Node] -> Text
nodesCharacterData _nodes =
  Text.concat [_text | Xml.NodeContent _text <- _nodes]

-- |
-- Look up an element of the OPC namespace, given the namespace scope of its parent.
-- The parser of the element is provided with the scope of the element itself.
byOpcName :: NamespaceScope -> Text -> (NamespaceScope -> Element a) -> ByName Element a
byOpcName _parentScope _name _parser =
  byName (Just Ns.opc) _name $ extendedNamespaceScope _parentScope >>= _parser

-- |
-- A workaround for the fact that OPC uses a non-standard URI for the SOAP ENV
-- namespace.
bySoapEnvName :: Text -> parser a -> ByName parser a
bySoapEnvName _name _parser =
  byName (Just Ns.soapEnv2) _name _parser
    <|> byName (Just Ns.soapEnv) _name _parser

elementNameIsOneOf :: [(Maybe Text, Text)] -> Element ()
elementNameIsOneOf _names =
  elementName $ \_actualNs _actualName ->
    if elem (_actualNs, _actualName) _names
      then Right ()
      else
        Left $
          fromString $
            "Unexpected element name: " <> show (_actualNs, _actualName) <> ". "
              <> "Expecting one of the following: "
              <> show _names
              <> "."
