-- |
-- Tests of the SOAP 1.2 HTTP binding against an in-process stub server on
-- 127.0.0.1. No traffic leaves the host.
--
-- Every test reports what it observed.
module OpcXmlDaClient.TestSuites.HttpBinding (tests) where

import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Vector as Vector
import qualified Network.HTTP.Client as Hc
import qualified Network.HTTP.Types as Http
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified OpcXmlDaClient as Opc
import OpcXmlDaClient.Base.Prelude hiding (Read, read)
import Test.Tasty
import Test.Tasty.HUnit
import qualified Text.XML as Xml

tests :: [TestTree]
tests =
  fmap (localOption (mkTimeout 30000000)) $
    requestTests

-- * Request

requestTests :: [TestTree]
requestTests =
  [ contentTypeTest "GetStatus" getStatus,
    contentTypeTest "Read" read,
    contentTypeTest "Write" write,
    contentTypeTest "Subscribe" subscribe,
    contentTypeTest "SubscriptionPolledRefresh" subscriptionPolledRefresh,
    contentTypeTest "SubscriptionCancel" subscriptionCancel,
    contentTypeTest "Browse" browse,
    contentTypeTest "GetProperties" getProperties,
    testCaseInfo "no SOAPAction header is sent" $ do
      request <- recordRequest getStatus
      lookup "SOAPAction" (recordedHeaders request) @?= Nothing
      return $ "Headers: " <> show (recordedHeaders request),
    testCaseInfo "the request envelope is in the SOAP 1.2 namespace" $ do
      request <- recordRequest getStatus
      document <- either (assertFailure . show) return $ Xml.parseLBS def $ recordedBody request
      let root = Xml.documentRoot document
      Xml.elementName root @?= soapName "Envelope"
      [Xml.elementName child | Xml.NodeElement child <- Xml.elementNodes root]
        @?= [soapName "Header", soapName "Body"]
      return $ "Root: " <> show (Xml.elementName root)
  ]
  where
    soapName localName =
      Xml.Name localName (Just "http://www.w3.org/2003/05/soap-envelope") (Just "ns1")
    contentTypeTest operation call =
      testCaseInfo (operation <> " is posted as application/soap+xml in utf-8 with its action") $ do
        request <- recordRequest call
        recordedMethod request @?= "POST"
        contentType <- requireContentType request
        let (mediaType, parameters) = parseContentType contentType
            context name = name <> " of Content-Type: " <> Text.unpack contentType
        assertEqual (context "media type") "application/soap+xml" mediaType
        assertEqual
          (context "charset parameter")
          (Just "utf-8")
          (fmap (Text.toLower . unquote) (lookup "charset" parameters))
        -- A URI is not a token, so the value must be a quoted-string.
        assertEqual
          (context "action parameter")
          (Just ("\"http://opcfoundation.org/webservices/XMLDA/1.0/" <> Text.pack operation <> "\""))
          (lookup "action" parameters)
        return $ "Content-Type: " <> Text.unpack contentType

-- * Operations

-- | An operation with a fixed input, with the response type erased.
type Call = Hc.Manager -> Opc.RequestTimeout -> Opc.Uri -> IO (Either Opc.Error String)

call_ :: Show o => Opc.Op i o -> i -> Call
call_ op input manager requestTimeout uri =
  fmap (fmap show) (op manager requestTimeout uri input)

getStatus, read, write, subscribe, subscriptionPolledRefresh, subscriptionCancel, browse, getProperties :: Call
getStatus = call_ Opc.getStatus (Opc.GetStatus Nothing Nothing)
read = call_ Opc.read (Opc.Read Nothing Nothing)
write = call_ Opc.write (Opc.Write Nothing Nothing False)
subscribe = call_ Opc.subscribe (Opc.Subscribe Nothing Nothing False Nothing)
subscriptionPolledRefresh =
  call_ Opc.subscriptionPolledRefresh $
    Opc.SubscriptionPolledRefresh Nothing Vector.empty Nothing 0 False
subscriptionCancel = call_ Opc.subscriptionCancel (Opc.SubscriptionCancel Nothing Nothing)
browse =
  call_ Opc.browse $
    Opc.Browse Vector.empty Nothing Nothing Nothing Nothing Nothing 10 Opc.AllBrowseFilter Nothing Nothing True True True
getProperties =
  call_ Opc.getProperties $
    Opc.GetProperties Vector.empty Vector.empty Nothing Nothing Nothing False False False

-- * Stub server

data Recorded = Recorded
  { recordedMethod :: Http.Method,
    recordedPath :: ByteString,
    recordedHeaders :: [Http.Header],
    recordedBody :: LazyByteString.ByteString
  }
  deriving (Show)

-- |
-- Run one operation against a local server answering as scripted.
-- Returns the result and the requests in the order of arrival.
exchange :: (Recorded -> Wai.Response) -> Call -> IO (Either Opc.Error String, [Recorded])
exchange script call = do
  recordedRef <- newIORef []
  let application request respond = do
        body <- Wai.strictRequestBody request
        let recorded = Recorded (Wai.requestMethod request) (Wai.rawPathInfo request) (Wai.requestHeaders request) body
        atomicModifyIORef' recordedRef (\requests -> (recorded : requests, ()))
        respond (script recorded)
  manager <- newManager
  result <-
    Warp.testWithApplication (return application) $ \port ->
      call manager (timeout' 10000) (localUri port)
  requests <- readIORef recordedRef
  return (result, reverse requests)

recordRequest :: Call -> IO Recorded
recordRequest call = do
  (_, requests) <- exchange (\_ -> reply Http.status200 soap12ContentType (soap12Fault "" "env:Receiver")) call
  case requests of
    [request] -> return request
    _ -> assertFailure $ "Expected one request, got: " <> show requests

-- | Ignores proxy environment variables, so that requests stay on the host.
newManager :: IO Hc.Manager
newManager = Hc.newManager (Hc.managerSetProxy Hc.noProxy Hc.defaultManagerSettings)

localUri :: Warp.Port -> Opc.Uri
localUri port =
  fromJust . Opc.textUri . Text.pack $
    "http://127.0.0.1:" <> show port <> "/XMLDA"

timeout' :: Int -> Opc.RequestTimeout
timeout' = fromJust . Opc.millisecondsRequestTimeout

reply :: Http.Status -> ByteString -> LazyByteString.ByteString -> Wai.Response
reply status contentType = replyMaybe status (Just contentType)

replyMaybe :: Http.Status -> Maybe ByteString -> LazyByteString.ByteString -> Wai.Response
replyMaybe status contentType =
  Wai.responseLBS status [("Content-Type", value) | Just value <- [contentType]]

-- * Content-Type

requireContentType :: Recorded -> IO Text
requireContentType request =
  case lookup "Content-Type" (recordedHeaders request) of
    Just value -> return $ TextEncoding.decodeUtf8 value
    Nothing -> assertFailure $ "No Content-Type in: " <> show (recordedHeaders request)

-- |
-- Media type and parameters, with names in lower case and values as sent.
-- Sufficient as long as no value contains a semicolon.
parseContentType :: Text -> (Text, [(Text, Text)])
parseContentType input =
  case fmap Text.strip (Text.splitOn ";" input) of
    mediaType : parameters -> (Text.toLower mediaType, fmap parameter parameters)
    [] -> ("", [])
  where
    parameter text =
      let (name, value) = Text.breakOn "=" text
       in (Text.toLower (Text.strip name), Text.strip (Text.drop 1 value))

-- | The value of a parameter, which may be a token or a quoted-string.
unquote :: Text -> Text
unquote = Text.dropAround (== '"')

-- * Response bodies

soap12ContentType :: ByteString
soap12ContentType = "application/soap+xml; charset=utf-8"

soap12Fault :: LazyByteString.ByteString -> LazyByteString.ByteString -> LazyByteString.ByteString
soap12Fault header code =
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>\
  \<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\">"
    <> header
    <> "<env:Body><env:Fault><env:Code><env:Value>"
    <> code
    <> "</env:Value></env:Code>\
       \<env:Reason><env:Text xml:lang=\"en\">Scripted fault</env:Text></env:Reason>\
       \</env:Fault></env:Body></env:Envelope>"
