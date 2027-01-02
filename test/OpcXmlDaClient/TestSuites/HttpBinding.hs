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
    requestTests <> faultTests <> statusTests <> redirectTests <> failureTests <> errorTests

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

-- * Faults

faultTests :: [TestTree]
faultTests =
  [ faultTest
      "500 with a SOAP 1.2 Receiver fault is a SoapError"
      Http.status500
      soap12ContentType
      (soap12Fault "" "env:Receiver")
      (Opc.StdSoapFaultCode #receiver),
    faultTest
      "400 with a SOAP 1.2 Sender fault is a SoapError"
      Http.status400
      soap12ContentType
      (soap12Fault "" "env:Sender")
      (Opc.StdSoapFaultCode #sender),
    faultTest
      "500 with a SOAP 1.2 VersionMismatch fault and an Upgrade header is a SoapError"
      Http.status500
      soap12ContentType
      (soap12Fault soap12UpgradeHeader "env:VersionMismatch")
      (Opc.StdSoapFaultCode #versionMismatch),
    faultTest
      "500 with a SOAP 1.1 VersionMismatch fault is a SoapError"
      Http.status500
      "text/xml; charset=utf-8"
      soap11VersionMismatch
      (Opc.StdSoapFaultCode #versionMismatch)
  ]
  where
    faultTest name status contentType body expectedCode =
      testCaseInfo name $ do
        (result, _) <- exchange (\_ -> reply status contentType body) getStatus
        case result of
          Left (Opc.SoapError fault) -> do
            #code fault @?= expectedCode
            #reason fault @?= faultReason
            return $ showResult result
          _ -> assertFailure $ "Expected a SoapError, got: " <> showResult result

-- * Status codes and response media type

statusTests :: [TestTree]
statusTests =
  concat
    [ do
        -- The 3xx responses have no Location header, so they are not followed.
        status <-
          [ Http.status300,
            Http.status302,
            Http.mkStatus 399 "Unassigned",
            Http.status401,
            Http.status405,
            Http.status415,
            Http.status500,
            Http.status503
            ]
        (bodyName, contentType, body) <- [("an empty body", Nothing, ""), ("an HTML body", Just htmlContentType, htmlPage)]
        let code = show (Http.statusCode status)
        return $
          testCaseInfo (code <> " with " <> bodyName <> " is an HttpStatusError") $ do
            result <- fst <$> exchange (\_ -> replyMaybe status contentType body) getStatus
            reference <- fst <$> exchange (\_ -> replyMaybe Http.status200 contentType body) getStatus
            case (result, reference) of
              (Left err@(Opc.HttpStatusError actualCode message parsingError), Left (Opc.ParsingError referenceError)) -> do
                actualCode @?= Http.statusCode status
                message @?= TextEncoding.decodeLatin1 (Http.statusMessage status)
                parsingError @?= referenceError
                assertBool
                  ("The shown error does not mention status " <> code <> ": " <> show err)
                  (code `isInfixOf` show err)
              _ ->
                assertFailure $
                  "Expected an HttpStatusError and, for status 200, a ParsingError, got: "
                    <> showResult result
                    <> " and "
                    <> showResult reference
            return $ showResult result,
      do
        status <- [Http.status202, Http.status204, Http.mkStatus 299 "Unassigned"]
        let code = show (Http.statusCode status)
        return $
          testCaseInfo (code <> " with an empty body is a ParsingError") $ do
            (result, _) <- exchange (\_ -> replyMaybe status Nothing "") getStatus
            case result of
              Left (Opc.ParsingError _) -> return $ showResult result
              _ -> assertFailure $ "Expected a ParsingError, got: " <> showResult result,
      [ -- Documents current behaviour; see: a parsable envelope takes precedence
        -- over the status, and rejecting it would make the client stricter.
        testCaseInfo "500 with a non-fault GetStatusResponse is returned as success" $ do
          (result, _) <- exchange (\_ -> reply Http.status500 soap12ContentType getStatusBody) getStatus
          assertBool (showResult result) (isRight result)
          return $ showResult result,
        -- Documents current behaviour; see: the response Content-Type is not
        -- checked, so servers which mislabel envelopes keep working.
        testCaseInfo "200 with a SOAP body labelled text/html is returned as success" $ do
          (result, _) <- exchange (\_ -> reply Http.status200 htmlContentType getStatusBody) getStatus
          assertBool (showResult result) (isRight result)
          return $ showResult result
      ]
    ]

-- * Redirects

redirectTests :: [TestTree]
redirectTests =
  [ -- Documents current behaviour; see: redirects are left to http-client,
    -- which re-sends the POST without asking for confirmation.
    testCaseInfo "307 re-sends the POST with the same body to the new location" $ do
      (result, requests) <- exchange (redirecting Http.status307) getStatus
      case requests of
        [first', second'] -> do
          fmap recordedPath requests @?= [endpointPath, movedPath]
          fmap recordedMethod requests @?= ["POST", "POST"]
          recordedBody second' @?= recordedBody first'
          lookup "Content-Type" (recordedHeaders second') @?= lookup "Content-Type" (recordedHeaders first')
        _ -> assertFailure $ "Requests: " <> show requests
      assertBool (showResult result) (isRight result)
      return $ describe requests result,
    -- Documents current behaviour; see: redirects are left to http-client,
    -- which turns the POST into a GET, so the operation is not delivered.
    testCaseInfo "302 with a Location turns the POST into a GET without a body" $ do
      (result, requests) <- exchange (redirecting Http.status302) getStatus
      fmap recordedPath requests @?= [endpointPath, movedPath]
      fmap recordedMethod requests @?= ["POST", "GET"]
      fmap recordedBody (drop 1 requests) @?= [""]
      fmap (lookup "Content-Type" . recordedHeaders) (drop 1 requests) @?= [Nothing]
      case result of
        Left (Opc.ParsingError _) -> return $ describe requests result
        _ -> assertFailure $ "Expected a ParsingError, got: " <> showResult result
  ]
  where
    -- The new location serves the operation on POST and a web page otherwise.
    redirecting status request
      | recordedPath request == endpointPath =
        Wai.responseLBS status [("Location", movedPath)] ""
      | recordedMethod request == "POST" = reply Http.status200 soap12ContentType getStatusBody
      | otherwise = reply Http.status200 htmlContentType htmlPage
    describe requests result =
      "Requests: " <> show [(recordedMethod r, recordedPath r) | r <- requests]
        <> ". Result: "
        <> showResult result

-- * Failures outside the response

failureTests :: [TestTree]
failureTests =
  [ testCaseInfo "a refused connection is an HttpError" $ do
      -- The port is free again once the server is shut down.
      port <- Warp.testWithApplication (return (\_ respond -> respond (replyMaybe Http.status200 Nothing ""))) return
      manager <- newManager
      result <- getStatus manager (timeout' 10000) (localUri port)
      case result of
        Left (Opc.HttpError _) -> return $ showResult result
        _ -> assertFailure $ "Expected an HttpError, got: " <> showResult result,
    testCaseInfo "a redirect to a URI without a host is a Left, not an exception" $ do
      outcome <-
        try $
          exchange (\_ -> Wai.responseLBS Http.status307 [("Location", "http:///nohost")] "") getStatus
      case outcome of
        Left (exc :: SomeException) -> assertFailure $ "The call threw: " <> show exc
        Right (result, _) -> do
          assertBool (showResult result) (isLeft result)
          return $ showResult result
  ]

-- * Error values

errorTests :: [TestTree]
errorTests =
  [ testCase "HttpStatusError values with equal fields are equal" $
      assertBool "Not equal" (statusError == Opc.HttpStatusError 503 "Service Unavailable" "Missing root element"),
    testCase "HttpStatusError differs from errors with any other field or constructor" $
      for_
        [ Opc.HttpStatusError 500 "Service Unavailable" "Missing root element",
          Opc.HttpStatusError 503 "Unavailable" "Missing root element",
          Opc.HttpStatusError 503 "Service Unavailable" "Another failure",
          Opc.ParsingError "Missing root element"
        ]
        $ \other -> assertBool ("Equal to: " <> show other) (statusError /= other)
  ]
  where
    statusError = Opc.HttpStatusError 503 "Service Unavailable" "Missing root element"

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

showResult :: Either Opc.Error String -> String
showResult = either (\err -> "Left: " <> show err) ("Right: " <>)

-- * Stub server

data Recorded = Recorded
  { recordedMethod :: Http.Method,
    recordedPath :: ByteString,
    recordedHeaders :: [Http.Header],
    recordedBody :: LazyByteString.ByteString
  }
  deriving (Show)

endpointPath, movedPath :: ByteString
endpointPath = "/XMLDA"
movedPath = "/moved"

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

soap12ContentType, htmlContentType :: ByteString
soap12ContentType = "application/soap+xml; charset=utf-8"
htmlContentType = "text/html; charset=utf-8"

-- | Free of digits, so that quoting it cannot put a status code into an error message.
htmlPage :: LazyByteString.ByteString
htmlPage = "<!DOCTYPE html><html><head><title>Unavailable</title></head><body><p>Unavailable<br></p></body></html>"

getStatusBody :: LazyByteString.ByteString
getStatusBody =
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>\
  \<env:Envelope xmlns:env=\"http://www.w3.org/2003/05/soap-envelope\">\
  \<env:Body>\
  \<GetStatusResponse xmlns=\"http://opcfoundation.org/webservices/XMLDA/1.0/\">\
  \<GetStatusResult RcvTime=\"2021-01-01T00:00:00Z\" ReplyTime=\"2021-01-01T00:00:00Z\" ServerState=\"running\"/>\
  \<Status StartTime=\"2021-01-01T00:00:00Z\"/>\
  \</GetStatusResponse>\
  \</env:Body>\
  \</env:Envelope>"

faultReason :: Text
faultReason = "Scripted fault"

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

-- | After SOAP 1.2 Part 1, 5.4.7.
soap12UpgradeHeader :: LazyByteString.ByteString
soap12UpgradeHeader =
  "<env:Header><env:Upgrade>\
  \<env:SupportedEnvelope qname=\"ns1:Envelope\" xmlns:ns1=\"http://www.w3.org/2003/05/soap-envelope\"/>\
  \</env:Upgrade></env:Header>"

-- | After SOAP 1.2 Part 1, Appendix A: the answer of a SOAP 1.1 node.
soap11VersionMismatch :: LazyByteString.ByteString
soap11VersionMismatch =
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>\
  \<env:Envelope xmlns:env=\"http://schemas.xmlsoap.org/soap/envelope/\">\
  \<env:Header><V:Upgrade xmlns:V=\"http://www.w3.org/2003/05/soap-envelope\">\
  \<V:SupportedEnvelope qname=\"ns1:Envelope\" xmlns:ns1=\"http://www.w3.org/2003/05/soap-envelope\"/>\
  \</V:Upgrade></env:Header>\
  \<env:Body><env:Fault>\
  \<faultcode>env:VersionMismatch</faultcode>\
  \<faultstring>Scripted fault</faultstring>\
  \</env:Fault></env:Body></env:Envelope>"
