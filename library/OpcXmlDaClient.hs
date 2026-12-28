module OpcXmlDaClient
  ( -- * Operations
    Op,
    getStatus,
    read,
    write,
    subscribe,
    subscriptionPolledRefresh,
    subscriptionCancel,
    browse,
    getProperties,

    -- ** Operation parameter types
    Uri,
    textUri,
    RequestTimeout,
    millisecondsRequestTimeout,

    -- ** Operation errors
    Error (..),

    -- * Value types
    module OpcXmlDaClient.Protocol.Types,
    module OpcXmlDaClient.XmlSchemaValues.Types,
  )
where

import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Network.HTTP.Client as Hc
import qualified Network.HTTP.Types as Http
import OpcXmlDaClient.Base.Prelude hiding (Read, read)
import OpcXmlDaClient.Protocol.Types
import qualified OpcXmlDaClient.Protocol.XmlConstruction as XmlConstruction
import qualified OpcXmlDaClient.Protocol.XmlParsing as XmlParsing
import OpcXmlDaClient.XmlSchemaValues.Types
import qualified XmlParser

-- * Operations

-- |
-- Alias to an HTTP request operation in the scope of
-- HTTP connection manager, timeout for the operation, URI of the server.
--
-- All errors are explicit and are wrapped by the 'Error' type.
type Op i o = Hc.Manager -> RequestTimeout -> Uri -> i -> IO (Either Error o)

getStatus :: Op GetStatus GetStatusResponse
getStatus = encDecOp "GetStatus" XmlConstruction.getStatus XmlParsing.getStatusResponse

read :: Op Read ReadResponse
read = encDecOp "Read" XmlConstruction.read XmlParsing.readResponse

write :: Op Write WriteResponse
write = encDecOp "Write" XmlConstruction.write XmlParsing.writeResponse

subscribe :: Op Subscribe SubscribeResponse
subscribe = encDecOp "Subscribe" XmlConstruction.subscribe XmlParsing.subscribeResponse

subscriptionPolledRefresh :: Op SubscriptionPolledRefresh SubscriptionPolledRefreshResponse
subscriptionPolledRefresh = encDecOp "SubscriptionPolledRefresh" XmlConstruction.subscriptionPolledRefresh XmlParsing.subscriptionPolledRefreshResponse

subscriptionCancel :: Op SubscriptionCancel SubscriptionCancelResponse
subscriptionCancel = encDecOp "SubscriptionCancel" XmlConstruction.subscriptionCancel XmlParsing.subscriptionCancelResponse

browse :: Op Browse BrowseResponse
browse = encDecOp "Browse" XmlConstruction.browse XmlParsing.browseResponse

getProperties :: Op GetProperties GetPropertiesResponse
getProperties = encDecOp "GetProperties" XmlConstruction.getProperties XmlParsing.getPropertiesResponse

-- |
-- Execute an operation over the SOAP 1.2 HTTP binding.
-- The operation name is the last segment of its action URI,
-- as given by the @soapAction@ values of the OPC XML-DA 1.0 WSDL.
encDecOp :: ByteString -> (i -> ByteString) -> XmlParser.Element (Either SoapFault o) -> Op i o
encDecOp operation encode decode manager (RequestTimeout timeout) (Uri request) input = do
  let encodedInput = encode input
      -- SOAP 1.2 carries the action in a media type parameter (RFC 3902),
      -- not in the SOAPAction header of SOAP 1.1.
      contentType =
        "application/soap+xml; charset=utf-8; action=\"http://opcfoundation.org/webservices/XMLDA/1.0/"
          <> operation
          <> "\""
  request
    { Hc.method = "POST",
      Hc.requestHeaders =
        [ ("Content-Type", contentType)
        ],
      Hc.requestBody = Hc.RequestBodyBS encodedInput,
      Hc.responseTimeout = Hc.responseTimeoutMicro (timeout * 1000)
    }
    & \request -> do
      response <- try $ Hc.httpLbs request manager
      case response of
        Left exc
          | Just exc <- fromException @Hc.HttpException exc -> case exc of
            Hc.HttpExceptionRequest _ reason -> return $ Left $ HttpError reason
            Hc.InvalidUrlException uri reason -> error $ "Invalid URI: " <> uri <> ". " <> reason
          | Just exc <- fromException @IOException exc ->
            return $ Left $ IoError exc
          | otherwise -> throwIO exc
        Right response -> do
          return $ case XmlParser.parseLazyByteString decode (Hc.responseBody response) of
            Right res -> case res of
              Right res -> Right res
              Left err -> Left $ SoapError err
            -- The status is consulted only when there is no envelope to report:
            -- faults come with statuses like 400 and 500.
            Left err ->
              let status = Hc.responseStatus response
               in Left $
                    if Http.statusIsSuccessful status
                      then ParsingError err
                      else
                        HttpStatusError
                          (Http.statusCode status)
                          (TextEncoding.decodeLatin1 (Http.statusMessage status))
                          err

-- * Helper types

-- |
-- URI of the server.
newtype Uri = Uri Hc.Request

-- |
-- Construct a correct URI by validating a textual value.
textUri :: Text -> Maybe Uri
textUri = fmap Uri . Hc.parseRequest . Text.unpack

newtype RequestTimeout = RequestTimeout Int

-- |
-- RequestTimeout of 30 seconds.
instance Default RequestTimeout where
  def = RequestTimeout 30000

-- |
-- Construct a request timeout value,
-- ensuring that it's in the proper range.
millisecondsRequestTimeout :: Int -> Maybe RequestTimeout
millisecondsRequestTimeout x =
  if x >= 0
    then Just $ RequestTimeout x
    else Nothing

-- * Errors

-- |
-- Error during the execution of an operation.
data Error
  = -- | The HTTP exchange failed, as reported by http-client, e.g.:
    -- the connection failed, the request timed out or
    -- there were too many redirects.
    -- Some of these failures occur after responses have been received.
    -- Their status is not reported as 'HttpStatusError'.
    HttpError Hc.HttpExceptionContent
  | -- | An 'IOException' was thrown during the HTTP exchange.
    IoError IOException
  | -- | The response has a successful (2xx) status,
    -- but its body could not be parsed as the expected SOAP envelope.
    -- Carries the description of the parsing failure.
    ParsingError Text
  | -- | The response has a status other than 2xx
    -- and its body could not be parsed as the expected SOAP envelope,
    -- e.g., it is empty or an HTML error page.
    -- Carries the status code, the status message
    -- and the description of the parsing failure.
    HttpStatusError Int Text Text
  | -- | The server responded with a SOAP fault, whatever the HTTP status.
    SoapError SoapFault

instance Eq Error where
  (HttpError _) == (HttpError _) = False -- NOTE: HttpEcxceptionContent has not EQ instance
  (IoError a) == (IoError b) = a == b
  (ParsingError a) == (ParsingError b) = a == b
  (HttpStatusError a b c) == (HttpStatusError d e f) = a == d && b == e && c == f
  (SoapError a) == (SoapError b) = a == b
  (==) _ _ = False

instance Show Error where
  show = \case
    HttpError a -> showString "HTTP error: " $ show a
    IoError a -> showString "IO error: " $ show a
    ParsingError a -> showString "Parsing error: " $ Text.unpack a
    HttpStatusError code message parsingError ->
      "HTTP status error: " <> show code <> " " <> Text.unpack message <> ". "
        <> "Parsing error: "
        <> Text.unpack parsingError
    SoapError a ->
      "SOAP fault response with code: " <> show (#code a) <> ". "
        <> (if null (#subcodes a) then "" else "Subcodes: " <> show (toList (#subcodes a)) <> ". ")
        <> "Reason: "
        <> Text.unpack (#reason a)
