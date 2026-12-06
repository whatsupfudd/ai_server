{-# LANGUAGE ScopedTypeVariables #-}
module Service.Http
  ( newProviderManager, trySync, noRedirects
  , HttpFailure(..), HttpReply(..), postJson, boundedRead
  ) where

import qualified Control.Exception as E
import qualified Data.Aeson as Ae
import qualified Data.ByteString as Bs
import qualified Network.HTTP.Client as Hc
import qualified Network.HTTP.Client.TLS as Hct
import Network.HTTP.Types (Header, statusCode)
import System.Timeout (timeout)

-- Never retry a commercial POST automatically on a stale connection.
newProviderManager :: IO Hc.Manager
newProviderManager = Hc.newManager Hct.tlsManagerSettings {
    Hc.managerRetryableException = const False
  }

-- Preserve thread cancellation; never render the caught exception into logs.
trySync :: IO a -> IO (Either E.SomeException a)
trySync = E.tryJust $ \err ->
  case E.fromException err :: Maybe E.SomeAsyncException of
    Just _ -> Nothing
    Nothing -> Just err

noRedirects :: Hc.Request -> Hc.Request
noRedirects rq = rq { Hc.redirectCount = 0 }

data HttpFailure = InvalidEndpointHF | TransportUncertainHF | ResponseTooLargeHF
  deriving (Eq, Show)

-- Body deliberately has no Show instance. Decode at the adapter boundary.
data HttpReply = HttpReply {
    code :: Int
  , body :: Bs.ByteString
  } deriving (Eq)

-- A failure after HTTP submission is ambiguous, even for a read timeout.
-- Non-2xx responses remain available to the adapter, not the logger.
postJson :: Hc.Manager -> String -> [Header] -> Int -> Int -> Ae.Value
  -> IO (Either HttpFailure HttpReply)
postJson manager endpoint headers timeoutUs maxBytes payload = do
  parsed <- E.try (Hc.parseRequest endpoint) :: IO (Either Hc.HttpException Hc.Request)
  case parsed of
    Left _ -> pure (Left InvalidEndpointHF)
    Right base
      | not (Hc.secure base) || timeoutUs <= 0 || maxBytes <= 0 ->
          pure (Left InvalidEndpointHF)
      | otherwise -> do
          let rq = noRedirects $ base {
                  Hc.method = "POST"
                , Hc.requestHeaders = headers <> [("Content-Type", "application/json")]
                , Hc.requestBody = Hc.RequestBodyLBS (Ae.encode payload)
                , Hc.responseTimeout = Hc.responseTimeoutMicro timeoutUs
                , Hc.checkResponse = \_ _ -> pure ()
                }
          rez <- E.try $ timeout timeoutUs $ Hc.withResponse rq manager $ \resp -> do
            raw <- boundedRead maxBytes (Hc.brRead (Hc.responseBody resp))
            pure (HttpReply (statusCode (Hc.responseStatus resp)) <$> raw)
          pure $ case rez of
            Left (_ :: Hc.HttpException) -> Left TransportUncertainHF
            Right Nothing -> Left TransportUncertainHF
            Right (Just Nothing) -> Left ResponseTooLargeHF
            Right (Just (Just reply)) -> Right reply

-- Injectable reader permits offline tests, including exact limit and overflow.
boundedRead :: Int -> IO Bs.ByteString -> IO (Maybe Bs.ByteString)
boundedRead limit reader
  | limit < 0 = pure Nothing
  | otherwise = go limit []
  where
  go remaining acc = do
    chunk <- reader
    if Bs.null chunk then pure (Just (Bs.concat (reverse acc)))
    else if Bs.length chunk > remaining then pure Nothing
    else go (remaining - Bs.length chunk) (chunk : acc)
