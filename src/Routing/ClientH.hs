{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveAnyClass #-}

module Routing.ClientH where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Control.Monad.Reader as Gm

import qualified Data.ByteString.Lazy as Lbs
import Data.Maybe (fromMaybe)
import Data.UUID (UUID)
import qualified Data.UUID as Uu
import Data.ByteString (ByteString)
import Data.Text (Text, unpack, pack)

import GHC.Generics (Generic)

import qualified Data.Aeson as Ae

import Servant.API.Generic
import Servant.API (JSON, PlainText, ReqBody, Get, Post, Delete, OctetStream, (:>), Capture, NoContent, Header, Raw, addHeader, Headers)
import Servant.Auth.Server (Auth, JWT, BasicAuth, AuthResult (..))
import Servant.Server.Generic (AsServerT, genericServerT)

import Api.Types (ClientInfo (..), AIServerApp, ApiError (..), AppEnv (..), fakeClientInfo, Html (..), SessionItems (..))
import qualified DB.Opers as DbB
import qualified Assets.Storage as DbA
import qualified Api.RequestTypes as Rq
import qualified Api.ResponseTypes as Rr
import qualified Routing.ClientR as Cr
import qualified Api.Session as Sess
import qualified Service.Opers as Ops
import qualified Service.StructuredOpenAI as SO
import qualified Service.Catalog as Catalog
import qualified Data.Text as T
import qualified Data.Map.Strict as M


-- Anonymous Handlers:
publicHandlers :: ToServant Cr.PublicRoutes (AsServerT AIServerApp)
publicHandlers = genericServerT $ Cr.PublicRoutes {
    loginPR = loginHandler
    , helpPR = helpHandler
    -- , homePage = homePageHandler
  }


loginHandler :: Rq.LoginForm -> AIServerApp Rr.LoginResult
loginHandler = Sess.loginUser


helpHandler :: Maybe Text -> AIServerApp Html
helpHandler mbFilter = do
  liftIO $ putStrLn $ "@[helpHandler] filter: " <> show mbFilter
  pure . Html $ "<html><head><title>HELP!</title></head><body>HELP</body></html>"


{- Old stuff:
getRequestHandler :: AuthResult ClientInfo -> String -> AIServerApp Rr.ReplyClientRequest
getRequestHandler authResult pageUrl = do
  authCtxt <- fromAuthResult authResult
  -- Getting here means the authResult is valid.
  pure $ Rr.ReplyClientRequest "OK"

-}



fromAuthResult :: AuthResult a -> AIServerApp a
fromAuthResult (Authenticated uid) = return uid
fromAuthResult x =
  throwError UnauthorizedAE
    -- . DT.pack . show $ x


privateHandlers :: AuthResult ClientInfo -> ToServant Cr.PrivateRoutes (AsServerT AIServerApp)
privateHandlers authResult = genericServerT $ Cr.PrivateRoutes {
    client = clientHandlers authResult
  , repeat = repeatHandlers authResult
  , invoke = invokeHandlers authResult
  , asset = assetHandlers authResult
  , retrieve = retrieveHandlers authResult
  , storage = storageHandlers authResult
  , admin = adminHandlers authResult
  }


--- Client:

clientHandlers :: AuthResult ClientInfo -> ToServant Cr.ClientRoutes (AsServerT AIServerApp)
clientHandlers authResult = genericServerT $ Cr.ClientRoutes {
  getClient = getClientHandler authResult
  , updatePassword = updatePasswordHandler authResult
  , updatePreferences = updatePreferencesHandler authResult
  , listServices = listServicesHandler authResult
  , listResources = listResourcesHandler authResult
  }


getClientHandler :: AuthResult ClientInfo -> UUID -> AIServerApp ClientInfo
getClientHandler authResult clientId = do
  who <- checkedClient authResult
  if who.eid == clientId then pure who else throwError (DoesNotExistAE "Resource not found")

updatePasswordHandler authResult _ = checkedClient authResult >> throwError (StructuredBadRequestAE "Use administrator provisioning")
updatePreferencesHandler authResult _ = checkedClient authResult >> throwError (StructuredBadRequestAE "Preferences not implemented")

listResourcesHandler :: AuthResult ClientInfo -> AIServerApp [Catalog.Resource]
listResourcesHandler authResult = do
  who <- checkedClient authResult
  env <- Gm.ask
  found <- liftIO $ Catalog.listResources env.pgPool_Ctxt who.uid who.eid
  either resourceError pure found

resourceError :: Catalog.ResourceError -> AIServerApp a
resourceError Catalog.InvalidSelection = throwError (StructuredBadRequestAE "Invalid resource selection or parameters")
resourceError Catalog.ResourceUnavailable = throwError (DoesNotExistAE "Resource unavailable")
resourceError Catalog.AmbiguousResource = throwError (StructuredConflictAE "Select an explicit grant or deployment")
resourceError Catalog.CatalogueUnavailable = throwError (InternalErrorAE "Resource catalogue unavailable")

listServicesHandler :: AuthResult ClientInfo -> Maybe Text -> AIServerApp [Rr.ClientServiceDescriptor]
listServicesHandler authResult mbFilter = do
  resources <- listResourcesHandler authResult
  let matches r = maybe True (\q -> T.toCaseFold q `T.isInfixOf` T.toCaseFold r.provider) mbFilter
      pairs = [(r.providerId, Rr.ClientServiceDescriptor r.providerId r.provider "Provisioned inference resources") | r <- resources, matches r]
  pure (M.elems (M.fromList pairs))


--- Repeat previous requests:

repeatHandlers :: AuthResult ClientInfo -> ToServant Cr.RepeatRoutes (AsServerT AIServerApp)
repeatHandlers authResult = genericServerT $ Cr.RepeatRoutes {
    repeatOp = repeatOpHandler authResult
  }

repeatOpHandler :: AuthResult ClientInfo -> Rq.RepeatRequest -> AIServerApp Rr.ReplyClientRequest
repeatOpHandler authResult repeatRequest = do
  pure ()
  pure $ Rr.ReplyClientRequest "OK"


--- Invoke:
{-
  getResource :: route :- "resource" :> ReqBody '[JSON] Rq.ResourceRequest :> Post '[JSON] Rr.InvokeResponse
  , fetchResult :: route :- "fetch" :> QueryParam"tid" UUID :> QueryParam' '[Optional] "mode" Text :> Get '[JSON] Rr.InvokeResponse
  , invokeService :: route :- ReqBody '[JSON] Rq.InvokeRequest :> Post '[JSON] Rr.InvokeResponse
-}
invokeHandlers :: AuthResult ClientInfo -> ToServant Cr.InvokeRoutes (AsServerT AIServerApp)
invokeHandlers authResult = genericServerT $ Cr.InvokeRoutes {
    getResource = getResourceHandler authResult
    -- TMP SC-WD06 vvv
    , structured = SO.structuredHandler authResult
    , structuredConfiguration = SO.structuredConfigurationHandler authResult
    -- TMP SC-WD06 ^^^
    , getResponse = getResponseHandler authResult
  , invokeService = invokeServiceHandler authResult
  }


newtype TestPayload = TestPayload {
    aField :: Text
  }
  deriving (Show, Generic, Ae.ToJSON)
instance Ae.FromJSON TestPayload where
  parseJSON = Ae.withObject "TestPayload" $ \v ->
    TestPayload <$> v Ae..: "aField"

data TestResult = TestResult {
  id :: UUID
  , name :: Text
  , description :: Text
  }
  deriving stock (Show, Generic)
  deriving anyclass Ae.ToJSON

data TestError = TestError {
  code :: Text
  , message :: Text
  }
  deriving stock (Show, Generic)
  deriving anyclass Ae.ToJSON


invokeServiceHandler :: AuthResult ClientInfo -> Rq.InvokeRequest -> AIServerApp Rr.InvokeResponse
invokeServiceHandler authResult request = do
  who <- checkedClient authResult
  env <- Gm.ask
  result <- liftIO $ Ops.processInvocation env who request
  either resourceError pure result


getResourceHandler :: AuthResult ClientInfo -> Rq.ResourceRequest -> AIServerApp Rr.InvokeResponse
getResourceHandler authResult resourceRequest = do
  pure ()
  liftIO $ Rr.fakeServiceResponse (Ae.toJSON $ TestError "123" "@[getResourceHandler] Can't decode payload") "ERROR"


getResponseHandler :: AuthResult ClientInfo -> Maybe UUID -> Maybe Text -> AIServerApp Rr.InvokeResponse
getResponseHandler authResult mbTid mbMode = do
  user <- checkedClient authResult
  case mbTid of
    Nothing -> do
      liftIO . putStrLn $ "@[getResponseHandler] tid is missing"
      throwError . InternalErrorAE $ pack "@[getResultHandler] tid is missing"
    Just tid -> do
      appEnv <- Gm.ask
      owned <- liftIO $ DbB.requestOwnedBy appEnv.pgPool_Ctxt user.uid tid
      requireOwnership owned
      rezA <- liftIO $ DbB.getResponse appEnv.pgPool_Ctxt tid
      case rezA of
        Left err -> do
          throwError (InternalErrorAE "response lookup failed")
        Right aResponse -> do
          liftIO $ putStrLn $ "@[getResponseHandler] tid: " <> show tid <> " mode: " <> show mbMode
          case aResponse.result of
            Rr.AbortedRK errMsg ->
              pure $ Rr.InvokeResponse {
                requestID = 0
                , requestEId = tid
                , contextID = 0
                , contextEId = tid
                , status = "ABORT"
                , result = Ae.toJSON aResponse
              }
            _ ->
              pure $ Rr.InvokeResponse {
                requestID = 0
                , requestEId = tid
                , contextID = 0
                , contextEId = tid
                , status = "OK"
                , result = Ae.toJSON aResponse
              }


checkedClient :: AuthResult ClientInfo -> AIServerApp ClientInfo
checkedClient authResult = do
  user <- fromAuthResult authResult
  env <- Gm.ask
  valid <- liftIO $ DbB.checkValidClient env.pgPool_Ctxt user
  case valid of
    Right True -> pure user
    Right False -> throwError UnauthorizedAE
    Left _ -> throwError (InternalErrorAE "client verification failed")

requireOwnership :: Either String Bool -> AIServerApp ()
requireOwnership (Right True) = pure ()
requireOwnership (Right False) = throwError (DoesNotExistAE "Resource not found")
requireOwnership (Left _) = throwError (InternalErrorAE "ownership check failed")

-- Assets:
assetHandlers :: AuthResult ClientInfo -> ToServant Cr.AssetRoutes (AsServerT AIServerApp)
assetHandlers authResult = genericServerT $ Cr.AssetRoutes {
    getAsset = getAssetHandler authResult
  }

getAssetHandler :: AuthResult ClientInfo -> UUID -> Maybe Text -> AIServerApp (Headers '[Header "Content-Type" Text] ByteString)
getAssetHandler authResult assetId mbP = do
  user <- checkedClient authResult
  appEnv <- Gm.ask
  owned <- liftIO $ DbB.assetOwnedBy appEnv.pgPool_Ctxt user.uid assetId
  requireOwnership owned
  case appEnv.s3Storage_Ctxt of
    Nothing -> do
      liftIO $ putStrLn $ "@[getAssetHandler] s3Storage_Ctxt is not set"
      throwError . InternalErrorAE $ pack "@[getAssetHandler] s3Storage_Ctxt is not set"
    Just s3Conn -> do
      rezA <- liftIO $ DbA.getAsset appEnv.pgPool_Ctxt s3Conn assetId
      case rezA of
        Left err -> do
          throwError (InternalErrorAE "asset lookup failed")
        Right (contentType, assetData) -> do
          liftIO $ putStrLn $ "@[getAssetHandler] assetId: " <> show assetId <> " p: " <> show mbP
          pure $ addHeader contentType (Lbs.toStrict assetData)


-- Retrieve:
retrieveHandlers :: AuthResult ClientInfo -> ToServant Cr.RetrieveRoutes (AsServerT AIServerApp)
retrieveHandlers authResult = genericServerT $ Cr.RetrieveRoutes {
    retrieve = retrieveHandler authResult
  }

retrieveHandler :: AuthResult ClientInfo -> UUID -> AIServerApp Rr.InvokeResponse
retrieveHandler authResult requestId = do
  liftIO $ putStrLn $ "@[retrieveHandler] requestId: " <> show requestId
  liftIO $ Rr.fakeServiceResponse (Ae.toJSON $ TestError "123" "@[retriveHandler] Can't decode payload") "ERROR"


-- Storage:
storageHandlers :: AuthResult ClientInfo -> ToServant Cr.StorageRoutes (AsServerT AIServerApp)
storageHandlers authResult = genericServerT $ Cr.StorageRoutes {
    storagePut = storagePutHandler authResult
  , storageGet = storageGetHandler authResult
  , storageDel = storageDelHandler authResult
  }

storagePutHandler :: AuthResult ClientInfo -> Rq.StoragePut -> AIServerApp Rr.ReplyClientRequest
storagePutHandler authResult storagePut = do
  pure ()
  pure $ Rr.ReplyClientRequest "OK"

storageGetHandler :: AuthResult ClientInfo -> UUID -> AIServerApp ByteString
storageGetHandler authResult itemId = do
  liftIO $ putStrLn $ "@[storageGetHandler] itemId: " <> show itemId
  pure "OK"

storageDelHandler :: AuthResult ClientInfo -> UUID -> AIServerApp Rr.ReplyClientRequest
storageDelHandler authResult itemId = do
  liftIO $ putStrLn $ "@[storageDelHandler] itemId: " <> show itemId
  pure $ Rr.ReplyClientRequest "OK"


--- Administration:

adminHandlers :: AuthResult ClientInfo -> ToServant Cr.AdminRoutes (AsServerT AIServerApp)
adminHandlers authResult = genericServerT $ Cr.AdminRoutes {
    svcCreate = svcCreateHandler authResult
  , svcGet = svcGetHandler authResult
  , quotaUpdate = quotaUpdateHandler authResult
  , newClient = createClientHandler authResult
  }

svcCreateHandler :: AuthResult ClientInfo -> Rq.ServiceDescriptor -> AIServerApp Rr.ReplyClientRequest
svcCreateHandler _ _ = throwError UnauthorizedAE

svcGetHandler :: AuthResult ClientInfo -> UUID -> AIServerApp Rr.ReplyClientRequest
svcGetHandler _ _ = throwError UnauthorizedAE

quotaUpdateHandler :: AuthResult ClientInfo -> UUID -> Rq.QuotaUpdate -> AIServerApp Rr.ReplyClientRequest
quotaUpdateHandler _ _ _ = throwError UnauthorizedAE

createClientHandler :: AuthResult ClientInfo -> Rq.ClientCreate -> AIServerApp ClientInfo
createClientHandler _ _ = throwError UnauthorizedAE



