{-# LANGUAGE QuasiQuotes #-}
-- Companion WD05 endpoint: a stable account-scoped request identity is
-- reserved BEFORE provider IO. Same-body retries are lookups. An expired
-- in-flight call is unknown, never silently retried or charged again.
module Service.StructuredOpenAI (structuredHandler, structuredConfigurationHandler) where

import Control.Concurrent (forkIO)
import Control.Exception (try)
import Control.Monad (unless,void,when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LC
import Data.Int (Int32,Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8,decodeUtf8)
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import qualified Data.UUID as U

import System.Environment (lookupEnv)
import System.Timeout (timeout)
import System.IO (hPutStrLn,stderr)
import Text.Read (readMaybe)

import Data.Aeson
import Data.Aeson.Types (parseEither,Parser)

import qualified Hasql.Pool as Pool
import qualified Hasql.Session as HS
import Hasql.Statement (Statement)
import Hasql.TH (singletonStatement,maybeStatement)

import qualified Network.HTTP.Client as H
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import Servant.Auth.Server (AuthResult(..))

import Api.Types (AIServerApp,ApiError(..),AppEnv(..),ClientInfo(..))
import qualified Service.Catalog as Catalog
import qualified Service.Authorization as Authz
import qualified DB.Opers as Db
import Service.Http (postJson, HttpReply(..), trySync)
import qualified Service.Types as S
import Service.StructuredWire
import qualified Service.Opers as Ops



reserveStmt :: Statement (Int32,UUID,Text,Int64,UUID,Text) (Maybe UUID)
reserveStmt = [maybeStatement|
 insert into sc_structured_request (account_fk,request_id,request_body,resource_grant_fk,resource_snapshot)
 select account_fk,$2::uuid,($3::text)::jsonb,grant_uid,description
 from ais_resource_description
 where account_fk=$1::int4 and grant_uid=$4::int8 and account_eid=$5::uuid
   and description=($6::text)::jsonb
 on conflict (request_id) do nothing returning request_id::uuid
 |]
expireStmt :: Statement (Int32,UUID) (Maybe UUID)
expireStmt = [maybeStatement|
 update sc_structured_request set state='unknown',failure_code='provider_outcome_unknown',completed_at=clock_timestamp()
 where account_fk=$1::int4 and request_id=$2::uuid and state='running' and deadline<=clock_timestamp() returning request_id::uuid
 |]
readStmt :: Statement (Int32,UUID) (Maybe (Text,Text))
readStmt = [maybeStatement|
 select request_body::text,jsonb_build_object('contract','silverctrl.model-response/1','request_id',request_id,
 'state',case when state='running' and deadline<=clock_timestamp() then 'unknown' else state end,
 'result',result,'failure_code',case when state='running' and deadline<=clock_timestamp() then 'provider_outcome_unknown' else failure_code end)::text
 from sc_structured_request where account_fk=$1::int4 and request_id=$2::uuid
 |]
settleStmt :: Statement (Int32,UUID,Text,Maybe Text,Maybe Text) (Maybe UUID)
settleStmt = [maybeStatement|
 update sc_structured_request set state=$3::text,result=($4::text?)::jsonb,failure_code=$5::text?,completed_at=clock_timestamp()
 where account_fk=$1::int4 and request_id=$2::uuid and state='running' and deadline>clock_timestamp()
 returning request_id::uuid
 |]
jsonText :: ToJSON a => a -> Text
jsonText = decodeUtf8 . LBS.toStrict . encode

db :: Pool.Pool -> Statement a b -> a -> AIServerApp b
db pool statement arg = liftIO (Pool.use pool (HS.statement arg statement)) >>= either (const (throwError (InternalErrorAE "structured store unavailable"))) pure

-- TMP SC-WD06:
-- Nonsecret startup configuration attestation. The configured service
-- account, function and model are the same values used by structuredHandler.
structuredConfigurationHandler :: AuthResult ClientInfo -> AIServerApp Value
structuredConfigurationHandler (Authenticated who) = do
  env <- ask
  now <- liftIO getCurrentTime

  -- TMP SC-WD06 vvv
  a <- liftIO (lookupEnv "AISERVER_SC_ACCOUNT")
  f <- liftIO (lookupEnv "AISERVER_SC_FUNCTION")
  m <- liftIO (lookupEnv "AISERVER_SC_MODEL")
  let account = a >>= readMaybe :: Maybe Int32
  unless (account==Just who.uid && who.expiry>now) $ do
    liftIO $ hPutStrLn stderr ("@[structuredConfiguration] account mismatch: actual="<>show who.uid<>" expected="<>show account)
    throwError UnauthorizedAE
  -- TMP SC-WD06 ^^^
  liftIO . putStrLn $ "@[structuredConfigurationHandler] account=" <> show env.serviceDefs_Ctxt 
  (fid, modelName) <- case (f >>= U.fromString, T.pack <$> m) of
    (Just fid, Just modelName) | fid /= U.nil && not (T.null modelName) -> pure (fid, modelName)
    _ -> throwError (InternalErrorAE "structured deployment not configured")
  (service,fun) <- maybe (throwError (InternalErrorAE "structured function not registered")) pure (Ops.findServiceForFunction env.serviceDefs_Ctxt fid)
  liftIO . putStrLn $ "@[structuredConfigurationHandler] service=" <> show service <> ";\n fun.label =" <> show fun.label
  unless (T.toLower service.name=="openai" && fun.label=="structured_intelligence")
    (throwError (InternalErrorAE "incorrect structured function"))
  {-
  auth <- db (pgPool_Ctxt env) activeKeyStmt service.id
  unless (maybe False (not . T.null) auth) (throwError (InternalErrorAE "OpenAI credential unavailable"))
  -}
  pure (object ["contract" .= ("silverctrl.ai-configuration/1"::Text),"account_uid" .= who.uid,"function_id" .= fid,
    "model" .= modelName,"prompt_revisions" .= [promptRevision,richPromptRevision]])
structuredConfigurationHandler _ = throwError UnauthorizedAE


structuredHandler :: AuthResult ClientInfo -> Value -> AIServerApp Value
structuredHandler (Authenticated who) raw = do
  env <- ask
  now <- liftIO getCurrentTime
  valid <- liftIO $ Db.checkValidClient (pgPool_Ctxt env) who
  case valid of
    Right True -> pure ()
    Right False -> throwError UnauthorizedAE
    Left _ -> throwError (InternalErrorAE "client verification failed")
  configuredAccount <- liftIO (lookupEnv "AISERVER_SC_ACCOUNT")
-- TMP SC-WD06 vvv
  configuredFunction <- liftIO (lookupEnv "AISERVER_SC_FUNCTION")
  configuredModel <- liftIO (lookupEnv "AISERVER_SC_MODEL")
  unless ((configuredAccount >>= readMaybe) == Just who.uid) $ do
    liftIO $ hPutStrLn stderr ("@[structured] account mismatch: actual="<>show who.uid<>" expected="<>show (configuredAccount >>= readMaybe :: Maybe Int32))
    throwError UnauthorizedAE
  unless (who.expiry>now) (throwError UnauthorizedAE)
  req <- either (const (throwError (StructuredBadRequestAE "invalid structured request"))) pure (parseRequestValue raw)
  unless (LBS.length (encode raw)<=65536 && (configuredFunction >>= U.fromString)==Just (function_id req)
     && fmap T.pack configuredModel==Just (model req)) $ do
    liftIO $ LC.hPutStrLn stderr (encode (object ["event" .= ("structured.configuration_mismatch"::Text),"request_id" .= request_id req,
      "account_uid" .= who.uid,"request_function_id" .= function_id req,"configured_function_id" .= configuredFunction,
      "request_model" .= model req,"configured_model" .= configuredModel,"request_bytes" .= LBS.length (encode raw)]))
    throwError (StructuredBadRequestAE "structured request deployment mismatch")
  let
    pool=pgPool_Ctxt env
    key=(who.uid,request_id req)
    readCurrent = do
-- TMP SC-WD06 ^^^
      _ <- db pool expireStmt key
      existing <- db pool readStmt key
      case existing of
        Just (body,response) | eitherDecodeStrict' (encodeUtf8 body)==Right raw ->
          either (const (throwError (InternalErrorAE "structured ledger invalid"))) pure (eitherDecodeStrict' (encodeUtf8 response))
        Just _ -> throwError (StructuredConflictAE "structured request identity conflict")
        Nothing -> throwError (InternalErrorAE "structured request not found")
  prior <- db pool readStmt key
  case prior of
    Just _ -> readCurrent
    Nothing -> do
      -- Preserve the dedicated SC identity and wire contract, but never bypass
      -- resource authorization for a new provider invocation.
      resolved <- liftIO $ Catalog.resolveResource pool who.uid who.eid req.function_id
        (Catalog.Selector Nothing Nothing (Just req.model))
      ar <- case resolved of
        Right a | Authz.validStructuredResource a -> pure a
        Left Catalog.CatalogueUnavailable -> throwError (InternalErrorAE "resource catalogue unavailable")
        _ -> throwError UnauthorizedAE
      inserted <- db pool reserveStmt (who.uid,request_id req,jsonText raw,ar.grantUid,who.eid,jsonText ar.resource)
      when (inserted/=Nothing) $ liftIO $ void $ forkIO $
        runOnce pool (httpManager_Ctxt env) who.uid req (T.unpack ar.functionD.endpoint) (encodeUtf8 ar.credential)
      readCurrent
structuredHandler _ _ = throwError UnauthorizedAE

-- One billable attempt. The existing provider service's auth lookup supplies
-- credentials, but the old generic invocation endpoint is not used for this
-- workflow because it does not support caller-generated durable identities.
runOnce :: Pool.Pool -> H.Manager -> Int32 -> ModelRequest -> String -> BS.ByteString -> IO ()
runOnce pool mgr account req endpoint secret = do
  outcome <- trySync (callProvider mgr req endpoint secret)
  let (st,val,code) = case outcome of
        Right (Right r) -> ("completed",Just (jsonText r),Nothing)
-- TMP SC-WD06 vvv
        Right (Left (s,c)) -> (s,Nothing,Just c)
        _ -> ("unknown",Nothing,Just "provider_outcome_unknown")
  LC.hPutStrLn stderr (encode (object ["event" .= ("structured.provider_terminal"::Text),"request_id" .= request_id req,"model" .= model req,"state" .= st,"failure_code" .= code]))
  -- A lost DB acknowledgement does not justify another provider request.
  void (Pool.use pool (HS.statement (account,request_id req,st,val,code) settleStmt))


callProvider :: H.Manager -> ModelRequest -> String -> BS.ByteString -> IO (Either (Text,Text) ProviderResult)
callProvider mgr req endpoint secret = case (providerInput req, outputSchemaFor req) of
  (Right context,Right schema) -> do
    mgr <- H.newManager tlsManagerSettings
    base <- H.parseRequest $ "POST " <> endpoint
    let payload=object ["model" .= model req,"instructions" .= requestInstructions req,"input" .= jsonText context,
          "store" .= False,"max_output_tokens" .= outputTokenLimit req,
          "text" .= object ["format" .= object ["type" .= ("json_schema"::Text),"name" .= ("silverctrl_intelligence"::Text),"strict" .= True,"schema" .= schema]]]
    LC.hPutStrLn stderr (encode (object ["event" .= ("structured.provider_request"::Text),"request_id" .= request_id req,
      "model" .= model req,"prompt_revision" .= requestPrompt req,"context_bytes" .= LBS.length (encode context)]))
    response <- H.httpLbs (base {H.requestHeaders=[("Authorization","Bearer "<>secret),("Content-Type","application/json"),("X-Client-Request-Id",encodeUtf8 (U.toText (request_id req)))],
       H.requestBody=H.RequestBodyLBS (encode payload),H.redirectCount=0,H.responseTimeout=H.responseTimeoutMicro (70*1000000),
       H.checkResponse= \_ _ -> pure ()}) mgr
    let status=statusCode (H.responseStatus response); body=H.responseBody response
    LC.hPutStrLn stderr (encode (object ["event" .= ("structured.provider_response"::Text),"request_id" .= request_id req,
      "model" .= model req,"http" .= status,"response_bytes" .= LBS.length body]))
    if status==200 && LBS.length body<=1048576 then
      case eitherDecode body >>= parseEither parseProvider of
        Right r | validateProvider req r -> pure (Right r)
                | otherwise -> do
                    LC.hPutStrLn stderr (encode (object ["event" .= ("structured.provider_metadata_mismatch"::Text),"request_id" .= request_id req,
                      "expected_model" .= model req,"actual_model" .= actual_model r,"output_tokens" .= output_tokens r]))
                    pure (Left ("failed","provider_response_invalid_or_refused"))
        _ -> pure (Left ("failed","provider_response_invalid_or_refused"))
      else if status `elem` [400,401,403,404,422] then pure (Left ("failed","provider_request_rejected"))
      else pure (Left ("unknown","provider_outcome_unknown"))
  _ -> pure (Left ("failed","invalid_context_packet"))


parseProvider :: Value -> Parser ProviderResult
-- TMP SC-WD06 ^^^
parseProvider = withObject "Responses API" $ \o -> do
  st <- o .: "status"
  unless (st==("completed"::Text)) (fail "incomplete or refused response")
  rid <- o .: "id"; m <- o .: "model"; items <- o .: "output" :: Parser [Value]
  texts <- fmap concat $ traverse (withObject "output item" $ \x -> do
    ty <- x .: "type"
    case (ty::Text) of
      "reasoning" -> pure []
      "message" -> do
        contents <- x .: "content" :: Parser [Value]
        traverse (withObject "message content" $ \c -> do
          ct <- c .: "type"
          if ct==("output_text"::Text) then c .: "text" else fail "unexpected content or refusal") contents
      _ -> fail "unexpected output item") items
  txt <- case texts of [t] -> pure t; _ -> fail "expected one structured text"
  usage <- o .: "usage"
  withObject "usage" (\u -> do
    a <- u .: "input_tokens"; b <- u .: "output_tokens"; detail <- u .: "input_tokens_details"
    cached <- withObject "input token details" (\d -> d .: "cached_tokens") detail
    pure (ProviderResult rid m txt a cached b)) usage
