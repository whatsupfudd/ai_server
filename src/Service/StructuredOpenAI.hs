{-# LANGUAGE QuasiQuotes #-}
-- Companion WD05 endpoint: a stable account-scoped request identity is
-- reserved BEFORE provider IO. Same-body retries are lookups. An expired
-- in-flight call is unknown, never silently retried or charged again.
module Service.StructuredOpenAI (structuredHandler) where
import Api.Types (AIServerApp,ApiError(..),AppEnv(..),ClientInfo(..))
import qualified Service.Catalog as Catalog
import qualified Service.Authorization as Authz
import qualified DB.Opers as Db
import Service.Http (postJson, HttpReply(..), trySync)
import qualified Service.Types as S
import Service.StructuredWire
import Control.Concurrent (forkIO)
import Control.Exception (try)
import Control.Monad (unless,void,when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Aeson
import Data.Aeson.Types (parseEither,Parser)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int32,Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8,decodeUtf8)
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import qualified Data.UUID as U
import qualified Hasql.Pool as Pool
import qualified Hasql.Session as HS
import Hasql.Statement (Statement)
import Hasql.TH (singletonStatement,maybeStatement)
import qualified Network.HTTP.Client as H
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import Servant.Auth.Server (AuthResult(..))
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import Text.Read (readMaybe)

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
  configuredFunction <- liftIO (lookupEnv "AISERVER_SC_FUNCTION")
  configuredModel <- liftIO (lookupEnv "AISERVER_SC_MODEL")
  unless ((configuredAccount >>= readMaybe) == Just who.uid) (throwError UnauthorizedAE)
  unless (who.expiry > now) (throwError UnauthorizedAE)
  req <- either (const (throwError (StructuredBadRequestAE "invalid structured request"))) pure (parseRequestValue raw)
  unless (LBS.length (encode raw) <= 65536 && (configuredFunction >>= U.fromString) == Just req.function_id
    && fmap T.pack configuredModel == Just req.model) (throwError UnauthorizedAE)
  let
    pool = pgPool_Ctxt env
    key = (who.uid, request_id req)
    readCurrent = do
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
        Right (Left (s,c)) -> (s,Nothing,Just c)
        Left _ -> ("unknown",Nothing,Just "provider_outcome_unknown")
  void (Pool.use pool (HS.statement (account,request_id req,st,val,code) settleStmt))

callProvider :: H.Manager -> ModelRequest -> String -> BS.ByteString -> IO (Either (Text,Text) ProviderResult)
callProvider mgr req endpoint secret = do
  let payload=object ["model" .= model req,"instructions" .= instructions,"input" .= jsonText (input req),
        "store" .= False,"max_output_tokens" .= (2048::Int),
        "text" .= object ["format" .= object ["type" .= ("json_schema"::Text),"name" .= ("silverctrl_intelligence"::Text),"strict" .= True,"schema" .= outputSchema]]]
  response <- postJson mgr endpoint [("Authorization","Bearer "<>secret),("X-Client-Request-Id",encodeUtf8 (U.toText (request_id req)))] (70*1000000) 1048576 payload
  pure $ case response of
    Right (HttpReply 200 body) -> case eitherDecodeStrict' body >>= parseEither parseProvider of
      Right r | validateProvider req r -> Right r
      _ -> Left ("failed","provider_response_invalid_or_refused")
    Right (HttpReply status _) | status `elem` [400,401,403,404,422] -> Left ("failed","provider_request_rejected")
    _ -> Left ("unknown","provider_outcome_unknown")


parseProvider :: Value -> Parser ProviderResult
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
