{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}

module DB.Opers where

import Control.Monad.IO.Class (liftIO)

import Data.Int (Int16, Int32, Int64)
import Data.Maybe (isJust, fromMaybe)
import Data.Text (Text, unpack, pack)
import Data.Time (UTCTime, NominalDiffTime, addUTCTime, getCurrentTime)
import Data.Vector (Vector)
import qualified Data.Vector as Vc
import Data.UUID (UUID)

import GHC.Generics (Generic)

import Hasql.Session (Session, statement)
import Hasql.Pool (Pool, use)
import qualified Hasql.TH as TH

import qualified Data.Aeson as Ae

import Api.Types (ClientInfo (..))

import qualified Api.RequestTypes as Rq
import qualified Api.ResponseTypes as Rr


checkValidClient :: Pool -> ClientInfo -> IO (Either String Bool)
checkValidClient dbPool clientInfo = do
  now <- getCurrentTime
  case clientInfo.sessionEId of
    Nothing -> pure (Right False)
    Just sid | clientInfo.expiry <= now -> pure (Right False)
    Just sid -> do
      rez <- use dbPool $ statement (clientInfo.uid, clientInfo.eid, sid) [TH.singletonStatement|
        select exists (
          select 1 from account a join cconnection c on c.account_fk=a.uid
          where a.uid=$1::int4 and a.eid=$2::uuid and a.status=1
            and c.session_eid=$3::uuid
            and not exists (select 1 from ccancel x where x.connection_fk=c.uid)
            and exists (select 1 from authentication au where au.account_fk=a.uid and au.status=1 and au.method in (1,2))
        )::bool
      |]
      pure $ either (const (Left "client lookup failed")) Right rez


authUserFromNameSecret :: Pool -> (Text, Text) -> IO (Either String (Maybe (Int32, UUID)))
authUserFromNameSecret dbPool (name, secret) = do
  rez <- use dbPool $ statement (name,secret) [TH.maybeStatement|
    select a.uid::int4,a.eid::uuid from account a
    where a.name=$1::text and a.status=1 and exists (
      select 1 from authentication b where b.account_fk=a.uid and b.status=1
        and ((b.method=1 and b.secret=$2::text) or
             (b.method=2 and b.secret=encode(sha256(convert_to($2::text,'UTF8')),'hex')))
    )
  |]
  pure $ either (const (Left "authentication lookup failed")) Right rez


-- The JWT already carries the signed random session identity. Persist only a
-- digest of new JWTs; historical connection tokens are not used to authorize.
startNewConnection :: Pool -> Int32 -> UUID -> Text -> IO (Either String Int32)
startNewConnection dbPool accountID sid token = do
  rez <- use dbPool $ statement (accountID,sid,token) [TH.singletonStatement|
    insert into cconnection (account_fk,session_eid,token)
    values ($1::int4,$2::uuid,encode(sha256(convert_to($3::text,'UTF8')),'hex'))
    returning uid::int4
  |]
  pure $ either (const (Left "connection creation failed")) Right rez

data TestTranz = TestTranz {
  aField :: Text
  , bField :: Text
  }
  deriving stock (Show, Generic)
  deriving anyclass Ae.ToJSON


{-
create table if not exists crequest (
  uid serial primary key
  , eid uuid not null default uuid_generate_v4()
  , account_fk int not null references account(uid)
  , function_eid uuid not null
  , params jsonb not null
  , created_at timestamp not null default now()
);

-}

serializeInvocation :: Pool -> Int32 -> Rq.InvokeRequest -> Maybe Ae.Value -> IO (Either String Rr.InvokeResponse)
serializeInvocation pgPool accountID request mbResult = do
  rezA <- use pgPool $ statement (accountID, request.functionIR, request.parametersIR) [TH.singletonStatement|
    insert into crequest (account_fk, function_eid, params) values ($1::int4, $2::uuid, $3::jsonb)
    returning uid::int4, eid::uuid
  |]
  case rezA of
    Left err ->
      pure . Left $ "@[serializeInvocation] err: " <> show err
    Right (uid, eid) ->
      pure . Right $ Rr.InvokeResponse {
        requestID = uid
        , requestEId = eid
        , contextID = 0
        , contextEId = eid
        , status = "OK"
        , result = fromMaybe Ae.Null mbResult
      }


data TransactionStatus =
    CompletedTS
  | FailedTS Text

{-
create table if not exists ReqExec (
  uid serial primary key
  , crequest_fk int not null references crequest(uid)
  , created_at timestamp not null default now()
  , kind int not null default 1     -- 1: submission, 2: reply, 3: replay, 4: timeout, 5: error.
  , notes text
);
-}

endTransaction :: Pool -> Rr.InvokeResponse -> TransactionStatus -> IO (Either String Int32)
endTransaction pgPool invResp status =
  let
    (kind, mbNote) = case status of
      CompletedTS -> (1, Nothing)
      FailedTS errMsg -> (5, Just errMsg)
  in do
  rezA <- use pgPool $ statement (invResp.requestID, kind ,mbNote) [TH.singletonStatement|
      insert into ReqExec (crequest_fk, kind, notes) values ($1::int4, $2::int4, $3::text?)
      returning uid::int4
    |]
  case rezA of
    Left err ->
      pure . Left $ "@[endTransaction] err: " <> show err
    Right anID ->
      pure $ Right anID

{-
create table if not exists cresponse (
  uid serial primary key
  , eid uuid not null default uuid_generate_v4()
  , crequest_fk int not null references crequest(uid)
  , created_at timestamp not null default now()
  , kind int not null default 1     -- 1: plain text, 2: json, 3: base64, 4: markdown, 5: reference to asset.
  , content text
);
-}

data ResponseKind =
  PlainTextRK
  | JsonRK
  | Base64RK
  | MarkdownRK
  | AssetRK

rkToInt32 :: ResponseKind -> Int32
rkToInt32 PlainTextRK = 1
rkToInt32 JsonRK = 2
rkToInt32 Base64RK = 3
rkToInt32 MarkdownRK = 4
rkToInt32 AssetRK = 5

int32ToRk :: Int32 -> ResponseKind
int32ToRk 1 = PlainTextRK
int32ToRk 2 = JsonRK
int32ToRk 3 = Base64RK
int32ToRk 4 = MarkdownRK
int32ToRk 5 = AssetRK


insertResponse :: Pool -> Rr.InvokeResponse -> ResponseKind -> Maybe Text -> IO (Either String (Int32, UUID))
insertResponse pgPool invR kind mbResult = do
  rezA <- use pgPool $ statement (invR.requestID, rkToInt32 kind, mbResult) [TH.singletonStatement|
    insert into cresponse
      (crequest_fk, kind, content)
      values ($1::int4, $2::int4, $3::text?)
    returning uid::int4, eid::uuid
  |]
  case rezA of
    Left err ->
      pure . Left $ "@[insertResponse] err: " <> show err
    Right (uid, eid) ->
      pure $ Right (uid, eid)

-- A single PostgreSQL statement atomically writes the result, all links and
-- the legacy completion event. S3 uploads are external to this transaction.
commitInvocationResult :: Pool -> Rr.InvokeResponse -> Int32 -> Maybe Text
  -> Vector Int32 -> IO (Either String (Int32, UUID))
commitInvocationResult pool inv kind content assetIds = do
  rez <- use pool $ statement (inv.requestID, kind, content, assetIds) [TH.singletonStatement|
    with result_row as (
      insert into cresponse (crequest_fk, kind, content)
      values ($1::int4, $2::int4, $3::text?) returning uid, eid
    ), links as (
      insert into assetresponselink (response_fk, asset_fk)
      select r.uid, a.asset_id from result_row r
      cross join unnest($4::int4[]) as a(asset_id)
      returning uid
    ), terminal as (
      insert into reqexec (crequest_fk, kind)
      select $1::int4, 1 from result_row returning uid
    )
    select uid::int4, eid::uuid from result_row
  |]
  pure $ case rez of
    Left _ -> Left "atomic result persistence failed"
    Right ids -> Right ids

requestOwnedBy :: Pool -> Int32 -> UUID -> IO (Either String Bool)
requestOwnedBy pool accountId requestId = do
  rez <- use pool $ statement (accountId, requestId) [TH.singletonStatement|
    select exists(select 1 from crequest where account_fk = $1::int4 and eid = $2::uuid)::bool
  |]
  pure $ either (const (Left "ownership lookup failed")) Right rez

assetOwnedBy :: Pool -> Int32 -> UUID -> IO (Either String Bool)
assetOwnedBy pool accountId assetId = do
  rez <- use pool $ statement (accountId, assetId) [TH.singletonStatement|
    select exists(select 1 from asset a
      join assetresponselink l on l.asset_fk = a.uid
      join cresponse r on r.uid = l.response_fk
      join crequest q on q.uid = r.crequest_fk
      where q.account_fk = $1::int4 and a.eid = $2::uuid
        and a.status = 1 and l.status = 1)::bool
  |]
  pure $ either (const (Left "ownership lookup failed")) Right rez

getResponse :: Pool -> UUID -> IO (Either String Rr.ResponseResponse)
getResponse pgPool requestEID = do
  rezA <- use pgPool $ statement requestEID [TH.maybeStatement|
    select
      a.uid::int4, a.eid::uuid, a.kind::int4, a.content::text?, c.eid::uuid?, c.size::int8?
    from cresponse a
     join crequest d on a.crequest_fk = d.uid
     left join assetresponselink b on a.uid = b.response_fk and a.kind = 5
     left join asset c on b.asset_fk = c.uid
    where d.eid = $1::uuid
  |]
  case rezA of
    Left err ->
      pure . Left $ "@[getResponse] err: " <> show err
    Right Nothing -> do
      rezB <- use pgPool $ statement requestEID [TH.vectorStatement|
          select
            e.created_at::timestamp, e.kind::text, e.notes::text?
          from crequest d
          join reqexec e on e.crequest_fk = d.uid
          where d.eid = $1::uuid and e.kind <> 1
        |]
      case rezB of
        Left err ->
          pure . Left $ "@[getResponse] err: " <> show err
        Right execs ->
          let
            respResult = if Vc.null execs then
              Rr.NoResponseYetRK
            else
              Rr.AbortedRK (pack $ show execs)
          in
          pure . Right $ Rr.ResponseResponse {
            responseEId = requestEID
            , result = respResult
          }
    Right (Just (uid, eid, kind, mbContent, mbAssetEid, mbAssetSize)) ->
      let
        responseContent = if kind `elem` [1,2,3,4] then
            case mbContent of
              Nothing -> Rr.NoResponseYetRK
              Just content ->
                let
                  tBlockFormat = case int32ToRk kind of
                    PlainTextRK -> Rr.PlainTextTF
                    JsonRK -> Rr.JsonTF
                    Base64RK -> Rr.Base64TF
                    MarkdownRK -> Rr.MarkdownTF
                    _ -> Rr.PlainTextTF
                in
                Rr.TextBlockRK (Rr.TextBlockRV tBlockFormat content)
          else
            case mbAssetEid of
              -- TODO: manage this better, the response should exist only after the asset has been created
              Nothing -> Rr.NoResponseYetRK
              Just assetEid ->
                Rr.AssetRK (Rr.AssetRV mbContent mbAssetSize assetEid)
      in
      pure . Right $ Rr.ResponseResponse {
        responseEId = eid
        , result = responseContent
      }
linkAssetToResponse :: Pool -> Int32 -> Int32 -> IO (Either String Int32)
linkAssetToResponse pgPool responseID assetID = do
  rezA <- use pgPool $ statement (responseID, assetID) [TH.singletonStatement|
    insert into assetResponseLink (response_fk, asset_fk) values ($1::int4, $2::int4)
    returning uid::int4
  |]
  case rezA of
    Left err ->
      pure . Left $ "@[linkAssetToResponse] err: " <> show err
    Right anID ->
      pure $ Right anID