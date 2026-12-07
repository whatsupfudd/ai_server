{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
module Service.Catalog where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AT
import Data.Int (Int32, Int64)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.UUID (UUID)
import qualified Data.Vector as V
import GHC.Generics (Generic)
import Hasql.Pool (Pool, use)
import Hasql.Session (statement)
import qualified Hasql.TH as TH
import qualified Service.Types as S
import qualified Api.RequestTypes as Rq
import qualified Api.ResponseTypes as Rr

-- No provider secret or endpoint is included in this client-facing value.
data Resource = Resource {
    grantId :: UUID, deploymentId :: UUID, modelId :: UUID, functionId :: UUID
  , providerId :: UUID, provider :: Text, functionLabel :: Text
  , developer :: Text, model :: Text, revision :: Text, wireModel :: Text
  , protocol :: Text, region :: Text, capability :: Text, constraints :: A.Value
  , maxOutputTokens :: Maybe Int32, providerAccount :: Text
  } deriving (Eq, Show, Generic, A.FromJSON, A.ToJSON)

data Selector = Selector {
    selectedGrant :: Maybe UUID, selectedDeployment :: Maybe UUID, selectedModel :: Maybe Text
  } deriving (Eq, Show)

data ResourceError = InvalidSelection | ResourceUnavailable | AmbiguousResource | CatalogueUnavailable
  deriving (Eq, Show)

parseSelector :: A.Value -> Either ResourceError Selector
parseSelector v = either (const (Left InvalidSelection)) Right $
  AT.parseEither (A.withObject "parameters" $ \o -> Selector
    <$> o A..:? "grant" <*> o A..:? "deployment" <*> o A..:? "model") v

chooseResource :: Selector -> [Resource] -> Either ResourceError Resource
chooseResource s rs = case filter matches rs of
  [] -> Left ResourceUnavailable
  [r] -> Right r
  _ -> Left AmbiguousResource
 where
  matches :: Resource -> Bool
  matches r = maybe True (== r.grantId) s.selectedGrant
    && maybe True (== r.deploymentId) s.selectedDeployment
    && maybe True (== r.wireModel) s.selectedModel

-- Fresh DB reads are intentional for the initial small catalogue: no stale
-- activation, grant or credential cache. Only the selected row exposes a key.
listResources :: Pool -> Int32 -> UUID -> IO (Either ResourceError [Resource])
listResources pool uid eid = do
  rows <- use pool $ statement (uid,eid) [TH.vectorStatement|
    select description::text from ais_resource_description
    where account_fk=$1::int4 and account_eid=$2::uuid
    order by function_eid, deployment_eid, grant_uid
  |]
  pure $ case rows of
    Left _ -> Left CatalogueUnavailable
    Right xs -> traverse decodeResource (V.toList xs)
 where
  decodeResource t = either (const (Left CatalogueUnavailable)) Right (A.eitherDecodeStrict' (TE.encodeUtf8 t))

-- Redacted even when exceptions or diagnostic output show the record.
data AuthorizedResource = AuthorizedResource {
    resource :: Resource, grantUid :: Int64, providerAccountUid :: Int32
  , serviceD :: S.TopDescription, functionD :: S.FunctionDescription
  , credentialLabel :: Text, credential :: Text
  }
instance Show AuthorizedResource where show _ = "AuthorizedResource { <redacted> }"

resolveResource :: Pool -> Int32 -> UUID -> UUID -> Selector -> IO (Either ResourceError AuthorizedResource)
resolveResource pool uid eid fct selector = do
  available <- listResources pool uid eid
  case available >>= chooseResource selector . filter ((== fct) . functionId) of
    Left e -> pure (Left e)
    Right selected -> do
      row <- use pool $ statement (uid,eid,selected.grantId) [TH.maybeStatement|
        select r.grant_uid::int8,r.provider_account_fk::int4,
          r.provider_uid::int4,r.provider_eid::uuid,r.provider_name::text,r.provider_description::text,
          r.function_uid::int4,r.function_eid::uuid,r.function_label::text,r.pricingrule::text,
          r.privilegerule::text,r.endpoint::text,r.category::text[],r.credential_label::text,r.secret::text,
          d.description::text
        from ais_active_resource r join ais_resource_description d on d.grant_uid=r.grant_uid
        where r.account_fk=$1::int4 and r.account_eid=$2::uuid and r.grant_eid=$3::uuid
      |]
      pure $ case row of
        Left _ -> Left CatalogueUnavailable
        Right Nothing -> Left ResourceUnavailable
        Right (Just (gid,pa,pid,peid,pname,pdesc,fid,feid,flabel,price,priv,endpoint,categories,label,key,desc)) -> do
          fresh <- either (const (Left CatalogueUnavailable)) Right (A.eitherDecodeStrict' (TE.encodeUtf8 desc))
          if fresh /= selected || feid /= fct then Left ResourceUnavailable else
            let fd = S.FunctionDescription fid feid flabel price priv endpoint categories
                sd = S.TopDescription pid peid pname pdesc (V.singleton fd)
            in Right (AuthorizedResource fresh gid pa sd fd label key)

-- Atomic admission record: recheck current grant and public snapshot at insert.
-- Credentials are deliberately absent from the snapshot.
serializeAuthorized :: Pool -> Int32 -> UUID -> AuthorizedResource -> Rq.InvokeRequest
  -> IO (Either ResourceError Rr.InvokeResponse)
serializeAuthorized pool uid eid ar req = do
  row <- use pool $ statement (uid, eid, ar.grantUid, req.functionIR, req.parametersIR, A.toJSON ar.resource) [TH.maybeStatement|
    insert into crequest (account_fk,function_eid,params,resource_grant_fk,resource_snapshot)
    select account_fk,function_eid,$5::jsonb,grant_uid,description
    from ais_resource_description
    where account_fk=$1::int4 and account_eid=$2::uuid and grant_uid=$3::int8
      and function_eid=$4::uuid and description=$6::jsonb
    returning uid::int4,eid::uuid
  |]
  pure $ case row of
    Left _ -> Left CatalogueUnavailable
    Right Nothing -> Left ResourceUnavailable
    Right (Just (i,e)) -> Right (Rr.InvokeResponse i e 0 e "OK" A.Null)
