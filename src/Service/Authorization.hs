module Service.Authorization where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Int (Int32)
import Text.Read (readMaybe)
import qualified Api.Types as At
import qualified Api.RequestTypes as Rq
import qualified DB.Opers as Db
import qualified Service.Types as S
import Service.Catalog

-- A normal request is always authorized against the current principal.
authorizeInvocation :: At.AppEnv -> At.ClientInfo -> Rq.InvokeRequest
  -> IO (Either ResourceError AuthorizedResource)
authorizeInvocation env who req = do
  valid <- Db.checkValidClient env.pgPool_Ctxt who
  case valid of
    Left _ -> pure (Left CatalogueUnavailable)
    Right False -> pure (Left ResourceUnavailable)
    Right True -> case parseSelector req.parametersIR of
      Left e -> pure (Left e)
      Right selector -> resolveResource env.pgPool_Ctxt who.uid who.eid req.functionIR selector

contextFor :: At.AppEnv -> AuthorizedResource -> S.ServiceContext
contextFor env ar = S.ServiceContext {
    S.label = ar.credentialLabel, S.serviceD = ar.serviceD, S.functionD = ar.functionD
  , S.apiKey = TE.encodeUtf8 ar.credential, S.dbPool = env.pgPool_Ctxt
  , S.s3Conn = env.s3Storage_Ctxt, S.httpManager = env.httpManager_Ctxt
  }

-- Legacy adapters accept strings and may default a model if absent. Inject the
-- selected wire model; reject combinations that the fixed adapter cannot honor.
-- No generic OpenAI dispatch until EXP-02; SilverCtrl has its own narrow route.
prepareLegacy :: Resource -> Rq.InvokeRequest -> Either ResourceError Rq.InvokeRequest
prepareLegacy r req = do
  params <- case req.parametersIR of A.Object o -> Right o; _ -> Left InvalidSelection
  let p = T.toLower r.provider
      f = r.functionLabel
      m = r.wireModel
      protocolOk = r.protocol == "legacy." <> p
      valid = case (p,f) of
        ("anthropic","message") -> True
        ("googleai","message") -> True
        ("googleai","text_to_image") -> True
        ("googleai","text_to_speech") -> True
        ("elevenlabs","text_to_speech") -> m == "eleven_v3"
        ("elevenlabs","list_voices") -> m == "elevenlabs.catalogue"
        ("elevenlabs","list_models") -> m == "elevenlabs.catalogue"
        ("fishaudio","text_to_speech") -> m == "s1"
        ("flux","text_to_image") -> m == "flux-dev"
        _ -> False
  if not (valid && protocolOk) then Left ResourceUnavailable else pure ()
  -- Legacy input files/references were ignored, so reject rather than pretend
  -- to process them. Provider-specific multimedia inputs are later work.
  if null req.files && null req.references then pure () else Left InvalidSelection
  let withModel = KM.insert "model" (A.String m) params
  bounded <- case (p, r.maxOutputTokens) of
    ("anthropic", cap) -> do
      n <- case KM.lookup "max_tokens" params of
        Nothing -> Right (maybe 1024 (min 1024) cap)
        Just (A.String t) -> maybe (Left InvalidSelection) Right (readMaybe (T.unpack t) :: Maybe Int32)
        _ -> Left InvalidSelection
      if n <= 0 || maybe False (n >) cap then Left InvalidSelection
        else Right (KM.insert "max_tokens" (A.String (T.pack (show n))) withModel)
    (_, Nothing) -> Right withModel
    (_, Just _) -> Left InvalidSelection -- cannot enforce in that legacy adapter
  pure req { Rq.parametersIR = A.Object bounded }

-- Exact OpenAI endpoint and dedicated function: the temporary SC route is not
-- a generic proxy, and cannot use arbitrary endpoints or undeclared models.
validStructuredResource :: AuthorizedResource -> Bool
validStructuredResource ar =
  let r = ar.resource
  in T.toLower r.provider == "openai" && r.protocol == "openai.responses"
    && r.functionLabel == "structured_intelligence"
    && r.capability == "structured-generation"
    && ar.functionD.endpoint == "https://api.openai.com/v1/responses"
    && maybe True (>= 2048) r.maxOutputTokens
