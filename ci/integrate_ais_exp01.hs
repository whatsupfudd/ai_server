#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
module Main where
import Control.Monad (forM, forM_, unless, when, foldM)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import System.Directory
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath

data Edit = Replace T.Text T.Text | Region T.Text T.Text T.Text
edits :: [(FilePath, Edit)]
edits = [
  ("src/Api/Types.hs", Replace "    , expiry :: UTCTime\n  }" "    , expiry :: UTCTime\n    , sessionEId :: Maybe UUID\n  }"),
  ("src/Api/Types.hs", Replace "      , expiry = now\n    }" "      , expiry = now\n      , sessionEId = Nothing\n    }"),
  ("src/Api/Session.hs", Replace "import Data.Text.Encoding (decodeUtf8)" "import Data.Text.Encoding (decodeUtf8)\nimport Data.UUID.V4 (nextRandom)"),
  ("src/Api/Session.hs", Replace "      now <- liftIO getCurrentTime\n      let" "      now <- liftIO getCurrentTime\n      sessionId <- liftIO nextRandom\n      let"),
  ("src/Api/Session.hs", Replace "clientInfo = ClientInfo uid eid expiresAt" "clientInfo = ClientInfo uid eid expiresAt (Just sessionId)"),
  ("src/Api/Session.hs", Replace "DbB.startNewConnection dbPool uid (decodeUtf8 . Lbs.toStrict $ token)" "DbB.startNewConnection dbPool uid sessionId (decodeUtf8 . Lbs.toStrict $ token)"),
  ("src/Api/Session.hs", Replace "    Right clientInfo -> do\n      pure ()\n      pure $ Authenticated clientInfo" "    Right clientInfo -> do\n      valid <- DbB.checkValidClient dbPool clientInfo\n      pure $ case valid of\n        Right True -> Authenticated clientInfo\n        _ -> Indefinite"),
  ("src/DB/Opers.hs", Region "checkValidClient ::" "authUserFromNameSecret ::" "checkValidClient :: Pool -> ClientInfo -> IO (Either String Bool)\ncheckValidClient dbPool clientInfo = do\n  now <- getCurrentTime\n  case clientInfo.sessionEId of\n    Nothing -> pure (Right False)\n    Just sid | clientInfo.expiry <= now -> pure (Right False)\n    Just sid -> do\n      rez <- use dbPool $ statement (clientInfo.uid, clientInfo.eid, sid) [TH.singletonStatement|\n        select exists (\n          select 1 from account a join cconnection c on c.account_fk=a.uid\n          where a.uid=$1::int4 and a.eid=$2::uuid and a.status=1\n            and c.session_eid=$3::uuid\n            and not exists (select 1 from ccancel x where x.connection_fk=c.uid)\n            and exists (select 1 from authentication au where au.account_fk=a.uid and au.status=1 and au.method in (1,2))\n        )::bool\n      |]\n      pure $ either (const (Left \"client lookup failed\")) Right rez\n\n"),
  ("src/DB/Opers.hs", Region "authUserFromNameSecret ::" "data TestTranz =" "authUserFromNameSecret :: Pool -> (Text, Text) -> IO (Either String (Maybe (Int32, UUID)))\nauthUserFromNameSecret dbPool (name, secret) = do\n  rez <- use dbPool $ statement (name,secret) [TH.maybeStatement|\n    select a.uid::int4,a.eid::uuid from account a\n    where a.name=$1::text and a.status=1 and exists (\n      select 1 from authentication b where b.account_fk=a.uid and b.status=1\n        and ((b.method=1 and b.secret=$2::text) or\n             (b.method=2 and b.secret=encode(sha256(convert_to($2::text,'UTF8')),'hex')))\n    )\n  |]\n  pure $ either (const (Left \"authentication lookup failed\")) Right rez\n\n-- The JWT already carries the signed random session identity. Persist only a\n-- digest of new JWTs; historical connection tokens are not used to authorize.\nstartNewConnection :: Pool -> Int32 -> UUID -> Text -> IO (Either String Int32)\nstartNewConnection dbPool accountID sid token = do\n  rez <- use dbPool $ statement (accountID,sid,token) [TH.singletonStatement|\n    insert into cconnection(account_fk,session_eid,token)\n    values ($1::int4,$2::uuid,encode(sha256(convert_to($3::text,'UTF8')),'hex'))\n    returning uid::int4\n  |]\n  pure $ either (const (Left \"connection creation failed\")) Right rez\n\n"),
  ("src/Service/Opers.hs", Replace "import Service.Types\n" "import Service.Types\nimport Service.Catalog (ResourceError(..), AuthorizedResource(..), serializeAuthorized)\nimport qualified Service.Authorization as Authz\n"),
  ("src/Service/Opers.hs", Region "processInvocation ::" "-- Keep the original public helper" "processInvocation :: At.AppEnv -> At.ClientInfo -> Rq.InvokeRequest\n  -> IO (Either ResourceError Rr.InvokeResponse)\nprocessInvocation env who request = do\n  authorized <- trySync (Authz.authorizeInvocation env who request)\n  case authorized of\n    Left _ -> pure (Left CatalogueUnavailable)\n    Right (Left e) -> pure (Left e)\n    Right (Right ar) -> case Authz.prepareLegacy ar.resource request of\n      Left e -> pure (Left e)\n      Right prepared -> do\n        let ctx = Authz.contextFor env ar\n        if requiresStorage ctx && maybe True (const False) ctx.s3Conn\n          then pure (Left ResourceUnavailable)\n          else do\n            admitted <- trySync (serializeAuthorized env.pgPool_Ctxt who.uid who.eid ar prepared)\n            case admitted of\n              Left _ -> pure (Left CatalogueUnavailable)\n              Right (Left e) -> pure (Left e)\n              Right (Right tranz) -> do\n                launched <- trySync $ forkIO (runInvocation ctx prepared tranz)\n                case launched of\n                  Left _ -> do\n                    failed <- recordFailure env.pgPool_Ctxt tranz \"worker launch failed\"\n                    pure $ either (const (Left CatalogueUnavailable)) Right failed\n                  Right _ -> pure (Right tranz)\n\n"),
  ("src/Service/Opers.hs", Region "buildServiceContext ::" "recordFailure ::" "-- Context construction is now exclusively via Service.Authorization.contextFor\n-- after DB-backed authorization. The former -system fallback is removed.\n\n"),
  ("src/Routing/ClientR.hs", Replace "import qualified Api.ResponseTypes as Rr" "import qualified Api.ResponseTypes as Rr\nimport qualified Service.Catalog as Catalog"),
  ("src/Routing/ClientR.hs", Replace "    , listServices :: route :- \"listServices\" :> QueryParam' '[Optional] \"filter\" Text :> Get '[JSON] [Rr.ClientServiceDescriptor]" "    , listServices :: route :- \"listServices\" :> QueryParam' '[Optional] \"filter\" Text :> Get '[JSON] [Rr.ClientServiceDescriptor]\n    , listResources :: route :- \"listResources\" :> Get '[JSON] [Catalog.Resource]"),
  ("src/Routing/ClientH.hs", Replace "import qualified Service.StructuredOpenAI as SO" "import qualified Service.StructuredOpenAI as SO\nimport qualified Service.Catalog as Catalog\nimport qualified Data.Text as T\nimport qualified Data.Map.Strict as M"),
  ("src/Routing/ClientH.hs", Replace "  , listServices = listServicesHandler authResult" "  , listServices = listServicesHandler authResult\n  , listResources = listResourcesHandler authResult"),
  ("src/Routing/ClientH.hs", Region "getClientHandler ::" "--- Repeat previous requests:" "getClientHandler :: AuthResult ClientInfo -> UUID -> AIServerApp ClientInfo\ngetClientHandler authResult clientId = do\n  who <- checkedClient authResult\n  if who.eid == clientId then pure who else throwError (DoesNotExistAE \"Resource not found\")\n\nupdatePasswordHandler authResult _ = checkedClient authResult >> throwError (StructuredBadRequestAE \"Use administrator provisioning\")\nupdatePreferencesHandler authResult _ = checkedClient authResult >> throwError (StructuredBadRequestAE \"Preferences not implemented\")\n\nlistResourcesHandler :: AuthResult ClientInfo -> AIServerApp [Catalog.Resource]\nlistResourcesHandler authResult = do\n  who <- checkedClient authResult\n  env <- Gm.ask\n  found <- liftIO $ Catalog.listResources env.pgPool_Ctxt who.uid who.eid\n  either resourceError pure found\n\nresourceError :: Catalog.ResourceError -> AIServerApp a\nresourceError Catalog.InvalidSelection = throwError (StructuredBadRequestAE \"Invalid resource selection or parameters\")\nresourceError Catalog.ResourceUnavailable = throwError (DoesNotExistAE \"Resource unavailable\")\nresourceError Catalog.AmbiguousResource = throwError (StructuredConflictAE \"Select an explicit grant or deployment\")\nresourceError Catalog.CatalogueUnavailable = throwError (InternalErrorAE \"Resource catalogue unavailable\")\n\nlistServicesHandler :: AuthResult ClientInfo -> Maybe Text -> AIServerApp [Rr.ClientServiceDescriptor]\nlistServicesHandler authResult mbFilter = do\n  resources <- listResourcesHandler authResult\n  let matches r = maybe True (\\q -> T.toCaseFold q `T.isInfixOf` T.toCaseFold r.provider) mbFilter\n      pairs = [(r.providerId, Rr.ClientServiceDescriptor r.providerId r.provider \"Provisioned inference resources\") | r <- resources, matches r]\n  pure (M.elems (M.fromList pairs))\n\n\n"),
  ("src/Routing/ClientH.hs", Region "invokeServiceHandler ::" "getResourceHandler ::" "invokeServiceHandler :: AuthResult ClientInfo -> Rq.InvokeRequest -> AIServerApp Rr.InvokeResponse\ninvokeServiceHandler authResult request = do\n  who <- checkedClient authResult\n  env <- Gm.ask\n  result <- liftIO $ Ops.processInvocation env who request\n  either resourceError pure result\n\n\n"),
  ("src/Routing/ClientH.hs", Region "svcCreateHandler ::" "  liftIO fakeClientInfo" "svcCreateHandler :: AuthResult ClientInfo -> Rq.ServiceDescriptor -> AIServerApp Rr.ReplyClientRequest\nsvcCreateHandler _ _ = throwError UnauthorizedAE\n\nsvcGetHandler :: AuthResult ClientInfo -> UUID -> AIServerApp Rr.ReplyClientRequest\nsvcGetHandler _ _ = throwError UnauthorizedAE\n\nquotaUpdateHandler :: AuthResult ClientInfo -> UUID -> Rq.QuotaUpdate -> AIServerApp Rr.ReplyClientRequest\nquotaUpdateHandler _ _ _ = throwError UnauthorizedAE\n\ncreateClientHandler :: AuthResult ClientInfo -> Rq.ClientCreate -> AIServerApp ClientInfo\ncreateClientHandler _ _ = throwError UnauthorizedAE\n\n"),
  ("src/Routing/ClientH.hs", Replace "  liftIO fakeClientInfo" ""),
  ("src/Service/StructuredOpenAI.hs", Replace "import qualified Service.Opers as Ops" "import qualified Service.Catalog as Catalog\nimport qualified Service.Authorization as Authz\nimport qualified DB.Opers as Db\nimport Service.Http (postJson, HttpReply(..), trySync)"),
  ("src/Service/StructuredOpenAI.hs", Region "activeKeyStmt ::" "reserveStmt ::" ""),
  ("src/Service/StructuredOpenAI.hs", Replace "  now <- liftIO getCurrentTime" "  now <- liftIO getCurrentTime\n  valid <- liftIO $ Db.checkValidClient (pgPool_Ctxt env) who\n  case valid of\n    Right True -> pure ()\n    Right False -> throwError UnauthorizedAE\n    Left _ -> throwError (InternalErrorAE \"client verification failed\")"),
  ("src/Service/StructuredOpenAI.hs", Region "  liftIO . putStrLn $ \"@[structuredHandler] acct:" "  req <- either" "  unless ((configuredAccount >>= readMaybe) == Just who.uid) (throwError UnauthorizedAE)\n  unless (who.expiry > now) (throwError UnauthorizedAE)\n"),
  ("src/Service/StructuredOpenAI.hs", Replace "    && fmap T.pack configuredModel == Just req.model) $ do\n      liftIO . putStrLn $ \"@[structuredHandler] unauthorized: configuredFunction: \" <> show configuredFunction <> \", function_id req: \" <> show (function_id req) <> \", configuredModel: \" <> show configuredModel <> \", model req: \" <> show (model req)\n      throwError UnauthorizedAE" "    && fmap T.pack configuredModel == Just req.model) (throwError UnauthorizedAE)"),
  ("src/Service/StructuredOpenAI.hs", Region "      -- Actual registered AI Server service/function;" "      readCurrent\nstructuredHandler" "      -- Preserve the dedicated SC identity and wire contract, but never bypass\n      -- resource authorization for a new provider invocation.\n      resolved <- liftIO $ Catalog.resolveResource pool who.uid who.eid req.function_id\n        (Catalog.Selector Nothing Nothing (Just req.model))\n      ar <- case resolved of\n        Right a | Authz.validStructuredResource a -> pure a\n        Left Catalog.CatalogueUnavailable -> throwError (InternalErrorAE \"resource catalogue unavailable\")\n        _ -> throwError UnauthorizedAE\n      inserted <- db pool reserveStmt (who.uid,request_id req,jsonText raw)\n      when (inserted/=Nothing) $ liftIO $ void $ forkIO $\n        runOnce pool (httpManager_Ctxt env) who.uid req (T.unpack ar.functionD.endpoint) (encodeUtf8 ar.credential)\n"),
  ("src/Service/StructuredOpenAI.hs", Region "runOnce ::" "parseProvider ::" "runOnce :: Pool.Pool -> H.Manager -> Int32 -> ModelRequest -> String -> BS.ByteString -> IO ()\nrunOnce pool mgr account req endpoint secret = do\n  outcome <- trySync (callProvider mgr req endpoint secret)\n  let (st,val,code) = case outcome of\n        Right (Right r) -> (\"completed\",Just (jsonText r),Nothing)\n        Right (Left (s,c)) -> (s,Nothing,Just c)\n        Left _ -> (\"unknown\",Nothing,Just \"provider_outcome_unknown\")\n  void (Pool.use pool (HS.statement (account,request_id req,st,val,code) settleStmt))\n\ncallProvider :: H.Manager -> ModelRequest -> String -> BS.ByteString -> IO (Either (Text,Text) ProviderResult)\ncallProvider mgr req endpoint secret = do\n  let payload=object [\"model\" .= model req,\"instructions\" .= instructions,\"input\" .= jsonText (input req),\n        \"store\" .= False,\"max_output_tokens\" .= (2048::Int),\n        \"text\" .= object [\"format\" .= object [\"type\" .= (\"json_schema\"::Text),\"name\" .= (\"silverctrl_intelligence\"::Text),\"strict\" .= True,\"schema\" .= outputSchema]]]\n  response <- postJson mgr endpoint [(\"Authorization\",\"Bearer \"<>secret),(\"X-Client-Request-Id\",encodeUtf8 (U.toText (request_id req)))] (70*1000000) 1048576 payload\n  pure $ case response of\n    Right (HttpReply 200 body) -> case eitherDecodeStrict' body >>= parseEither parseProvider of\n      Right r | validateProvider req r -> Right r\n      _ -> Left (\"failed\",\"provider_response_invalid_or_refused\")\n    Right (HttpReply status _) | status `elem` [400,401,403,404,422] -> Left (\"failed\",\"provider_request_rejected\")\n    _ -> Left (\"unknown\",\"provider_outcome_unknown\")\n\n\n"),
  ("src/Service/StructuredOpenAI.hs", Region "reserveStmt ::" "expireStmt ::" "reserveStmt :: Statement (Int32,UUID,Text,Int64,UUID,Text) (Maybe UUID)\nreserveStmt = [maybeStatement|\n insert into sc_structured_request(account_fk,request_id,request_body,resource_grant_fk,resource_snapshot)\n select account_fk,$2::uuid,($3::text)::jsonb,grant_uid,description\n from ais_resource_description\n where account_fk=$1::int4 and grant_uid=$4::int8 and account_eid=$5::uuid\n   and description=($6::text)::jsonb\n on conflict (request_id) do nothing returning request_id::uuid\n |]\n"),
  ("src/Service/StructuredOpenAI.hs", Replace "      inserted <- db pool reserveStmt (who.uid,request_id req,jsonText raw)" "      inserted <- db pool reserveStmt (who.uid,request_id req,jsonText raw,ar.grantUid,who.eid,jsonText ar.resource)"),
  ("test/Spec.hs", Replace "import Service.Types\n" "import Service.Types\nimport qualified AISExp01Spec as Exp01\n"),
  ("test/Spec.hs", Replace "  assert \"unpersisted asset rejected\" (case planResult [AssetSR (asset { Ast.uid = Nothing })] of Left _ -> True; _ -> False)" "  assert \"unpersisted asset rejected\" (case planResult [AssetSR (asset { Ast.uid = Nothing })] of Left _ -> True; _ -> False)\n  Exp01.runTests"),
  ("package.yaml", Replace "- ci/integrate_sc05.hs" "- ci/integrate_sc05.hs\n- ci/integrate_ais_exp01.hs\n- Support/002_ais_resource_catalogue.sql\n- Support/ais01_register_resource.sql\n- Support/ais01_bootstrap_openai.sql\n- Support/ais01_register_provider_account.sql\n- Support/ais01_create_user.sql\n- Support/ais01_grant.sql\n- Support/ais01_revoke_user.sql\n- Support/ais01_inspect.sql\n- Support/tests/ais01_catalogue.sql")
  ]

copies :: [FilePath]
copies = ["src/Service/Catalog.hs", "src/Service/Authorization.hs", "test/AISExp01Spec.hs",
  "Support/002_ais_resource_catalogue.sql", "Support/ais01_register_resource.sql", "Support/ais01_bootstrap_openai.sql",
  "Support/ais01_register_provider_account.sql", "Support/ais01_create_user.sql", "Support/ais01_grant.sql", "Support/ais01_revoke_user.sql",
  "Support/ais01_inspect.sql", "Support/tests/ais01_catalogue.sql", "ci/integrate_ais_exp01.hs"]

applyEdit :: FilePath -> T.Text -> Edit -> IO T.Text
applyEdit p s (Replace old new)
  | T.count old s == 1 = pure (T.replace old new s)
  | otherwise = die ("Missing or ambiguous anchor in " ++ p ++ ": " ++ T.unpack (T.take 100 old))
applyEdit p s (Region start end new)
  | T.count start s /= 1 || T.count end s /= 1 = die ("Missing or ambiguous region in " ++ p ++ ": " ++ T.unpack start)
  | otherwise = let { (before, rest) = T.breakOn start s; (removed, after) = T.breakOn end rest }
                in if T.null after || T.null removed then die ("Invalid region in " ++ p)
                   else pure (before <> new <> after)

unique :: Eq a => [a] -> [a]
unique [] = []
unique (x:xs) = x : unique (filter (/=x) xs)

main :: IO ()
main = do
  args <- getArgs
  (target,mode) <- case args of
    [r,m] | m `elem` ["--check","--apply"] -> (,) <$> makeAbsolute r <*> pure m
    _ -> die "usage: runghc ci/integrate_ais_exp01.hs AISERVER_ROOT --check|--apply"
  ok <- doesFileExist (target </> "app/Main.hs")
  unless ok (die "Expected AI Server source tree")
  here <- makeAbsolute "."
  unless (here /= target) (die "Run from extracted AIS-EXP-01 package, not target")
  changes <- forM (unique (map fst edits)) $ \p -> do
    old <- BS.readFile (target </> p)
    s <- either (const (die ("Invalid UTF-8 in " ++ p))) pure (E.decodeUtf8' old)
    new <- foldM (applyEdit p) s [e | (q,e) <- edits, p==q]
    pure (p,Just old,E.encodeUtf8 new)
  added <- forM copies $ \p -> do
    present <- doesPathExist (target </> p)
    when present (die ("Refusing to overwrite existing file: " ++ p))
    new <- BS.readFile p
    pure (p,Nothing,new)
  let plan = changes ++ added
  forM_ plan $ \(p,_,_) -> putStrLn p
  when (mode=="--apply") $ do
    forM_ plan $ \(p,old,_) -> do
      exists <- doesFileExist (target </> p)
      now <- if exists then Just <$> BS.readFile (target </> p) else pure Nothing
      unless (now==old) (die ("Destination changed: " ++ p))
    forM_ plan $ \(p,_,new) -> do
      createDirectoryIfMissing True (takeDirectory (target </> p))
      BS.writeFile (target </> p) new
  putStrLn (show (length plan) ++ if mode=="--apply" then " files installed; regenerate Cabal and apply SQL migration" else " files planned; no files changed")
