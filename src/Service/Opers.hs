module Service.Opers where

import Control.Concurrent (forkIO)
import Control.Monad (void)
import Data.Map (Map)
import Data.Text (Text, toLower)
import qualified Data.Text.Encoding as Te
import qualified Data.Vector as Vc
import Data.UUID (UUID)
import qualified Data.Map as Mp
import Hasql.Pool (Pool)
import qualified Network.HTTP.Client as Hc

import qualified Api.RequestTypes as Rq
import qualified Api.ResponseTypes as Rr
import qualified Api.Types as At
import qualified Assets.Types as Ast
import qualified DB.Opers as Db
import qualified Service.DbOps as Sdb
import qualified Service.Anthropic as Ant
import qualified Service.GoogleAI as Gai
import qualified Service.ElevenLabs as XiL
import qualified Service.FishAudio as Fia
import qualified Service.Flux as Flx
import Service.Http (trySync)
import Service.Result (StoredResult(..), planResult)
import Service.Types

processInvocation :: At.AppEnv -> At.ClientInfo -> Rq.InvokeRequest
  -> IO (Either String Rr.InvokeResponse)
processInvocation appEnv clientInfo request = do
  rez <- Db.serializeInvocation appEnv.pgPool_Ctxt clientInfo.uid request Nothing
  case rez of
    Left _ -> pure (Left "request persistence failed")
    Right tranz -> do
      -- Do not expose SQL errors, credentials or provider payloads.
      context <- trySync $ buildServiceContext appEnv.serviceDefs_Ctxt
        appEnv.pgPool_Ctxt appEnv.s3Storage_Ctxt appEnv.httpManager_Ctxt request.function
      case context of
        Left _ -> recordFailure appEnv.pgPool_Ctxt tranz "context resolution failed"
        Right (Left _) -> recordFailure appEnv.pgPool_Ctxt tranz "service unavailable"
        Right (Right srvCtxt) -> do
          launched <- trySync $ forkIO (runInvocation srvCtxt request tranz)
          case launched of
            Left _ -> recordFailure appEnv.pgPool_Ctxt tranz "worker launch failed"
            Right _ -> pure (Right tranz)

-- Keep the original public helper, used by the legacy service registry.
findServiceForFunction :: Map Text TopDescription -> UUID
  -> Maybe (TopDescription, FunctionDescription)
findServiceForFunction descriptions fctID = findDesc (Mp.elems descriptions)
  where
  findDesc :: [TopDescription] -> Maybe (TopDescription, FunctionDescription)
  findDesc [] = Nothing
  findDesc (d:ds) = case Vc.find (\f -> f.eid == fctID) d.functions of
    Nothing -> findDesc ds
    Just f -> Just (d, f)

buildServiceContext :: Map Text TopDescription -> Pool -> Maybe Ast.S3Conn
  -> Hc.Manager -> UUID -> IO (Either String ServiceContext)
buildServiceContext descriptions dbPool s3Conn manager targetFct =
  case findServiceForFunction descriptions targetFct of
    Nothing -> pure (Left "unknown function")
    Just (serviceD, functionD) -> do
      -- LEGACY ONLY: AIS-EXP-01 replaces this with user/resource grants.
      -- Do not enable a shared commercial deployment on this path yet.
      auth <- Sdb.getAuthForServiceID dbPool serviceD.id "-system"
      pure $ case auth of
        Right (Just (label, secret, 1)) -> Right ServiceContext {
              label = label, serviceD = serviceD, functionD = functionD
            , apiKey = Te.encodeUtf8 secret, dbPool = dbPool
            , s3Conn = s3Conn, httpManager = manager
            }
        _ -> Left "no supported active credential"

recordFailure :: Pool -> Rr.InvokeResponse -> Text -> IO (Either String Rr.InvokeResponse)
recordFailure pool tranz note = do
  rez <- trySync (Db.endTransaction pool tranz (Db.FailedTS note))
  case rez of
    Right (Right _) -> pure (Right tranz)
    _ -> do
      putStrLn "@[recordFailure] could not persist terminal failure"
      pure (Left "request terminal state could not be persisted")

-- Kept as a compatibility entry point. AIS-EXP-04 owns bounded scheduling.
spanInvocation :: ServiceContext -> Rq.InvokeRequest -> Rr.InvokeResponse -> IO ()
spanInvocation ctx req tranz = void $ forkIO (runInvocation ctx req tranz)

runInvocation :: ServiceContext -> Rq.InvokeRequest -> Rr.InvokeResponse -> IO ()
runInvocation ctx req tranz = do
  result <- trySync $ do
    response <- dispatch ctx req tranz
    case response >>= planResult of
      Left _ -> pure (Left "provider or result validation failed")
      Right stored -> do
        saved <- Db.commitInvocationResult ctx.dbPool tranz stored.kind stored.content stored.assetIds
        pure $ case saved of
          Left _ -> Left "result persistence failed"
          Right _ -> Right ()
  case result of
    Left _ -> void $ recordFailure ctx.dbPool tranz "execution exception; submission may be uncertain"
    Right (Left note) -> void $ recordFailure ctx.dbPool tranz note
    Right (Right ()) -> pure ()

dispatch :: ServiceContext -> Rq.InvokeRequest -> Rr.InvokeResponse
  -> IO (Either String [ServiceResult])
dispatch ctx req tranz
  | requiresStorage ctx, Nothing <- ctx.s3Conn = pure (Left "asset storage unavailable")
  | otherwise = case toLower ctx.serviceD.name of
      "anthropic" -> Ant.spanInvocation ctx req tranz
      "googleai" -> Gai.spanInvocation ctx req tranz
      "elevenlabs" -> XiL.spanInvocation ctx req tranz
      "fishaudio" -> Fia.spanInvocation ctx req tranz
      "flux" -> Flx.spanInvocation ctx req tranz
      _ -> pure (Left "provider not implemented")

requiresStorage :: ServiceContext -> Bool
requiresStorage ctx = ctx.functionD.label `elem`
  ["text_to_image", "edit_image", "text_to_speech", "text_to_video"]

replyKindToDbKind :: ReplyKind -> Db.ResponseKind
replyKindToDbKind PlainTextRK = Db.PlainTextRK
replyKindToDbKind JsonRK = Db.JsonRK
replyKindToDbKind Base64RK = Db.Base64RK
replyKindToDbKind MarkdownRK = Db.MarkdownRK
