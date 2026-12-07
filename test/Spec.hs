module Main where

import qualified Control.Exception as E
import qualified Data.Aeson as Ae
import qualified Data.Aeson.KeyMap as Km
import qualified Data.ByteString as Bs
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Text.Encoding as Te
import qualified Data.Vector as Vc
import qualified Data.UUID as Uu
import qualified Assets.Types as Ast
import Service.Http
import Service.Result
import Service.Types
import qualified AISExp01Spec as Exp01

assert :: String -> Bool -> IO ()
assert label ok = if ok then putStrLn ("PASS " <> label) else fail ("FAIL " <> label)

reader :: [Bs.ByteString] -> IO (IO Bs.ByteString)
reader chunks = do
  ref <- newIORef chunks
  pure $ atomicModifyIORef' ref $ \xs -> case xs of
    [] -> ([], Bs.empty)
    x:rest -> (rest, x)

main :: IO ()
main = do
  r1 <- reader ["ab", "cd"]
  boundedRead 4 r1 >>= assert "read exact bound" . (== Just "abcd")
  r2 <- reader ["ab", "cde"]
  boundedRead 4 r2 >>= assert "read rejects overflow" . (== Nothing)
  r3 <- reader []
  boundedRead 0 r3 >>= assert "empty body" . (== Just "")
  sync <- trySync (ioError (userError "secret") :: IO ())
  assert "synchronous exception caught" (case sync of Left _ -> True; _ -> False)
  async <- E.try (trySync (E.throwIO E.ThreadKilled :: IO ()))
  assert "asynchronous cancellation propagates" (case async of Left E.ThreadKilled -> True; _ -> False)
  assert "empty result rejected" (case planResult [] of Left _ -> True; _ -> False)
  let key = "test-secret-never-print"
      ctx = ServiceContext {
          label = "private", serviceD = error "not evaluated", functionD = error "not evaluated"
        , apiKey = key, dbPool = error "not evaluated", s3Conn = Nothing
        , httpManager = error "not evaluated" }
  assert "context Show redacts key" (not ("test-secret" `isInfixOf` show ctx))
  let v = Ae.object ["answer" Ae..= (42 :: Int)]
  assert "legacy single text unchanged" (planResult [TextReplySR PlainTextRK "abc"] == Right (StoredResult 1 (Just "abc") Vc.empty))
  case planResult [ComplexReplySR v] of
    Right stored -> do
      assert "structured response kind" (stored.kind == 2)
      assert "structured JSON preserved" ((stored.content >>= Ae.decodeStrict' . Te.encodeUtf8) == Just v)
    Left _ -> fail "structured result lost"
  let asset = Ast.Asset { Ast.name = Nothing, Ast.uid = Just 7, Ast.eid = Uu.nil
          , Ast.description = Nothing, Ast.contentType = "image/png", Ast.size = 3
          , Ast.version = 1, Ast.notes = Nothing }
  assert "single asset unchanged" (planResult [AssetSR asset] == Right (StoredResult 5 Nothing (Vc.singleton 7)))
  case planResult [TextReplySR PlainTextRK "first", AssetSR asset, ComplexReplySR v] of
    Right stored -> do
      assert "asset links retained" (stored.assetIds == Vc.singleton 7)
      case stored.content >>= Ae.decodeStrict' . Te.encodeUtf8 of
        Just (Ae.Object o) -> case Km.lookup "parts" o of
          Just (Ae.Array parts) -> do
            let kind (Ae.Object p) = Km.lookup "type" p
                kind _ = Nothing
            assert "ordered mixed output" (map kind (Vc.toList parts) == map (Just . Ae.String) ["text", "asset", "json"])
          _ -> fail "missing ordered parts"
        _ -> fail "invalid result envelope"
    Left _ -> fail "mixed result lost"
  assert "unpersisted asset rejected" (case planResult [AssetSR (asset { Ast.uid = Nothing })] of Left _ -> True; _ -> False)
  Exp01.runTests
