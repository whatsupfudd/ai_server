module Service.Result (StoredResult(..), planResult) where

import qualified Data.Aeson as Ae
import qualified Data.ByteString.Lazy as Lbs
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text.Encoding as Te
import qualified Data.Vector as Vc
import qualified Assets.Types as Ast
import Service.Types

-- Single legacy row stays wire-compatible; heterogeneous output is one JSON
-- envelope. Asset foreign keys are committed alongside that row.
data StoredResult = StoredResult {
    kind :: Int32
  , content :: Maybe Text
  , assetIds :: Vc.Vector Int32
  } deriving (Eq, Show)

planResult :: [ServiceResult] -> Either String StoredResult
planResult [] = Left "empty provider result"
planResult [TextReplySR k t] = Right (StoredResult (kindOf k) (Just t) Vc.empty)
planResult [ComplexReplySR v] = Right (StoredResult 2 (Just (jsonText v)) Vc.empty)
planResult [AssetSR asset] = do
  ident <- assetId asset
  Right (StoredResult 5 Nothing (Vc.singleton ident))
planResult rs = do
  ids <- traverse assetId [a | AssetSR a <- rs]
  let envelope = Ae.object ["version" Ae..= (1 :: Int), "parts" Ae..= map part rs]
  Right (StoredResult 2 (Just (jsonText envelope)) (Vc.fromList ids))
  where
  part (TextReplySR k t) = Ae.object ["type" Ae..= ("text" :: Text), "format" Ae..= formatOf k, "content" Ae..= t]
  part (ComplexReplySR v) = Ae.object ["type" Ae..= ("json" :: Text), "content" Ae..= v]
  part (AssetSR a) = Ae.object ["type" Ae..= ("asset" :: Text), "assetEId" Ae..= a.eid,
                              "size" Ae..= a.size, "mediaType" Ae..= a.contentType]

assetId :: Ast.Asset -> Either String Int32
assetId a = maybe (Left "asset not persisted") Right a.uid

jsonText :: Ae.Value -> Text
jsonText = Te.decodeUtf8 . Lbs.toStrict . Ae.encode

kindOf :: ReplyKind -> Int32
kindOf PlainTextRK = 1
kindOf JsonRK = 2
kindOf Base64RK = 3
kindOf MarkdownRK = 4

formatOf :: ReplyKind -> Text
formatOf PlainTextRK = "plain"
formatOf JsonRK = "json"
formatOf Base64RK = "base64"
formatOf MarkdownRK = "markdown"
