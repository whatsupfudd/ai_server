module AISExp01Spec (runTests) where
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.UUID (UUID)
import qualified Data.UUID as U
import qualified Api.RequestTypes as Rq
import Service.Catalog
import Service.Authorization

assert :: String -> Bool -> IO ()
assert label True = putStrLn ("PASS AIS-EXP-01 " <> label)
assert label False = fail ("FAIL AIS-EXP-01 " <> label)

uuid :: String -> UUID
uuid s = maybe (error "test UUID") id (U.fromString s)

g1,g2,d1,d2,f1 :: UUID
g1 = uuid "00000000-0000-4000-8000-000000000001"
g2 = uuid "00000000-0000-4000-8000-000000000002"
d1 = uuid "00000000-0000-4000-8000-000000000003"
d2 = uuid "00000000-0000-4000-8000-000000000004"
f1 = uuid "00000000-0000-4000-8000-000000000005"

sample :: Resource
sample = Resource g1 d1 d2 f1 g2 "anthropic" "message" "Anthropic" "example" "rev1" "example-model" "legacy.anthropic" "" "text-generation" (A.object []) (Just 200) "test-account"

runTests :: IO ()
runTests = do
  let none = Selector Nothing Nothing Nothing
      second = sample { grantId = g2, deploymentId = d2, wireModel = "other-model" }
      sameModel = sample { grantId = g2 }
      req = Rq.InvokeRequest f1 Nothing (A.object []) (A.String "hello") [] []
  assert "no grant denied" (chooseResource none [] == Left ResourceUnavailable)
  assert "unique implicit grant" (chooseResource none [sample] == Right sample)
  assert "ambiguous implicit selection denied" (chooseResource none [sample,second] == Left AmbiguousResource)
  assert "explicit deployment" (chooseResource (Selector Nothing (Just d2) Nothing) [sample,second] == Right second)
  assert "explicit wire model" (chooseResource (Selector Nothing Nothing (Just "other-model")) [sample,second] == Right second)
  assert "same model different account needs explicit grant" (chooseResource (Selector Nothing (Just d1) (Just "example-model")) [sample,sameModel] == Left AmbiguousResource)
  assert "explicit grant selects account" (chooseResource (Selector (Just g2) Nothing Nothing) [sample,sameModel] == Right sameModel)
  assert "conflicting selectors rejected" (chooseResource (Selector (Just g1) (Just d2) Nothing) [sample,second] == Left ResourceUnavailable)
  assert "invalid selector shape" (parseSelector (A.object ["deployment" A..= (23::Int)]) == Left InvalidSelection)
  assert "resource codec roundtrip" (A.fromJSON (A.toJSON sample) == A.Success sample)
  case prepareLegacy sample req of
    Right prepared -> case prepared.parametersIR of
      A.Object o -> do
        assert "model pinned" (KM.lookup "model" o == Just (A.String "example-model"))
        assert "default cap enforced" (KM.lookup "max_tokens" o == Just (A.String "200"))
      _ -> fail "invalid prepared parameters"
    Left e -> fail (show e)
  let large = req { Rq.parametersIR = A.object ["max_tokens" A..= ("201"::String)] }
  assert "over-budget max_tokens rejected" (prepareLegacy sample large == Left InvalidSelection)
  assert "unsupported media input rejected" (prepareLegacy sample (req { Rq.files = [d1] }) == Left InvalidSelection)
  assert "no generic OpenAI in EXP-01" (prepareLegacy (sample {provider="openai",protocol="openai.responses"}) req == Left ResourceUnavailable)
  assert "fixed legacy model mismatch rejected" (prepareLegacy (sample {provider="flux",protocol="legacy.flux",functionLabel="text_to_image"}) req == Left ResourceUnavailable)
