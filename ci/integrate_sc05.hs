#!/usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- Run from extracted companion/ai_server directory. No Git, DB or network operations.
module Main where
import Control.Monad (forM,forM_,unless,when)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import Data.List (sort)
import System.Directory
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath

edits :: [(FilePath,[(T.Text,T.Text)])]
edits =
  [ ("src/Routing/ClientR.hs",
      [("import Data.ByteString (ByteString)","import Data.ByteString (ByteString)\nimport qualified Data.Aeson as Ae"),
       ("  getResource :: route :- \"resource\" :> ReqBody '[JSON] Rq.ResourceRequest :> Post '[JSON] Rr.InvokeResponse","  getResource :: route :- \"resource\" :> ReqBody '[JSON] Rq.ResourceRequest :> Post '[JSON] Rr.InvokeResponse\n  , structured :: route :- \"structured\" :> ReqBody '[JSON] Ae.Value :> Post '[JSON] Ae.Value")])
  , ("src/Routing/ClientH.hs",
      [("import qualified Service.Opers as Ops","import qualified Service.Opers as Ops\nimport qualified Service.StructuredOpenAI as SO"),
       ("    getResource = getResourceHandler authResult","    getResource = getResourceHandler authResult\n    , structured = SO.structuredHandler authResult")])
  , ("src/Api/Types.hs",
      [("  | InternalErrorAE Text","  | InternalErrorAE Text\n  | StructuredBadRequestAE Text\n  | StructuredConflictAE Text"),
       ("    InternalErrorAE msg -> err500 { errBody = Lbs.fromStrict . encodeUtf8 $ msg }","    InternalErrorAE msg -> err500 { errBody = Lbs.fromStrict . encodeUtf8 $ msg }\n    StructuredBadRequestAE msg -> err400 { errBody = Lbs.fromStrict . encodeUtf8 $ msg }\n    StructuredConflictAE msg -> err409 { errBody = Lbs.fromStrict . encodeUtf8 $ msg }")])
  , ("package.yaml",
      [("- CHANGELOG.md","- CHANGELOG.md\n- Support/001_sc_structured_request.sql\n- Support/register_structured_function.sql\n- ci/integrate_sc05.hs")])
  ]

applyEdit :: FilePath -> T.Text -> (T.Text,T.Text) -> IO T.Text
applyEdit path body (old,new)
  | T.count old body /= 1 = die ("Missing or ambiguous baseline anchor in " ++ path ++ ": " ++ T.unpack old)
  | otherwise = pure (T.replace old new body)

walk :: FilePath -> IO [FilePath]
walk root = do
  names <- sort <$> listDirectory root
  fmap concat $ forM names $ \n -> do
    let p = root </> n
    directory <- doesDirectoryExist p
    if directory then walk p else pure [p]

main :: IO ()
main = do
  args <- getArgs
  (repo,mode) <- case args of
    [r,m] | m `elem` ["--check","--apply"] -> (,) <$> makeAbsolute r <*> pure m
    _ -> die "usage: runghc ci/integrate_sc05.hs CHECKOUT --check|--apply"
  exists <- doesFileExist "Support/001_sc_structured_request.sql"
  unless exists (die "Run from extracted companion/ai_server directory")
  ok <- doesFileExist (repo </> "app/Main.hs")
  unless ok (die "Expected AI Server source tree")
  patched <- forM edits $ \(p,changes) -> do
    old <- BS.readFile (repo </> p)
    decoded <- either (die . show) pure (E.decodeUtf8' old)
    updated <- foldEdits p decoded changes
    pure (p,Just old,E.encodeUtf8 updated)
  paths <- concat <$> mapM walk ["src","Support","ci"]
  let replaceAllowed = []
  copies <- forM paths $ \p -> do
    present <- doesFileExist (repo </> p)
    when (present && p `notElem` replaceAllowed) (die ("Unexpected existing file: "++p))
    old <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
    new <- BS.readFile p
    pure (p,old,new)
  let changes = patched ++ copies
  forM_ changes $ \(p,_,_) -> putStrLn p
  when (mode=="--apply") $ do
    forM_ changes $ \(p,old,_) -> do
      present <- doesFileExist (repo </> p)
      now <- if present then Just <$> BS.readFile (repo </> p) else pure Nothing
      unless (now==old) (die ("Destination changed during preflight: "++p))
    forM_ changes $ \(p,_,new) -> do
      createDirectoryIfMissing True (takeDirectory (repo </> p))
      BS.writeFile (repo </> p) new
  putStrLn (show (length changes) ++ " files " ++ if mode=="--apply" then "installed; regenerate Cabal; apply AI Server migration" else "planned; no files changed")
 where
  foldEdits _ body [] = pure body
  foldEdits path body (e:es) = applyEdit path body e >>= \b -> foldEdits path b es
