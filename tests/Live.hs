{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.Exception (try)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy.Char8 qualified as L8
import Data.Function ((&))
import Data.List (isPrefixOf)
import Data.String (fromString)
import Data.CaseInsensitive qualified as CI
import Data.ByteString qualified as B
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Proxy (Proxy (..))
import Network.HTTP.Client qualified as NH
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Status qualified as HS
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Test.Hspec
import Control.Monad (when)

import GenAI.Client hiding (mkTextPrompt, mimeType)

apiKeyParam :: String -> (BC.ByteString, Maybe BC.ByteString)
apiKeyParam key = ("key", Just (BC.pack key))

mkGenerateContentTextPrompt :: String -> GenerateContentRequest
mkGenerateContentTextPrompt prompt =
  mkGenerateContentRequest
    { generateContentRequestContents = Just [content]
    }
  where
    content = mkContent {contentParts = Just [mkPart {partText = Just (fromString prompt)}]}

normalizeModelResourceName :: String -> String
normalizeModelResourceName m
  | "models/" `isPrefixOf` m = m
  | otherwise = "models/" <> m

normalizeModelId :: String -> String
normalizeModelId m
  | "models/" `isPrefixOf` m = drop (length ("models/" :: String)) m
  | otherwise = m

expectRight :: Either MimeError a -> (a -> IO ()) -> IO ()
expectRight result handle =
  case result of
    Left (MimeError msg resp) ->
      expectationFailure (msg <> "\n" <> L8.unpack (NH.responseBody resp))
    Right ok -> handle ok

dispatchMimeWithTimeout'
  :: forall req contentType res accept.
     (Produces req accept, MimeUnrender accept res, MimeType contentType)
  => Int
  -> NH.Manager
  -> GenAIClientConfig
  -> ClientRequest req contentType res accept
  -> IO (Either MimeError res)
dispatchMimeWithTimeout' timeoutSeconds manager config request = do
  initReq <- _toInitRequest config request
  let initReq' =
        modifyInitRequest initReq $ \r ->
          r
            { NH.responseTimeout =
                NH.responseTimeoutMicro (timeoutSeconds * 1000 * 1000)
            }
  httpResponse <- dispatchInitUnsafe manager config initReq'
  let statusCode = HS.statusCode (NH.responseStatus httpResponse)
  if statusCode >= 400 && statusCode < 600
    then do
      let s = "error statusCode: " <> show statusCode
      pure (Left (MimeError s httpResponse))
    else case mimeUnrender (Proxy :: Proxy accept) (NH.responseBody httpResponse) of
      Left s -> pure (Left (MimeError s httpResponse))
      Right r -> pure (Right r)

main :: IO ()
main = hspec $ do
  describe "Live API" $ do
    it "listModels succeeds" $ do
      mKey <- lookupEnv "GEMINI_API_KEY"
      printModels <- fmap (== Just "1") (lookupEnv "GEMINI_PRINT_MODELS")
      case mKey of
        Nothing -> pendingWith "Set GEMINI_API_KEY to run live tests"
        Just key -> do
          config <- newConfig
          manager <- newTlsManager
          let req =
                generativelanguageModelsList
                  & flip addQuery [apiKeyParam key]
          result <- dispatchMime' manager config req
          expectRight result $ \ListModelsResponse {..} ->
              case listModelsResponseModels of
                Nothing -> expectationFailure "Expected at least one model"
                Just models -> do
                  models `shouldSatisfy` (not . null)
                  if printModels
                    then mapM_ (putStrLn . show . modelName) models
                    else pure ()

    it "generateContent returns at least one candidate" $ do
      mKey <- lookupEnv "GEMINI_API_KEY"
      model <- fmap (maybe "gemini-2.0-flash-001" id) (lookupEnv "GEMINI_MODEL")
      case mKey of
        Nothing -> pendingWith "Set GEMINI_API_KEY to run live tests"
        Just key -> do
          config <- newConfig
          manager <- newTlsManager
          let body =
                (mkGenerateContentTextPrompt "Say hello in one short sentence.")
                  { generateContentRequestModel = Just (fromString (normalizeModelResourceName model))
                  }
          let req =
                generativelanguageModelsGenerateContent
                  (ModelsId (fromString (normalizeModelId model)))
                  & flip setBodyParam body
                  & flip addQuery [apiKeyParam key]
          result <- dispatchMime' manager config req
          expectRight result $ \GenerateContentResponse {..} ->
              generateContentResponseCandidates `shouldSatisfy` maybe False (not . null)

    it "multimodal: identifies Haskell logo" $ do
      mKey <- lookupEnv "GEMINI_API_KEY"
      mModel <- lookupEnv "GEMINI_IMAGE_MODEL"
      mUrl <- lookupEnv "HASKELL_LOGO_URL"
      timeoutSeconds <-
        fmap
          (\m -> maybe 120 id (m >>= readMaybe))
          (lookupEnv "GEMINI_HTTP_TIMEOUT_SECONDS")
      printResponse <- fmap (== Just "1") (lookupEnv "GEMINI_PRINT_MULTIMODAL_RESPONSE")
      case mKey of
        Nothing -> pendingWith "Set GEMINI_API_KEY to run live tests"
        Just key -> do
          let model = maybe "gemini-3-pro-image-preview" id mModel
          let url =
                maybe
                  "https://avatars.githubusercontent.com/u/2301339?s=420&v=4"
                  id
                  mUrl

          config <- newConfig
          manager <- newTlsManager

          imgReq <- NH.parseRequest url
          imgResp <-
            NH.httpLbs
              ( imgReq
                  { NH.requestHeaders =
                      [ ("User-Agent", "haskell-google-genai-client-live-test")
                      , ("Accept", "image/*")
                      , ("Accept-Encoding", "identity")
                      ]
                  }
              )
              manager
          HS.statusCode (NH.responseStatus imgResp) `shouldBe` 200
          let contentTypeHeader =
                lookup (CI.mk ("Content-Type" :: B.ByteString)) (NH.responseHeaders imgResp)
          let mimeType =
                maybe "image/png" (B.takeWhile (/= 59)) contentTypeHeader
          let mimeTypeText = TE.decodeUtf8 mimeType
          T.isPrefixOf "image/" (T.toLower mimeTypeText)
            `shouldBe` True
          let imgBytes = imgResp & NH.responseBody

          let imgPart =
                mkPart
                  { partInlineData =
                      Just
                        (mkBlob
                          { blobMimeType = Just mimeTypeText
                          , blobData = Just (ByteArray imgBytes)
                          })
                  }
          let textPart =
                mkPart
                  { partText =
                      Just
                        (T.intercalate
                          "\n"
                          [ "You will be shown a programming language logo."
                          , "Which language is it? Choose exactly one of: Haskell, OCaml, Scala, Rust."
                          , "Reply with just the language name."
                          ])
                  }
          let content = mkContent {contentRole = Just "user", contentParts = Just [imgPart, textPart]}
          let body =
                mkGenerateContentRequest
                  { generateContentRequestModel = Just (fromString (normalizeModelResourceName model))
                  , generateContentRequestContents = Just [content]
                  , generateContentRequestGenerationConfig =
                      Just (mkGenerationConfig {generationConfigTemperature = Just 0})
                  }

          let req =
                generativelanguageModelsGenerateContent
                  (ModelsId (fromString (normalizeModelId model)))
                  & flip setBodyParam body
                  & flip addQuery [apiKeyParam key]

          httpResult <- try (dispatchMimeWithTimeout' timeoutSeconds manager config req)
          case httpResult of
            Left (NH.HttpExceptionRequest _ NH.ResponseTimeout) ->
              expectationFailure ("Gemini request timed out after " <> show timeoutSeconds <> "s")
            Left _ ->
              expectationFailure "HTTP exception calling Gemini API"
            Right result -> expectRight result $ \GenerateContentResponse {..} -> do
              let texts =
                    [ t
                    | Just candidates <- [generateContentResponseCandidates]
                    , Candidate {candidateContent = Just Content {contentParts = Just parts}} <- candidates
                    , Part {partText = Just t} <- parts
                    ]
              let combined = T.toLower (T.intercalate " " texts)
              when printResponse $ do
                putStrLn "Multimodal response text parts:"
                mapM_ (putStrLn . T.unpack) texts

              if T.isInfixOf "haskell" combined
                then pure ()
                else
                  expectationFailure
                    ( "Expected response to mention 'haskell'.\n"
                        <> "Combined: "
                        <> T.unpack combined
                        <> "\nParts: "
                        <> show texts
                    )
