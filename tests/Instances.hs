{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -fno-warn-unused-imports -fno-warn-unused-matches #-}

module Instances where

import GenAI.Client.Model
import GenAI.Client.Core

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.HashMap.Strict as HM
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Time as TI
import qualified Data.Vector as V
import Data.String (fromString)

import Control.Monad
import Data.Char (isSpace)
import Data.List (sort)
import Test.QuickCheck

import ApproxEq

instance Arbitrary T.Text where
  arbitrary = T.pack <$> arbitrary

instance Arbitrary TI.Day where
  arbitrary = TI.ModifiedJulianDay . (2000 +) <$> arbitrary
  shrink = (TI.ModifiedJulianDay <$>) . shrink . TI.toModifiedJulianDay

instance Arbitrary TI.UTCTime where
  arbitrary =
    TI.UTCTime <$> arbitrary <*> (TI.secondsToDiffTime <$> choose (0, 86401))

instance Arbitrary BL.ByteString where
    arbitrary = BL.pack <$> arbitrary
    shrink xs = BL.pack <$> shrink (BL.unpack xs)

instance Arbitrary ByteArray where
    arbitrary = ByteArray <$> arbitrary
    shrink (ByteArray xs) = ByteArray <$> shrink xs

instance Arbitrary Binary where
    arbitrary = Binary <$> arbitrary
    shrink (Binary xs) = Binary <$> shrink xs

instance Arbitrary DateTime where
    arbitrary = DateTime <$> arbitrary
    shrink (DateTime xs) = DateTime <$> shrink xs

instance Arbitrary Date where
    arbitrary = Date <$> arbitrary
    shrink (Date xs) = Date <$> shrink xs

#if MIN_VERSION_aeson(2,0,0)
#else
-- | A naive Arbitrary instance for A.Value:
instance Arbitrary A.Value where
  arbitrary = arbitraryValue
#endif

arbitraryValue :: Gen A.Value
arbitraryValue =
  frequency [(3, simpleTypes), (1, arrayTypes), (1, objectTypes)]
    where
      simpleTypes :: Gen A.Value
      simpleTypes =
        frequency
          [ (1, return A.Null)
          , (2, liftM A.Bool (arbitrary :: Gen Bool))
          , (2, liftM (A.Number . fromIntegral) (arbitrary :: Gen Int))
          , (2, liftM (A.String . T.pack) (arbitrary :: Gen String))
          ]
      mapF (k, v) = (fromString k, v)
      simpleAndArrays = frequency [(1, sized sizedArray), (4, simpleTypes)]
      arrayTypes = sized sizedArray
      objectTypes = sized sizedObject
      sizedArray n = liftM (A.Array . V.fromList) $ replicateM n simpleTypes
      sizedObject n =
        liftM (A.object . map mapF) $
        replicateM n $ (,) <$> (arbitrary :: Gen String) <*> simpleAndArrays

-- | Checks if a given list has no duplicates in _O(n log n)_.
hasNoDups
  :: (Ord a)
  => [a] -> Bool
hasNoDups = go Set.empty
  where
    go _ [] = True
    go s (x:xs)
      | s' <- Set.insert x s
      , Set.size s' > Set.size s = go s' xs
      | otherwise = False

instance ApproxEq TI.Day where
  (=~) = (==)

arbitraryReduced :: Arbitrary a => Int -> Gen a
arbitraryReduced n = resize (n `div` 2) arbitrary

arbitraryReducedMaybe :: Arbitrary a => Int -> Gen (Maybe a)
arbitraryReducedMaybe 0 = elements [Nothing]
arbitraryReducedMaybe n = arbitraryReduced n

arbitraryReducedMaybeValue :: Int -> Gen (Maybe A.Value)
arbitraryReducedMaybeValue 0 = elements [Nothing]
arbitraryReducedMaybeValue n = do
  generated <- arbitraryReduced n
  if generated == Just A.Null
    then return Nothing
    else return generated

-- * Models

instance Arbitrary AsyncBatchEmbedContentRequest where
  arbitrary = sized genAsyncBatchEmbedContentRequest

genAsyncBatchEmbedContentRequest :: Int -> Gen AsyncBatchEmbedContentRequest
genAsyncBatchEmbedContentRequest n =
  AsyncBatchEmbedContentRequest
    <$> arbitraryReducedMaybe n -- asyncBatchEmbedContentRequestBatch :: Maybe EmbedContentBatch
  
instance Arbitrary AttributionSourceId where
  arbitrary = sized genAttributionSourceId

genAttributionSourceId :: Int -> Gen AttributionSourceId
genAttributionSourceId n =
  AttributionSourceId
    <$> arbitraryReducedMaybe n -- attributionSourceIdGroundingPassage :: Maybe GroundingPassageId
    <*> arbitraryReducedMaybe n -- attributionSourceIdSemanticRetrieverChunk :: Maybe SemanticRetrieverChunk
  
instance Arbitrary BatchEmbedContentsRequest where
  arbitrary = sized genBatchEmbedContentsRequest

genBatchEmbedContentsRequest :: Int -> Gen BatchEmbedContentsRequest
genBatchEmbedContentsRequest n =
  BatchEmbedContentsRequest
    <$> arbitraryReducedMaybe n -- batchEmbedContentsRequestRequests :: Maybe [EmbedContentRequest]
  
instance Arbitrary BatchEmbedContentsResponse where
  arbitrary = sized genBatchEmbedContentsResponse

genBatchEmbedContentsResponse :: Int -> Gen BatchEmbedContentsResponse
genBatchEmbedContentsResponse n =
  BatchEmbedContentsResponse
    <$> arbitraryReducedMaybe n -- batchEmbedContentsResponseEmbeddings :: Maybe [ContentEmbedding]
  
instance Arbitrary BatchEmbedTextRequest where
  arbitrary = sized genBatchEmbedTextRequest

genBatchEmbedTextRequest :: Int -> Gen BatchEmbedTextRequest
genBatchEmbedTextRequest n =
  BatchEmbedTextRequest
    <$> arbitraryReducedMaybe n -- batchEmbedTextRequestTexts :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- batchEmbedTextRequestRequests :: Maybe [EmbedTextRequest]
  
instance Arbitrary BatchEmbedTextResponse where
  arbitrary = sized genBatchEmbedTextResponse

genBatchEmbedTextResponse :: Int -> Gen BatchEmbedTextResponse
genBatchEmbedTextResponse n =
  BatchEmbedTextResponse
    <$> arbitraryReducedMaybe n -- batchEmbedTextResponseEmbeddings :: Maybe [Embedding]
  
instance Arbitrary BatchGenerateContentRequest where
  arbitrary = sized genBatchGenerateContentRequest

genBatchGenerateContentRequest :: Int -> Gen BatchGenerateContentRequest
genBatchGenerateContentRequest n =
  BatchGenerateContentRequest
    <$> arbitraryReducedMaybe n -- batchGenerateContentRequestBatch :: Maybe GenerateContentBatch
  
instance Arbitrary BatchStats where
  arbitrary = sized genBatchStats

genBatchStats :: Int -> Gen BatchStats
genBatchStats n =
  BatchStats
    <$> arbitraryReducedMaybe n -- batchStatsRequestCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- batchStatsSuccessfulRequestCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- batchStatsFailedRequestCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- batchStatsPendingRequestCount :: Maybe Text
  
instance Arbitrary Blob where
  arbitrary = sized genBlob

genBlob :: Int -> Gen Blob
genBlob n =
  Blob
    <$> arbitraryReducedMaybe n -- blobMimeType :: Maybe Text
    <*> arbitraryReducedMaybe n -- blobData :: Maybe ByteArray
  
instance Arbitrary CachedContent where
  arbitrary = sized genCachedContent

genCachedContent :: Int -> Gen CachedContent
genCachedContent n =
  CachedContent
    <$> arbitraryReducedMaybe n -- cachedContentExpireTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentTtl :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentName :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentSystemInstruction :: Maybe Content
    <*> arbitraryReducedMaybe n -- cachedContentContents :: Maybe [Content]
    <*> arbitraryReducedMaybe n -- cachedContentTools :: Maybe [Tool]
    <*> arbitraryReducedMaybe n -- cachedContentToolConfig :: Maybe ToolConfig
    <*> arbitraryReducedMaybe n -- cachedContentCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- cachedContentUsageMetadata :: Maybe CachedContentUsageMetadata
  
instance Arbitrary CachedContentUsageMetadata where
  arbitrary = sized genCachedContentUsageMetadata

genCachedContentUsageMetadata :: Int -> Gen CachedContentUsageMetadata
genCachedContentUsageMetadata n =
  CachedContentUsageMetadata
    <$> arbitraryReducedMaybe n -- cachedContentUsageMetadataTotalTokenCount :: Maybe Int
  
instance Arbitrary Candidate where
  arbitrary = sized genCandidate

genCandidate :: Int -> Gen Candidate
genCandidate n =
  Candidate
    <$> arbitraryReducedMaybe n -- candidateIndex :: Maybe Int
    <*> arbitraryReducedMaybe n -- candidateContent :: Maybe Content
    <*> arbitraryReducedMaybe n -- candidateFinishReason :: Maybe E'FinishReason
    <*> arbitraryReducedMaybe n -- candidateFinishMessage :: Maybe Text
    <*> arbitraryReducedMaybe n -- candidateSafetyRatings :: Maybe [SafetyRating]
    <*> arbitraryReducedMaybe n -- candidateCitationMetadata :: Maybe CitationMetadata
    <*> arbitraryReducedMaybe n -- candidateTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- candidateGroundingAttributions :: Maybe [GroundingAttribution]
    <*> arbitraryReducedMaybe n -- candidateGroundingMetadata :: Maybe GroundingMetadata
    <*> arbitraryReducedMaybe n -- candidateAvgLogprobs :: Maybe Double
    <*> arbitraryReducedMaybe n -- candidateLogprobsResult :: Maybe LogprobsResult
    <*> arbitraryReducedMaybe n -- candidateUrlContextMetadata :: Maybe UrlContextMetadata
  
instance Arbitrary ChunkingConfig where
  arbitrary = sized genChunkingConfig

genChunkingConfig :: Int -> Gen ChunkingConfig
genChunkingConfig n =
  ChunkingConfig
    <$> arbitraryReducedMaybe n -- chunkingConfigWhiteSpaceConfig :: Maybe WhiteSpaceConfig
  
instance Arbitrary CitationMetadata where
  arbitrary = sized genCitationMetadata

genCitationMetadata :: Int -> Gen CitationMetadata
genCitationMetadata n =
  CitationMetadata
    <$> arbitraryReducedMaybe n -- citationMetadataCitationSources :: Maybe [CitationSource]
  
instance Arbitrary CitationSource where
  arbitrary = sized genCitationSource

genCitationSource :: Int -> Gen CitationSource
genCitationSource n =
  CitationSource
    <$> arbitraryReducedMaybe n -- citationSourceStartIndex :: Maybe Int
    <*> arbitraryReducedMaybe n -- citationSourceEndIndex :: Maybe Int
    <*> arbitraryReducedMaybe n -- citationSourceUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- citationSourceLicense :: Maybe Text
  
instance Arbitrary CodeExecutionResult where
  arbitrary = sized genCodeExecutionResult

genCodeExecutionResult :: Int -> Gen CodeExecutionResult
genCodeExecutionResult n =
  CodeExecutionResult
    <$> arbitraryReducedMaybe n -- codeExecutionResultOutcome :: Maybe E'Outcome
    <*> arbitraryReducedMaybe n -- codeExecutionResultOutput :: Maybe Text
  
instance Arbitrary ComputerUse where
  arbitrary = sized genComputerUse

genComputerUse :: Int -> Gen ComputerUse
genComputerUse n =
  ComputerUse
    <$> arbitraryReducedMaybe n -- computerUseEnvironment :: Maybe E'Environment
    <*> arbitraryReducedMaybe n -- computerUseExcludedPredefinedFunctions :: Maybe [Text]
  
instance Arbitrary Condition where
  arbitrary = sized genCondition

genCondition :: Int -> Gen Condition
genCondition n =
  Condition
    <$> arbitraryReducedMaybe n -- conditionStringValue :: Maybe Text
    <*> arbitraryReducedMaybe n -- conditionNumericValue :: Maybe Float
    <*> arbitraryReducedMaybe n -- conditionOperation :: Maybe E'Operation
  
instance Arbitrary Content where
  arbitrary = sized genContent

genContent :: Int -> Gen Content
genContent n =
  Content
    <$> arbitraryReducedMaybe n -- contentParts :: Maybe [Part]
    <*> arbitraryReducedMaybe n -- contentRole :: Maybe Text
  
instance Arbitrary ContentEmbedding where
  arbitrary = sized genContentEmbedding

genContentEmbedding :: Int -> Gen ContentEmbedding
genContentEmbedding n =
  ContentEmbedding
    <$> arbitraryReducedMaybe n -- contentEmbeddingValues :: Maybe [Float]
    <*> arbitraryReducedMaybe n -- contentEmbeddingShape :: Maybe [Int]
  
instance Arbitrary ContentFilter where
  arbitrary = sized genContentFilter

genContentFilter :: Int -> Gen ContentFilter
genContentFilter n =
  ContentFilter
    <$> arbitraryReducedMaybe n -- contentFilterReason :: Maybe E'Reason
    <*> arbitraryReducedMaybe n -- contentFilterMessage :: Maybe Text
  
instance Arbitrary Corpus where
  arbitrary = sized genCorpus

genCorpus :: Int -> Gen Corpus
genCorpus n =
  Corpus
    <$> arbitraryReducedMaybe n -- corpusName :: Maybe Text
    <*> arbitraryReducedMaybe n -- corpusDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- corpusCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- corpusUpdateTime :: Maybe Text
  
instance Arbitrary CountMessageTokensRequest where
  arbitrary = sized genCountMessageTokensRequest

genCountMessageTokensRequest :: Int -> Gen CountMessageTokensRequest
genCountMessageTokensRequest n =
  CountMessageTokensRequest
    <$> arbitraryReducedMaybe n -- countMessageTokensRequestPrompt :: Maybe MessagePrompt
  
instance Arbitrary CountMessageTokensResponse where
  arbitrary = sized genCountMessageTokensResponse

genCountMessageTokensResponse :: Int -> Gen CountMessageTokensResponse
genCountMessageTokensResponse n =
  CountMessageTokensResponse
    <$> arbitraryReducedMaybe n -- countMessageTokensResponseTokenCount :: Maybe Int
  
instance Arbitrary CountTextTokensRequest where
  arbitrary = sized genCountTextTokensRequest

genCountTextTokensRequest :: Int -> Gen CountTextTokensRequest
genCountTextTokensRequest n =
  CountTextTokensRequest
    <$> arbitraryReducedMaybe n -- countTextTokensRequestPrompt :: Maybe TextPrompt
  
instance Arbitrary CountTextTokensResponse where
  arbitrary = sized genCountTextTokensResponse

genCountTextTokensResponse :: Int -> Gen CountTextTokensResponse
genCountTextTokensResponse n =
  CountTextTokensResponse
    <$> arbitraryReducedMaybe n -- countTextTokensResponseTokenCount :: Maybe Int
  
instance Arbitrary CountTokensRequest where
  arbitrary = sized genCountTokensRequest

genCountTokensRequest :: Int -> Gen CountTokensRequest
genCountTokensRequest n =
  CountTokensRequest
    <$> arbitraryReducedMaybe n -- countTokensRequestContents :: Maybe [Content]
    <*> arbitraryReducedMaybe n -- countTokensRequestGenerateContentRequest :: Maybe GenerateContentRequest
  
instance Arbitrary CountTokensResponse where
  arbitrary = sized genCountTokensResponse

genCountTokensResponse :: Int -> Gen CountTokensResponse
genCountTokensResponse n =
  CountTokensResponse
    <$> arbitraryReducedMaybe n -- countTokensResponseTotalTokens :: Maybe Int
    <*> arbitraryReducedMaybe n -- countTokensResponseCachedContentTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- countTokensResponsePromptTokensDetails :: Maybe [ModalityTokenCount]
    <*> arbitraryReducedMaybe n -- countTokensResponseCacheTokensDetails :: Maybe [ModalityTokenCount]
  
instance Arbitrary CreateFileRequest where
  arbitrary = sized genCreateFileRequest

genCreateFileRequest :: Int -> Gen CreateFileRequest
genCreateFileRequest n =
  CreateFileRequest
    <$> arbitraryReducedMaybe n -- createFileRequestFile :: Maybe File
  
instance Arbitrary CreateFileResponse where
  arbitrary = sized genCreateFileResponse

genCreateFileResponse :: Int -> Gen CreateFileResponse
genCreateFileResponse n =
  CreateFileResponse
    <$> arbitraryReducedMaybe n -- createFileResponseFile :: Maybe File
  
instance Arbitrary CustomLongRunningOperation where
  arbitrary = sized genCustomLongRunningOperation

genCustomLongRunningOperation :: Int -> Gen CustomLongRunningOperation
genCustomLongRunningOperation n =
  CustomLongRunningOperation
    <$> arbitraryReducedMaybe n -- customLongRunningOperationError :: Maybe Status
    <*> arbitraryReducedMaybe n -- customLongRunningOperationResponse :: Maybe (Map.Map String (Map.Map String String))
    <*> arbitraryReducedMaybe n -- customLongRunningOperationName :: Maybe Text
    <*> arbitraryReducedMaybe n -- customLongRunningOperationMetadata :: Maybe (Map.Map String (Map.Map String String))
    <*> arbitraryReducedMaybe n -- customLongRunningOperationDone :: Maybe Bool
  
instance Arbitrary CustomMetadata where
  arbitrary = sized genCustomMetadata

genCustomMetadata :: Int -> Gen CustomMetadata
genCustomMetadata n =
  CustomMetadata
    <$> arbitraryReducedMaybe n -- customMetadataStringValue :: Maybe Text
    <*> arbitraryReducedMaybe n -- customMetadataStringListValue :: Maybe StringList
    <*> arbitraryReducedMaybe n -- customMetadataNumericValue :: Maybe Float
    <*> arbitraryReducedMaybe n -- customMetadataKey :: Maybe Text
  
instance Arbitrary Dataset where
  arbitrary = sized genDataset

genDataset :: Int -> Gen Dataset
genDataset n =
  Dataset
    <$> arbitraryReducedMaybe n -- datasetExamples :: Maybe TuningExamples
  
instance Arbitrary Document where
  arbitrary = sized genDocument

genDocument :: Int -> Gen Document
genDocument n =
  Document
    <$> arbitraryReducedMaybe n -- documentName :: Maybe Text
    <*> arbitraryReducedMaybe n -- documentDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- documentCustomMetadata :: Maybe [CustomMetadata]
    <*> arbitraryReducedMaybe n -- documentUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- documentCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- documentState :: Maybe E'State5
    <*> arbitraryReducedMaybe n -- documentSizeBytes :: Maybe Text
    <*> arbitraryReducedMaybe n -- documentMimeType :: Maybe Text
  
instance Arbitrary DynamicRetrievalConfig where
  arbitrary = sized genDynamicRetrievalConfig

genDynamicRetrievalConfig :: Int -> Gen DynamicRetrievalConfig
genDynamicRetrievalConfig n =
  DynamicRetrievalConfig
    <$> arbitraryReducedMaybe n -- dynamicRetrievalConfigMode :: Maybe E'Mode
    <*> arbitraryReducedMaybe n -- dynamicRetrievalConfigDynamicThreshold :: Maybe Float
  
instance Arbitrary EmbedContentBatch where
  arbitrary = sized genEmbedContentBatch

genEmbedContentBatch :: Int -> Gen EmbedContentBatch
genEmbedContentBatch n =
  EmbedContentBatch
    <$> arbitraryReducedMaybe n -- embedContentBatchModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchName :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchInputConfig :: Maybe InputEmbedContentConfig
    <*> arbitraryReducedMaybe n -- embedContentBatchOutput :: Maybe EmbedContentBatchOutput
    <*> arbitraryReducedMaybe n -- embedContentBatchCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchEndTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchBatchStats :: Maybe EmbedContentBatchStats
    <*> arbitraryReducedMaybe n -- embedContentBatchState :: Maybe E'State
    <*> arbitraryReducedMaybe n -- embedContentBatchPriority :: Maybe Text
  
instance Arbitrary EmbedContentBatchOutput where
  arbitrary = sized genEmbedContentBatchOutput

genEmbedContentBatchOutput :: Int -> Gen EmbedContentBatchOutput
genEmbedContentBatchOutput n =
  EmbedContentBatchOutput
    <$> arbitraryReducedMaybe n -- embedContentBatchOutputResponsesFile :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchOutputInlinedResponses :: Maybe InlinedEmbedContentResponses
  
instance Arbitrary EmbedContentBatchStats where
  arbitrary = sized genEmbedContentBatchStats

genEmbedContentBatchStats :: Int -> Gen EmbedContentBatchStats
genEmbedContentBatchStats n =
  EmbedContentBatchStats
    <$> arbitraryReducedMaybe n -- embedContentBatchStatsRequestCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchStatsSuccessfulRequestCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchStatsFailedRequestCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentBatchStatsPendingRequestCount :: Maybe Text
  
instance Arbitrary EmbedContentRequest where
  arbitrary = sized genEmbedContentRequest

genEmbedContentRequest :: Int -> Gen EmbedContentRequest
genEmbedContentRequest n =
  EmbedContentRequest
    <$> arbitraryReducedMaybe n -- embedContentRequestModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentRequestContent :: Maybe Content
    <*> arbitraryReducedMaybe n -- embedContentRequestTaskType :: Maybe E'TaskType
    <*> arbitraryReducedMaybe n -- embedContentRequestTitle :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedContentRequestOutputDimensionality :: Maybe Int
  
instance Arbitrary EmbedContentResponse where
  arbitrary = sized genEmbedContentResponse

genEmbedContentResponse :: Int -> Gen EmbedContentResponse
genEmbedContentResponse n =
  EmbedContentResponse
    <$> arbitraryReducedMaybe n -- embedContentResponseEmbedding :: Maybe ContentEmbedding
  
instance Arbitrary EmbedTextRequest where
  arbitrary = sized genEmbedTextRequest

genEmbedTextRequest :: Int -> Gen EmbedTextRequest
genEmbedTextRequest n =
  EmbedTextRequest
    <$> arbitraryReducedMaybe n -- embedTextRequestModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- embedTextRequestText :: Maybe Text
  
instance Arbitrary EmbedTextResponse where
  arbitrary = sized genEmbedTextResponse

genEmbedTextResponse :: Int -> Gen EmbedTextResponse
genEmbedTextResponse n =
  EmbedTextResponse
    <$> arbitraryReducedMaybe n -- embedTextResponseEmbedding :: Maybe Embedding
  
instance Arbitrary Embedding where
  arbitrary = sized genEmbedding

genEmbedding :: Int -> Gen Embedding
genEmbedding n =
  Embedding
    <$> arbitraryReducedMaybe n -- embeddingValue :: Maybe [Float]
  
instance Arbitrary Example where
  arbitrary = sized genExample

genExample :: Int -> Gen Example
genExample n =
  Example
    <$> arbitraryReducedMaybe n -- exampleInput :: Maybe Message
    <*> arbitraryReducedMaybe n -- exampleOutput :: Maybe Message
  
instance Arbitrary ExecutableCode where
  arbitrary = sized genExecutableCode

genExecutableCode :: Int -> Gen ExecutableCode
genExecutableCode n =
  ExecutableCode
    <$> arbitraryReducedMaybe n -- executableCodeLanguage :: Maybe E'Language
    <*> arbitraryReducedMaybe n -- executableCodeCode :: Maybe Text
  
instance Arbitrary File where
  arbitrary = sized genFile

genFile :: Int -> Gen File
genFile n =
  File
    <$> arbitraryReducedMaybe n -- fileVideoMetadata :: Maybe VideoFileMetadata
    <*> arbitraryReducedMaybe n -- fileName :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileMimeType :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSizeBytes :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileExpirationTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSha256Hash :: Maybe ByteArray
    <*> arbitraryReducedMaybe n -- fileUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileDownloadUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileState :: Maybe E'State2
    <*> arbitraryReducedMaybe n -- fileSource :: Maybe E'Source
    <*> arbitraryReducedMaybe n -- fileError :: Maybe Status
  
instance Arbitrary FileData where
  arbitrary = sized genFileData

genFileData :: Int -> Gen FileData
genFileData n =
  FileData
    <$> arbitraryReducedMaybe n -- fileDataMimeType :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileDataFileUri :: Maybe Text
  
instance Arbitrary FileSearch where
  arbitrary = sized genFileSearch

genFileSearch :: Int -> Gen FileSearch
genFileSearch n =
  FileSearch
    <$> arbitraryReducedMaybe n -- fileSearchFileSearchStoreNames :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- fileSearchTopK :: Maybe Int
    <*> arbitraryReducedMaybe n -- fileSearchMetadataFilter :: Maybe Text
  
instance Arbitrary FileSearchStore where
  arbitrary = sized genFileSearchStore

genFileSearchStore :: Int -> Gen FileSearchStore
genFileSearchStore n =
  FileSearchStore
    <$> arbitraryReducedMaybe n -- fileSearchStoreName :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStoreDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStoreCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStoreUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStoreActiveDocumentsCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStorePendingDocumentsCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStoreFailedDocumentsCount :: Maybe Text
    <*> arbitraryReducedMaybe n -- fileSearchStoreSizeBytes :: Maybe Text
  
instance Arbitrary FunctionCall where
  arbitrary = sized genFunctionCall

genFunctionCall :: Int -> Gen FunctionCall
genFunctionCall n =
  FunctionCall
    <$> arbitraryReducedMaybe n -- functionCallId :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionCallName :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionCallArgs :: Maybe (Map.Map String (Map.Map String String))
  
instance Arbitrary FunctionCallingConfig where
  arbitrary = sized genFunctionCallingConfig

genFunctionCallingConfig :: Int -> Gen FunctionCallingConfig
genFunctionCallingConfig n =
  FunctionCallingConfig
    <$> arbitraryReducedMaybe n -- functionCallingConfigMode :: Maybe E'Mode2
    <*> arbitraryReducedMaybe n -- functionCallingConfigAllowedFunctionNames :: Maybe [Text]
  
instance Arbitrary FunctionDeclaration where
  arbitrary = sized genFunctionDeclaration

genFunctionDeclaration :: Int -> Gen FunctionDeclaration
genFunctionDeclaration n =
  FunctionDeclaration
    <$> arbitraryReducedMaybe n -- functionDeclarationName :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionDeclarationDescription :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionDeclarationParameters :: Maybe Schema
    <*> arbitraryReducedMaybe n -- functionDeclarationParametersJsonSchema :: Maybe (Map.Map String String)
    <*> arbitraryReducedMaybe n -- functionDeclarationResponse :: Maybe Schema
    <*> arbitraryReducedMaybe n -- functionDeclarationResponseJsonSchema :: Maybe (Map.Map String String)
    <*> arbitraryReducedMaybe n -- functionDeclarationBehavior :: Maybe E'Behavior
  
instance Arbitrary FunctionResponse where
  arbitrary = sized genFunctionResponse

genFunctionResponse :: Int -> Gen FunctionResponse
genFunctionResponse n =
  FunctionResponse
    <$> arbitraryReducedMaybe n -- functionResponseId :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionResponseName :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionResponseResponse :: Maybe (Map.Map String (Map.Map String String))
    <*> arbitraryReducedMaybe n -- functionResponseParts :: Maybe [FunctionResponsePart]
    <*> arbitraryReducedMaybe n -- functionResponseWillContinue :: Maybe Bool
    <*> arbitraryReducedMaybe n -- functionResponseScheduling :: Maybe E'Scheduling
  
instance Arbitrary FunctionResponseBlob where
  arbitrary = sized genFunctionResponseBlob

genFunctionResponseBlob :: Int -> Gen FunctionResponseBlob
genFunctionResponseBlob n =
  FunctionResponseBlob
    <$> arbitraryReducedMaybe n -- functionResponseBlobMimeType :: Maybe Text
    <*> arbitraryReducedMaybe n -- functionResponseBlobData :: Maybe ByteArray
  
instance Arbitrary FunctionResponsePart where
  arbitrary = sized genFunctionResponsePart

genFunctionResponsePart :: Int -> Gen FunctionResponsePart
genFunctionResponsePart n =
  FunctionResponsePart
    <$> arbitraryReducedMaybe n -- functionResponsePartInlineData :: Maybe FunctionResponseBlob
  
instance Arbitrary GenerateAnswerRequest where
  arbitrary = sized genGenerateAnswerRequest

genGenerateAnswerRequest :: Int -> Gen GenerateAnswerRequest
genGenerateAnswerRequest n =
  GenerateAnswerRequest
    <$> arbitraryReducedMaybe n -- generateAnswerRequestInlinePassages :: Maybe GroundingPassages
    <*> arbitraryReducedMaybe n -- generateAnswerRequestSemanticRetriever :: Maybe SemanticRetrieverConfig
    <*> arbitraryReducedMaybe n -- generateAnswerRequestContents :: Maybe [Content]
    <*> arbitraryReducedMaybe n -- generateAnswerRequestAnswerStyle :: Maybe E'AnswerStyle
    <*> arbitraryReducedMaybe n -- generateAnswerRequestSafetySettings :: Maybe [SafetySetting]
    <*> arbitraryReducedMaybe n -- generateAnswerRequestTemperature :: Maybe Float
  
instance Arbitrary GenerateAnswerResponse where
  arbitrary = sized genGenerateAnswerResponse

genGenerateAnswerResponse :: Int -> Gen GenerateAnswerResponse
genGenerateAnswerResponse n =
  GenerateAnswerResponse
    <$> arbitraryReducedMaybe n -- generateAnswerResponseAnswer :: Maybe Candidate
    <*> arbitraryReducedMaybe n -- generateAnswerResponseAnswerableProbability :: Maybe Float
    <*> arbitraryReducedMaybe n -- generateAnswerResponseInputFeedback :: Maybe InputFeedback
  
instance Arbitrary GenerateContentBatch where
  arbitrary = sized genGenerateContentBatch

genGenerateContentBatch :: Int -> Gen GenerateContentBatch
genGenerateContentBatch n =
  GenerateContentBatch
    <$> arbitraryReducedMaybe n -- generateContentBatchModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchName :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchInputConfig :: Maybe InputConfig
    <*> arbitraryReducedMaybe n -- generateContentBatchOutput :: Maybe GenerateContentBatchOutput
    <*> arbitraryReducedMaybe n -- generateContentBatchCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchEndTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchBatchStats :: Maybe BatchStats
    <*> arbitraryReducedMaybe n -- generateContentBatchState :: Maybe E'State
    <*> arbitraryReducedMaybe n -- generateContentBatchPriority :: Maybe Text
  
instance Arbitrary GenerateContentBatchOutput where
  arbitrary = sized genGenerateContentBatchOutput

genGenerateContentBatchOutput :: Int -> Gen GenerateContentBatchOutput
genGenerateContentBatchOutput n =
  GenerateContentBatchOutput
    <$> arbitraryReducedMaybe n -- generateContentBatchOutputResponsesFile :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentBatchOutputInlinedResponses :: Maybe InlinedResponses
  
instance Arbitrary GenerateContentRequest where
  arbitrary = sized genGenerateContentRequest

genGenerateContentRequest :: Int -> Gen GenerateContentRequest
genGenerateContentRequest n =
  GenerateContentRequest
    <$> arbitraryReducedMaybe n -- generateContentRequestModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentRequestSystemInstruction :: Maybe Content
    <*> arbitraryReducedMaybe n -- generateContentRequestContents :: Maybe [Content]
    <*> arbitraryReducedMaybe n -- generateContentRequestTools :: Maybe [Tool]
    <*> arbitraryReducedMaybe n -- generateContentRequestToolConfig :: Maybe ToolConfig
    <*> arbitraryReducedMaybe n -- generateContentRequestSafetySettings :: Maybe [SafetySetting]
    <*> arbitraryReducedMaybe n -- generateContentRequestGenerationConfig :: Maybe GenerationConfig
    <*> arbitraryReducedMaybe n -- generateContentRequestCachedContent :: Maybe Text
  
instance Arbitrary GenerateContentResponse where
  arbitrary = sized genGenerateContentResponse

genGenerateContentResponse :: Int -> Gen GenerateContentResponse
genGenerateContentResponse n =
  GenerateContentResponse
    <$> arbitraryReducedMaybe n -- generateContentResponseCandidates :: Maybe [Candidate]
    <*> arbitraryReducedMaybe n -- generateContentResponsePromptFeedback :: Maybe PromptFeedback
    <*> arbitraryReducedMaybe n -- generateContentResponseUsageMetadata :: Maybe UsageMetadata
    <*> arbitraryReducedMaybe n -- generateContentResponseModelVersion :: Maybe Text
    <*> arbitraryReducedMaybe n -- generateContentResponseResponseId :: Maybe Text
  
instance Arbitrary GenerateMessageRequest where
  arbitrary = sized genGenerateMessageRequest

genGenerateMessageRequest :: Int -> Gen GenerateMessageRequest
genGenerateMessageRequest n =
  GenerateMessageRequest
    <$> arbitraryReducedMaybe n -- generateMessageRequestPrompt :: Maybe MessagePrompt
    <*> arbitraryReducedMaybe n -- generateMessageRequestTemperature :: Maybe Float
    <*> arbitraryReducedMaybe n -- generateMessageRequestCandidateCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- generateMessageRequestTopP :: Maybe Float
    <*> arbitraryReducedMaybe n -- generateMessageRequestTopK :: Maybe Int
  
instance Arbitrary GenerateMessageResponse where
  arbitrary = sized genGenerateMessageResponse

genGenerateMessageResponse :: Int -> Gen GenerateMessageResponse
genGenerateMessageResponse n =
  GenerateMessageResponse
    <$> arbitraryReducedMaybe n -- generateMessageResponseCandidates :: Maybe [Message]
    <*> arbitraryReducedMaybe n -- generateMessageResponseMessages :: Maybe [Message]
    <*> arbitraryReducedMaybe n -- generateMessageResponseFilters :: Maybe [ContentFilter]
  
instance Arbitrary GenerateTextRequest where
  arbitrary = sized genGenerateTextRequest

genGenerateTextRequest :: Int -> Gen GenerateTextRequest
genGenerateTextRequest n =
  GenerateTextRequest
    <$> arbitraryReducedMaybe n -- generateTextRequestPrompt :: Maybe TextPrompt
    <*> arbitraryReducedMaybe n -- generateTextRequestTemperature :: Maybe Float
    <*> arbitraryReducedMaybe n -- generateTextRequestCandidateCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- generateTextRequestMaxOutputTokens :: Maybe Int
    <*> arbitraryReducedMaybe n -- generateTextRequestTopP :: Maybe Float
    <*> arbitraryReducedMaybe n -- generateTextRequestTopK :: Maybe Int
    <*> arbitraryReducedMaybe n -- generateTextRequestSafetySettings :: Maybe [SafetySetting]
    <*> arbitraryReducedMaybe n -- generateTextRequestStopSequences :: Maybe [Text]
  
instance Arbitrary GenerateTextResponse where
  arbitrary = sized genGenerateTextResponse

genGenerateTextResponse :: Int -> Gen GenerateTextResponse
genGenerateTextResponse n =
  GenerateTextResponse
    <$> arbitraryReducedMaybe n -- generateTextResponseCandidates :: Maybe [TextCompletion]
    <*> arbitraryReducedMaybe n -- generateTextResponseFilters :: Maybe [ContentFilter]
    <*> arbitraryReducedMaybe n -- generateTextResponseSafetyFeedback :: Maybe [SafetyFeedback]
  
instance Arbitrary GeneratedFile where
  arbitrary = sized genGeneratedFile

genGeneratedFile :: Int -> Gen GeneratedFile
genGeneratedFile n =
  GeneratedFile
    <$> arbitraryReducedMaybe n -- generatedFileName :: Maybe Text
    <*> arbitraryReducedMaybe n -- generatedFileMimeType :: Maybe Text
    <*> arbitraryReducedMaybe n -- generatedFileState :: Maybe E'State3
    <*> arbitraryReducedMaybe n -- generatedFileError :: Maybe Status
  
instance Arbitrary GenerationConfig where
  arbitrary = sized genGenerationConfig

genGenerationConfig :: Int -> Gen GenerationConfig
genGenerationConfig n =
  GenerationConfig
    <$> arbitraryReducedMaybe n -- generationConfigCandidateCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- generationConfigStopSequences :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- generationConfigMaxOutputTokens :: Maybe Int
    <*> arbitraryReducedMaybe n -- generationConfigTemperature :: Maybe Float
    <*> arbitraryReducedMaybe n -- generationConfigTopP :: Maybe Float
    <*> arbitraryReducedMaybe n -- generationConfigTopK :: Maybe Int
    <*> arbitraryReducedMaybe n -- generationConfigSeed :: Maybe Int
    <*> arbitraryReducedMaybe n -- generationConfigResponseMimeType :: Maybe Text
    <*> arbitraryReducedMaybe n -- generationConfigResponseSchema :: Maybe Schema
    <*> arbitraryReducedMaybe n -- generationConfigResponseJsonSchema :: Maybe (Map.Map String String)
    <*> arbitraryReducedMaybe n -- generationConfigPresencePenalty :: Maybe Float
    <*> arbitraryReducedMaybe n -- generationConfigFrequencyPenalty :: Maybe Float
    <*> arbitraryReducedMaybe n -- generationConfigResponseLogprobs :: Maybe Bool
    <*> arbitraryReducedMaybe n -- generationConfigLogprobs :: Maybe Int
    <*> arbitraryReducedMaybe n -- generationConfigEnableEnhancedCivicAnswers :: Maybe Bool
    <*> arbitraryReducedMaybe n -- generationConfigResponseModalities :: Maybe [E'ResponseModalities]
    <*> arbitraryReducedMaybe n -- generationConfigSpeechConfig :: Maybe SpeechConfig
    <*> arbitraryReducedMaybe n -- generationConfigThinkingConfig :: Maybe ThinkingConfig
    <*> arbitraryReducedMaybe n -- generationConfigImageConfig :: Maybe ImageConfig
    <*> arbitraryReducedMaybe n -- generationConfigMediaResolution :: Maybe E'MediaResolution
  
instance Arbitrary GoogleAiGenerativelanguageV1betaGroundingSupport where
  arbitrary = sized genGoogleAiGenerativelanguageV1betaGroundingSupport

genGoogleAiGenerativelanguageV1betaGroundingSupport :: Int -> Gen GoogleAiGenerativelanguageV1betaGroundingSupport
genGoogleAiGenerativelanguageV1betaGroundingSupport n =
  GoogleAiGenerativelanguageV1betaGroundingSupport
    <$> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaGroundingSupportSegment :: Maybe GoogleAiGenerativelanguageV1betaSegment
    <*> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaGroundingSupportGroundingChunkIndices :: Maybe [Int]
    <*> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaGroundingSupportConfidenceScores :: Maybe [Float]
  
instance Arbitrary GoogleAiGenerativelanguageV1betaSegment where
  arbitrary = sized genGoogleAiGenerativelanguageV1betaSegment

genGoogleAiGenerativelanguageV1betaSegment :: Int -> Gen GoogleAiGenerativelanguageV1betaSegment
genGoogleAiGenerativelanguageV1betaSegment n =
  GoogleAiGenerativelanguageV1betaSegment
    <$> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaSegmentPartIndex :: Maybe Int
    <*> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaSegmentStartIndex :: Maybe Int
    <*> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaSegmentEndIndex :: Maybe Int
    <*> arbitraryReducedMaybe n -- googleAiGenerativelanguageV1betaSegmentText :: Maybe Text
  
instance Arbitrary GoogleMaps where
  arbitrary = sized genGoogleMaps

genGoogleMaps :: Int -> Gen GoogleMaps
genGoogleMaps n =
  GoogleMaps
    <$> arbitraryReducedMaybe n -- googleMapsEnableWidget :: Maybe Bool
  
instance Arbitrary GoogleSearch where
  arbitrary = sized genGoogleSearch

genGoogleSearch :: Int -> Gen GoogleSearch
genGoogleSearch n =
  GoogleSearch
    <$> arbitraryReducedMaybe n -- googleSearchTimeRangeFilter :: Maybe Interval
  
instance Arbitrary GoogleSearchRetrieval where
  arbitrary = sized genGoogleSearchRetrieval

genGoogleSearchRetrieval :: Int -> Gen GoogleSearchRetrieval
genGoogleSearchRetrieval n =
  GoogleSearchRetrieval
    <$> arbitraryReducedMaybe n -- googleSearchRetrievalDynamicRetrievalConfig :: Maybe DynamicRetrievalConfig
  
instance Arbitrary GroundingAttribution where
  arbitrary = sized genGroundingAttribution

genGroundingAttribution :: Int -> Gen GroundingAttribution
genGroundingAttribution n =
  GroundingAttribution
    <$> arbitraryReducedMaybe n -- groundingAttributionSourceId :: Maybe AttributionSourceId
    <*> arbitraryReducedMaybe n -- groundingAttributionContent :: Maybe Content
  
instance Arbitrary GroundingChunk where
  arbitrary = sized genGroundingChunk

genGroundingChunk :: Int -> Gen GroundingChunk
genGroundingChunk n =
  GroundingChunk
    <$> arbitraryReducedMaybe n -- groundingChunkWeb :: Maybe Web
    <*> arbitraryReducedMaybe n -- groundingChunkRetrievedContext :: Maybe RetrievedContext
    <*> arbitraryReducedMaybe n -- groundingChunkMaps :: Maybe Maps
  
instance Arbitrary GroundingMetadata where
  arbitrary = sized genGroundingMetadata

genGroundingMetadata :: Int -> Gen GroundingMetadata
genGroundingMetadata n =
  GroundingMetadata
    <$> arbitraryReducedMaybe n -- groundingMetadataSearchEntryPoint :: Maybe SearchEntryPoint
    <*> arbitraryReducedMaybe n -- groundingMetadataGroundingChunks :: Maybe [GroundingChunk]
    <*> arbitraryReducedMaybe n -- groundingMetadataGroundingSupports :: Maybe [GoogleAiGenerativelanguageV1betaGroundingSupport]
    <*> arbitraryReducedMaybe n -- groundingMetadataRetrievalMetadata :: Maybe RetrievalMetadata
    <*> arbitraryReducedMaybe n -- groundingMetadataWebSearchQueries :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- groundingMetadataGoogleMapsWidgetContextToken :: Maybe Text
  
instance Arbitrary GroundingPassage where
  arbitrary = sized genGroundingPassage

genGroundingPassage :: Int -> Gen GroundingPassage
genGroundingPassage n =
  GroundingPassage
    <$> arbitraryReducedMaybe n -- groundingPassageId :: Maybe Text
    <*> arbitraryReducedMaybe n -- groundingPassageContent :: Maybe Content
  
instance Arbitrary GroundingPassageId where
  arbitrary = sized genGroundingPassageId

genGroundingPassageId :: Int -> Gen GroundingPassageId
genGroundingPassageId n =
  GroundingPassageId
    <$> arbitraryReducedMaybe n -- groundingPassageIdPassageId :: Maybe Text
    <*> arbitraryReducedMaybe n -- groundingPassageIdPartIndex :: Maybe Int
  
instance Arbitrary GroundingPassages where
  arbitrary = sized genGroundingPassages

genGroundingPassages :: Int -> Gen GroundingPassages
genGroundingPassages n =
  GroundingPassages
    <$> arbitraryReducedMaybe n -- groundingPassagesPassages :: Maybe [GroundingPassage]
  
instance Arbitrary Hyperparameters where
  arbitrary = sized genHyperparameters

genHyperparameters :: Int -> Gen Hyperparameters
genHyperparameters n =
  Hyperparameters
    <$> arbitraryReducedMaybe n -- hyperparametersLearningRate :: Maybe Float
    <*> arbitraryReducedMaybe n -- hyperparametersLearningRateMultiplier :: Maybe Float
    <*> arbitraryReducedMaybe n -- hyperparametersEpochCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- hyperparametersBatchSize :: Maybe Int
  
instance Arbitrary ImageConfig where
  arbitrary = sized genImageConfig

genImageConfig :: Int -> Gen ImageConfig
genImageConfig n =
  ImageConfig
    <$> arbitraryReducedMaybe n -- imageConfigAspectRatio :: Maybe Text
    <*> arbitraryReducedMaybe n -- imageConfigImageSize :: Maybe Text
  
instance Arbitrary ImportFileRequest where
  arbitrary = sized genImportFileRequest

genImportFileRequest :: Int -> Gen ImportFileRequest
genImportFileRequest n =
  ImportFileRequest
    <$> arbitraryReducedMaybe n -- importFileRequestFileName :: Maybe Text
    <*> arbitraryReducedMaybe n -- importFileRequestCustomMetadata :: Maybe [CustomMetadata]
    <*> arbitraryReducedMaybe n -- importFileRequestChunkingConfig :: Maybe ChunkingConfig
  
instance Arbitrary InlinedEmbedContentRequest where
  arbitrary = sized genInlinedEmbedContentRequest

genInlinedEmbedContentRequest :: Int -> Gen InlinedEmbedContentRequest
genInlinedEmbedContentRequest n =
  InlinedEmbedContentRequest
    <$> arbitraryReducedMaybe n -- inlinedEmbedContentRequestRequest :: Maybe EmbedContentRequest
    <*> arbitraryReducedMaybe n -- inlinedEmbedContentRequestMetadata :: Maybe (Map.Map String (Map.Map String String))
  
instance Arbitrary InlinedEmbedContentRequests where
  arbitrary = sized genInlinedEmbedContentRequests

genInlinedEmbedContentRequests :: Int -> Gen InlinedEmbedContentRequests
genInlinedEmbedContentRequests n =
  InlinedEmbedContentRequests
    <$> arbitraryReducedMaybe n -- inlinedEmbedContentRequestsRequests :: Maybe [InlinedEmbedContentRequest]
  
instance Arbitrary InlinedEmbedContentResponse where
  arbitrary = sized genInlinedEmbedContentResponse

genInlinedEmbedContentResponse :: Int -> Gen InlinedEmbedContentResponse
genInlinedEmbedContentResponse n =
  InlinedEmbedContentResponse
    <$> arbitraryReducedMaybe n -- inlinedEmbedContentResponseError :: Maybe Status
    <*> arbitraryReducedMaybe n -- inlinedEmbedContentResponseResponse :: Maybe EmbedContentResponse
    <*> arbitraryReducedMaybe n -- inlinedEmbedContentResponseMetadata :: Maybe (Map.Map String (Map.Map String String))
  
instance Arbitrary InlinedEmbedContentResponses where
  arbitrary = sized genInlinedEmbedContentResponses

genInlinedEmbedContentResponses :: Int -> Gen InlinedEmbedContentResponses
genInlinedEmbedContentResponses n =
  InlinedEmbedContentResponses
    <$> arbitraryReducedMaybe n -- inlinedEmbedContentResponsesInlinedResponses :: Maybe [InlinedEmbedContentResponse]
  
instance Arbitrary InlinedRequest where
  arbitrary = sized genInlinedRequest

genInlinedRequest :: Int -> Gen InlinedRequest
genInlinedRequest n =
  InlinedRequest
    <$> arbitraryReducedMaybe n -- inlinedRequestRequest :: Maybe GenerateContentRequest
    <*> arbitraryReducedMaybe n -- inlinedRequestMetadata :: Maybe (Map.Map String (Map.Map String String))
  
instance Arbitrary InlinedRequests where
  arbitrary = sized genInlinedRequests

genInlinedRequests :: Int -> Gen InlinedRequests
genInlinedRequests n =
  InlinedRequests
    <$> arbitraryReducedMaybe n -- inlinedRequestsRequests :: Maybe [InlinedRequest]
  
instance Arbitrary InlinedResponse where
  arbitrary = sized genInlinedResponse

genInlinedResponse :: Int -> Gen InlinedResponse
genInlinedResponse n =
  InlinedResponse
    <$> arbitraryReducedMaybe n -- inlinedResponseError :: Maybe Status
    <*> arbitraryReducedMaybe n -- inlinedResponseResponse :: Maybe GenerateContentResponse
    <*> arbitraryReducedMaybe n -- inlinedResponseMetadata :: Maybe (Map.Map String (Map.Map String String))
  
instance Arbitrary InlinedResponses where
  arbitrary = sized genInlinedResponses

genInlinedResponses :: Int -> Gen InlinedResponses
genInlinedResponses n =
  InlinedResponses
    <$> arbitraryReducedMaybe n -- inlinedResponsesInlinedResponses :: Maybe [InlinedResponse]
  
instance Arbitrary InputConfig where
  arbitrary = sized genInputConfig

genInputConfig :: Int -> Gen InputConfig
genInputConfig n =
  InputConfig
    <$> arbitraryReducedMaybe n -- inputConfigFileName :: Maybe Text
    <*> arbitraryReducedMaybe n -- inputConfigRequests :: Maybe InlinedRequests
  
instance Arbitrary InputEmbedContentConfig where
  arbitrary = sized genInputEmbedContentConfig

genInputEmbedContentConfig :: Int -> Gen InputEmbedContentConfig
genInputEmbedContentConfig n =
  InputEmbedContentConfig
    <$> arbitraryReducedMaybe n -- inputEmbedContentConfigFileName :: Maybe Text
    <*> arbitraryReducedMaybe n -- inputEmbedContentConfigRequests :: Maybe InlinedEmbedContentRequests
  
instance Arbitrary InputFeedback where
  arbitrary = sized genInputFeedback

genInputFeedback :: Int -> Gen InputFeedback
genInputFeedback n =
  InputFeedback
    <$> arbitraryReducedMaybe n -- inputFeedbackBlockReason :: Maybe E'BlockReason2
    <*> arbitraryReducedMaybe n -- inputFeedbackSafetyRatings :: Maybe [SafetyRating]
  
instance Arbitrary Interval where
  arbitrary = sized genInterval

genInterval :: Int -> Gen Interval
genInterval n =
  Interval
    <$> arbitraryReducedMaybe n -- intervalStartTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- intervalEndTime :: Maybe Text
  
instance Arbitrary LatLng where
  arbitrary = sized genLatLng

genLatLng :: Int -> Gen LatLng
genLatLng n =
  LatLng
    <$> arbitraryReducedMaybe n -- latLngLatitude :: Maybe Double
    <*> arbitraryReducedMaybe n -- latLngLongitude :: Maybe Double
  
instance Arbitrary ListCachedContentsResponse where
  arbitrary = sized genListCachedContentsResponse

genListCachedContentsResponse :: Int -> Gen ListCachedContentsResponse
genListCachedContentsResponse n =
  ListCachedContentsResponse
    <$> arbitraryReducedMaybe n -- listCachedContentsResponseCachedContents :: Maybe [CachedContent]
    <*> arbitraryReducedMaybe n -- listCachedContentsResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListCorporaResponse where
  arbitrary = sized genListCorporaResponse

genListCorporaResponse :: Int -> Gen ListCorporaResponse
genListCorporaResponse n =
  ListCorporaResponse
    <$> arbitraryReducedMaybe n -- listCorporaResponseCorpora :: Maybe [Corpus]
    <*> arbitraryReducedMaybe n -- listCorporaResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListDocumentsResponse where
  arbitrary = sized genListDocumentsResponse

genListDocumentsResponse :: Int -> Gen ListDocumentsResponse
genListDocumentsResponse n =
  ListDocumentsResponse
    <$> arbitraryReducedMaybe n -- listDocumentsResponseDocuments :: Maybe [Document]
    <*> arbitraryReducedMaybe n -- listDocumentsResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListFileSearchStoresResponse where
  arbitrary = sized genListFileSearchStoresResponse

genListFileSearchStoresResponse :: Int -> Gen ListFileSearchStoresResponse
genListFileSearchStoresResponse n =
  ListFileSearchStoresResponse
    <$> arbitraryReducedMaybe n -- listFileSearchStoresResponseFileSearchStores :: Maybe [FileSearchStore]
    <*> arbitraryReducedMaybe n -- listFileSearchStoresResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListFilesResponse where
  arbitrary = sized genListFilesResponse

genListFilesResponse :: Int -> Gen ListFilesResponse
genListFilesResponse n =
  ListFilesResponse
    <$> arbitraryReducedMaybe n -- listFilesResponseFiles :: Maybe [File]
    <*> arbitraryReducedMaybe n -- listFilesResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListGeneratedFilesResponse where
  arbitrary = sized genListGeneratedFilesResponse

genListGeneratedFilesResponse :: Int -> Gen ListGeneratedFilesResponse
genListGeneratedFilesResponse n =
  ListGeneratedFilesResponse
    <$> arbitraryReducedMaybe n -- listGeneratedFilesResponseGeneratedFiles :: Maybe [GeneratedFile]
    <*> arbitraryReducedMaybe n -- listGeneratedFilesResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListModelsResponse where
  arbitrary = sized genListModelsResponse

genListModelsResponse :: Int -> Gen ListModelsResponse
genListModelsResponse n =
  ListModelsResponse
    <$> arbitraryReducedMaybe n -- listModelsResponseModels :: Maybe [Model]
    <*> arbitraryReducedMaybe n -- listModelsResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListOperationsResponse where
  arbitrary = sized genListOperationsResponse

genListOperationsResponse :: Int -> Gen ListOperationsResponse
genListOperationsResponse n =
  ListOperationsResponse
    <$> arbitraryReducedMaybe n -- listOperationsResponseOperations :: Maybe [Operation]
    <*> arbitraryReducedMaybe n -- listOperationsResponseNextPageToken :: Maybe Text
    <*> arbitraryReducedMaybe n -- listOperationsResponseUnreachable :: Maybe [Text]
  
instance Arbitrary ListPermissionsResponse where
  arbitrary = sized genListPermissionsResponse

genListPermissionsResponse :: Int -> Gen ListPermissionsResponse
genListPermissionsResponse n =
  ListPermissionsResponse
    <$> arbitraryReducedMaybe n -- listPermissionsResponsePermissions :: Maybe [Permission]
    <*> arbitraryReducedMaybe n -- listPermissionsResponseNextPageToken :: Maybe Text
  
instance Arbitrary ListTunedModelsResponse where
  arbitrary = sized genListTunedModelsResponse

genListTunedModelsResponse :: Int -> Gen ListTunedModelsResponse
genListTunedModelsResponse n =
  ListTunedModelsResponse
    <$> arbitraryReducedMaybe n -- listTunedModelsResponseTunedModels :: Maybe [TunedModel]
    <*> arbitraryReducedMaybe n -- listTunedModelsResponseNextPageToken :: Maybe Text
  
instance Arbitrary LogprobsResult where
  arbitrary = sized genLogprobsResult

genLogprobsResult :: Int -> Gen LogprobsResult
genLogprobsResult n =
  LogprobsResult
    <$> arbitraryReducedMaybe n -- logprobsResultLogProbabilitySum :: Maybe Float
    <*> arbitraryReducedMaybe n -- logprobsResultTopCandidates :: Maybe [TopCandidates]
    <*> arbitraryReducedMaybe n -- logprobsResultChosenCandidates :: Maybe [LogprobsResultCandidate]
  
instance Arbitrary LogprobsResultCandidate where
  arbitrary = sized genLogprobsResultCandidate

genLogprobsResultCandidate :: Int -> Gen LogprobsResultCandidate
genLogprobsResultCandidate n =
  LogprobsResultCandidate
    <$> arbitraryReducedMaybe n -- logprobsResultCandidateToken :: Maybe Text
    <*> arbitraryReducedMaybe n -- logprobsResultCandidateTokenId :: Maybe Int
    <*> arbitraryReducedMaybe n -- logprobsResultCandidateLogProbability :: Maybe Float
  
instance Arbitrary Maps where
  arbitrary = sized genMaps

genMaps :: Int -> Gen Maps
genMaps n =
  Maps
    <$> arbitraryReducedMaybe n -- mapsUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- mapsTitle :: Maybe Text
    <*> arbitraryReducedMaybe n -- mapsText :: Maybe Text
    <*> arbitraryReducedMaybe n -- mapsPlaceId :: Maybe Text
    <*> arbitraryReducedMaybe n -- mapsPlaceAnswerSources :: Maybe PlaceAnswerSources
  
instance Arbitrary McpServer where
  arbitrary = sized genMcpServer

genMcpServer :: Int -> Gen McpServer
genMcpServer n =
  McpServer
    <$> arbitraryReducedMaybe n -- mcpServerStreamableHttpTransport :: Maybe StreamableHttpTransport
    <*> arbitraryReducedMaybe n -- mcpServerName :: Maybe Text
  
instance Arbitrary MediaResolution where
  arbitrary = sized genMediaResolution

genMediaResolution :: Int -> Gen MediaResolution
genMediaResolution n =
  MediaResolution
    <$> arbitraryReducedMaybe n -- mediaResolutionLevel :: Maybe E'Level
  
instance Arbitrary Message where
  arbitrary = sized genMessage

genMessage :: Int -> Gen Message
genMessage n =
  Message
    <$> arbitraryReducedMaybe n -- messageAuthor :: Maybe Text
    <*> arbitraryReducedMaybe n -- messageContent :: Maybe Text
    <*> arbitraryReducedMaybe n -- messageCitationMetadata :: Maybe CitationMetadata
  
instance Arbitrary MessagePrompt where
  arbitrary = sized genMessagePrompt

genMessagePrompt :: Int -> Gen MessagePrompt
genMessagePrompt n =
  MessagePrompt
    <$> arbitraryReducedMaybe n -- messagePromptContext :: Maybe Text
    <*> arbitraryReducedMaybe n -- messagePromptExamples :: Maybe [Example]
    <*> arbitraryReducedMaybe n -- messagePromptMessages :: Maybe [Message]
  
instance Arbitrary MetadataFilter where
  arbitrary = sized genMetadataFilter

genMetadataFilter :: Int -> Gen MetadataFilter
genMetadataFilter n =
  MetadataFilter
    <$> arbitraryReducedMaybe n -- metadataFilterKey :: Maybe Text
    <*> arbitraryReducedMaybe n -- metadataFilterConditions :: Maybe [Condition]
  
instance Arbitrary ModalityTokenCount where
  arbitrary = sized genModalityTokenCount

genModalityTokenCount :: Int -> Gen ModalityTokenCount
genModalityTokenCount n =
  ModalityTokenCount
    <$> arbitraryReducedMaybe n -- modalityTokenCountModality :: Maybe E'Modality
    <*> arbitraryReducedMaybe n -- modalityTokenCountTokenCount :: Maybe Int
  
instance Arbitrary Model where
  arbitrary = sized genModel

genModel :: Int -> Gen Model
genModel n =
  Model
    <$> arbitraryReducedMaybe n -- modelName :: Maybe Text
    <*> arbitraryReducedMaybe n -- modelBaseModelId :: Maybe Text
    <*> arbitraryReducedMaybe n -- modelVersion :: Maybe Text
    <*> arbitraryReducedMaybe n -- modelDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- modelDescription :: Maybe Text
    <*> arbitraryReducedMaybe n -- modelInputTokenLimit :: Maybe Int
    <*> arbitraryReducedMaybe n -- modelOutputTokenLimit :: Maybe Int
    <*> arbitraryReducedMaybe n -- modelSupportedGenerationMethods :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- modelTemperature :: Maybe Float
    <*> arbitraryReducedMaybe n -- modelMaxTemperature :: Maybe Float
    <*> arbitraryReducedMaybe n -- modelTopP :: Maybe Float
    <*> arbitraryReducedMaybe n -- modelTopK :: Maybe Int
    <*> arbitraryReducedMaybe n -- modelThinking :: Maybe Bool
  
instance Arbitrary MultiSpeakerVoiceConfig where
  arbitrary = sized genMultiSpeakerVoiceConfig

genMultiSpeakerVoiceConfig :: Int -> Gen MultiSpeakerVoiceConfig
genMultiSpeakerVoiceConfig n =
  MultiSpeakerVoiceConfig
    <$> arbitraryReducedMaybe n -- multiSpeakerVoiceConfigSpeakerVoiceConfigs :: Maybe [SpeakerVoiceConfig]
  
instance Arbitrary Operation where
  arbitrary = sized genOperation

genOperation :: Int -> Gen Operation
genOperation n =
  Operation
    <$> arbitraryReducedMaybe n -- operationName :: Maybe Text
    <*> arbitraryReducedMaybe n -- operationMetadata :: Maybe (Map.Map String (Map.Map String String))
    <*> arbitraryReducedMaybe n -- operationDone :: Maybe Bool
    <*> arbitraryReducedMaybe n -- operationError :: Maybe Status
    <*> arbitraryReducedMaybe n -- operationResponse :: Maybe (Map.Map String (Map.Map String String))
  
instance Arbitrary Part where
  arbitrary = sized genPart

genPart :: Int -> Gen Part
genPart n =
  Part
    <$> arbitraryReducedMaybe n -- partText :: Maybe Text
    <*> arbitraryReducedMaybe n -- partInlineData :: Maybe Blob
    <*> arbitraryReducedMaybe n -- partFunctionCall :: Maybe FunctionCall
    <*> arbitraryReducedMaybe n -- partFunctionResponse :: Maybe FunctionResponse
    <*> arbitraryReducedMaybe n -- partFileData :: Maybe FileData
    <*> arbitraryReducedMaybe n -- partExecutableCode :: Maybe ExecutableCode
    <*> arbitraryReducedMaybe n -- partCodeExecutionResult :: Maybe CodeExecutionResult
    <*> arbitraryReducedMaybe n -- partVideoMetadata :: Maybe VideoMetadata
    <*> arbitraryReducedMaybe n -- partThought :: Maybe Bool
    <*> arbitraryReducedMaybe n -- partThoughtSignature :: Maybe ByteArray
    <*> arbitraryReducedMaybe n -- partPartMetadata :: Maybe (Map.Map String (Map.Map String String))
    <*> arbitraryReducedMaybe n -- partMediaResolution :: Maybe MediaResolution
  
instance Arbitrary Permission where
  arbitrary = sized genPermission

genPermission :: Int -> Gen Permission
genPermission n =
  Permission
    <$> arbitraryReducedMaybe n -- permissionName :: Maybe Text
    <*> arbitraryReducedMaybe n -- permissionGranteeType :: Maybe E'GranteeType
    <*> arbitraryReducedMaybe n -- permissionEmailAddress :: Maybe Text
    <*> arbitraryReducedMaybe n -- permissionRole :: Maybe E'Role
  
instance Arbitrary PlaceAnswerSources where
  arbitrary = sized genPlaceAnswerSources

genPlaceAnswerSources :: Int -> Gen PlaceAnswerSources
genPlaceAnswerSources n =
  PlaceAnswerSources
    <$> arbitraryReducedMaybe n -- placeAnswerSourcesReviewSnippets :: Maybe [ReviewSnippet]
  
instance Arbitrary PrebuiltVoiceConfig where
  arbitrary = sized genPrebuiltVoiceConfig

genPrebuiltVoiceConfig :: Int -> Gen PrebuiltVoiceConfig
genPrebuiltVoiceConfig n =
  PrebuiltVoiceConfig
    <$> arbitraryReducedMaybe n -- prebuiltVoiceConfigVoiceName :: Maybe Text
  
instance Arbitrary PredictLongRunningRequest where
  arbitrary = sized genPredictLongRunningRequest

genPredictLongRunningRequest :: Int -> Gen PredictLongRunningRequest
genPredictLongRunningRequest n =
  PredictLongRunningRequest
    <$> arbitraryReducedMaybe n -- predictLongRunningRequestInstances :: Maybe [(Map.Map String String)]
    <*> arbitraryReducedMaybe n -- predictLongRunningRequestParameters :: Maybe (Map.Map String String)
  
instance Arbitrary PredictRequest where
  arbitrary = sized genPredictRequest

genPredictRequest :: Int -> Gen PredictRequest
genPredictRequest n =
  PredictRequest
    <$> arbitraryReducedMaybe n -- predictRequestInstances :: Maybe [(Map.Map String String)]
    <*> arbitraryReducedMaybe n -- predictRequestParameters :: Maybe (Map.Map String String)
  
instance Arbitrary PredictResponse where
  arbitrary = sized genPredictResponse

genPredictResponse :: Int -> Gen PredictResponse
genPredictResponse n =
  PredictResponse
    <$> arbitraryReducedMaybe n -- predictResponsePredictions :: Maybe [(Map.Map String String)]
  
instance Arbitrary PromptFeedback where
  arbitrary = sized genPromptFeedback

genPromptFeedback :: Int -> Gen PromptFeedback
genPromptFeedback n =
  PromptFeedback
    <$> arbitraryReducedMaybe n -- promptFeedbackBlockReason :: Maybe E'BlockReason
    <*> arbitraryReducedMaybe n -- promptFeedbackSafetyRatings :: Maybe [SafetyRating]
  
instance Arbitrary RetrievalConfig where
  arbitrary = sized genRetrievalConfig

genRetrievalConfig :: Int -> Gen RetrievalConfig
genRetrievalConfig n =
  RetrievalConfig
    <$> arbitraryReducedMaybe n -- retrievalConfigLatLng :: Maybe LatLng
    <*> arbitraryReducedMaybe n -- retrievalConfigLanguageCode :: Maybe Text
  
instance Arbitrary RetrievalMetadata where
  arbitrary = sized genRetrievalMetadata

genRetrievalMetadata :: Int -> Gen RetrievalMetadata
genRetrievalMetadata n =
  RetrievalMetadata
    <$> arbitraryReducedMaybe n -- retrievalMetadataGoogleSearchDynamicRetrievalScore :: Maybe Float
  
instance Arbitrary RetrievedContext where
  arbitrary = sized genRetrievedContext

genRetrievedContext :: Int -> Gen RetrievedContext
genRetrievedContext n =
  RetrievedContext
    <$> arbitraryReducedMaybe n -- retrievedContextUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- retrievedContextTitle :: Maybe Text
    <*> arbitraryReducedMaybe n -- retrievedContextText :: Maybe Text
    <*> arbitraryReducedMaybe n -- retrievedContextFileSearchStore :: Maybe Text
  
instance Arbitrary ReviewSnippet where
  arbitrary = sized genReviewSnippet

genReviewSnippet :: Int -> Gen ReviewSnippet
genReviewSnippet n =
  ReviewSnippet
    <$> arbitraryReducedMaybe n -- reviewSnippetReviewId :: Maybe Text
    <*> arbitraryReducedMaybe n -- reviewSnippetGoogleMapsUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- reviewSnippetTitle :: Maybe Text
  
instance Arbitrary SafetyFeedback where
  arbitrary = sized genSafetyFeedback

genSafetyFeedback :: Int -> Gen SafetyFeedback
genSafetyFeedback n =
  SafetyFeedback
    <$> arbitraryReducedMaybe n -- safetyFeedbackRating :: Maybe SafetyRating
    <*> arbitraryReducedMaybe n -- safetyFeedbackSetting :: Maybe SafetySetting
  
instance Arbitrary SafetyRating where
  arbitrary = sized genSafetyRating

genSafetyRating :: Int -> Gen SafetyRating
genSafetyRating n =
  SafetyRating
    <$> arbitraryReducedMaybe n -- safetyRatingCategory :: Maybe E'Category
    <*> arbitraryReducedMaybe n -- safetyRatingProbability :: Maybe E'Probability
    <*> arbitraryReducedMaybe n -- safetyRatingBlocked :: Maybe Bool
  
instance Arbitrary SafetySetting where
  arbitrary = sized genSafetySetting

genSafetySetting :: Int -> Gen SafetySetting
genSafetySetting n =
  SafetySetting
    <$> arbitraryReducedMaybe n -- safetySettingCategory :: Maybe E'Category
    <*> arbitraryReducedMaybe n -- safetySettingThreshold :: Maybe E'Threshold
  
instance Arbitrary Schema where
  arbitrary = sized genSchema

genSchema :: Int -> Gen Schema
genSchema n =
  Schema
    <$> arbitraryReducedMaybe n -- schemaType :: Maybe E'Type
    <*> arbitraryReducedMaybe n -- schemaFormat :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaTitle :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaDescription :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaNullable :: Maybe Bool
    <*> arbitraryReducedMaybe n -- schemaEnum :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- schemaItems :: Maybe Schema
    <*> arbitraryReducedMaybe n -- schemaMaxItems :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaMinItems :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaProperties :: Maybe (Map.Map String Schema)
    <*> arbitraryReducedMaybe n -- schemaRequired :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- schemaMinProperties :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaMaxProperties :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaMinimum :: Maybe Double
    <*> arbitraryReducedMaybe n -- schemaMaximum :: Maybe Double
    <*> arbitraryReducedMaybe n -- schemaMinLength :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaMaxLength :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaPattern :: Maybe Text
    <*> arbitraryReducedMaybe n -- schemaExample :: Maybe (Map.Map String String)
    <*> arbitraryReducedMaybe n -- schemaAnyOf :: Maybe [Schema]
    <*> arbitraryReducedMaybe n -- schemaPropertyOrdering :: Maybe [Text]
    <*> arbitraryReducedMaybe n -- schemaDefault :: Maybe (Map.Map String String)
  
instance Arbitrary SearchEntryPoint where
  arbitrary = sized genSearchEntryPoint

genSearchEntryPoint :: Int -> Gen SearchEntryPoint
genSearchEntryPoint n =
  SearchEntryPoint
    <$> arbitraryReducedMaybe n -- searchEntryPointRenderedContent :: Maybe Text
    <*> arbitraryReducedMaybe n -- searchEntryPointSdkBlob :: Maybe ByteArray
  
instance Arbitrary SemanticRetrieverChunk where
  arbitrary = sized genSemanticRetrieverChunk

genSemanticRetrieverChunk :: Int -> Gen SemanticRetrieverChunk
genSemanticRetrieverChunk n =
  SemanticRetrieverChunk
    <$> arbitraryReducedMaybe n -- semanticRetrieverChunkSource :: Maybe Text
    <*> arbitraryReducedMaybe n -- semanticRetrieverChunkChunk :: Maybe Text
  
instance Arbitrary SemanticRetrieverConfig where
  arbitrary = sized genSemanticRetrieverConfig

genSemanticRetrieverConfig :: Int -> Gen SemanticRetrieverConfig
genSemanticRetrieverConfig n =
  SemanticRetrieverConfig
    <$> arbitraryReducedMaybe n -- semanticRetrieverConfigSource :: Maybe Text
    <*> arbitraryReducedMaybe n -- semanticRetrieverConfigQuery :: Maybe Content
    <*> arbitraryReducedMaybe n -- semanticRetrieverConfigMetadataFilters :: Maybe [MetadataFilter]
    <*> arbitraryReducedMaybe n -- semanticRetrieverConfigMaxChunksCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- semanticRetrieverConfigMinimumRelevanceScore :: Maybe Float
  
instance Arbitrary SpeakerVoiceConfig where
  arbitrary = sized genSpeakerVoiceConfig

genSpeakerVoiceConfig :: Int -> Gen SpeakerVoiceConfig
genSpeakerVoiceConfig n =
  SpeakerVoiceConfig
    <$> arbitraryReducedMaybe n -- speakerVoiceConfigSpeaker :: Maybe Text
    <*> arbitraryReducedMaybe n -- speakerVoiceConfigVoiceConfig :: Maybe VoiceConfig
  
instance Arbitrary SpeechConfig where
  arbitrary = sized genSpeechConfig

genSpeechConfig :: Int -> Gen SpeechConfig
genSpeechConfig n =
  SpeechConfig
    <$> arbitraryReducedMaybe n -- speechConfigVoiceConfig :: Maybe VoiceConfig
    <*> arbitraryReducedMaybe n -- speechConfigMultiSpeakerVoiceConfig :: Maybe MultiSpeakerVoiceConfig
    <*> arbitraryReducedMaybe n -- speechConfigLanguageCode :: Maybe Text
  
instance Arbitrary Status where
  arbitrary = sized genStatus

genStatus :: Int -> Gen Status
genStatus n =
  Status
    <$> arbitraryReducedMaybe n -- statusCode :: Maybe Int
    <*> arbitraryReducedMaybe n -- statusMessage :: Maybe Text
    <*> arbitraryReducedMaybe n -- statusDetails :: Maybe [(Map.Map String (Map.Map String String))]
  
instance Arbitrary StreamableHttpTransport where
  arbitrary = sized genStreamableHttpTransport

genStreamableHttpTransport :: Int -> Gen StreamableHttpTransport
genStreamableHttpTransport n =
  StreamableHttpTransport
    <$> arbitraryReducedMaybe n -- streamableHttpTransportUrl :: Maybe Text
    <*> arbitraryReducedMaybe n -- streamableHttpTransportHeaders :: Maybe (Map.Map String Text)
    <*> arbitraryReducedMaybe n -- streamableHttpTransportTimeout :: Maybe Text
    <*> arbitraryReducedMaybe n -- streamableHttpTransportSseReadTimeout :: Maybe Text
    <*> arbitraryReducedMaybe n -- streamableHttpTransportTerminateOnClose :: Maybe Bool
  
instance Arbitrary StringList where
  arbitrary = sized genStringList

genStringList :: Int -> Gen StringList
genStringList n =
  StringList
    <$> arbitraryReducedMaybe n -- stringListValues :: Maybe [Text]
  
instance Arbitrary TextCompletion where
  arbitrary = sized genTextCompletion

genTextCompletion :: Int -> Gen TextCompletion
genTextCompletion n =
  TextCompletion
    <$> arbitraryReducedMaybe n -- textCompletionOutput :: Maybe Text
    <*> arbitraryReducedMaybe n -- textCompletionSafetyRatings :: Maybe [SafetyRating]
    <*> arbitraryReducedMaybe n -- textCompletionCitationMetadata :: Maybe CitationMetadata
  
instance Arbitrary TextPrompt where
  arbitrary = sized genTextPrompt

genTextPrompt :: Int -> Gen TextPrompt
genTextPrompt n =
  TextPrompt
    <$> arbitraryReducedMaybe n -- textPromptText :: Maybe Text
  
instance Arbitrary ThinkingConfig where
  arbitrary = sized genThinkingConfig

genThinkingConfig :: Int -> Gen ThinkingConfig
genThinkingConfig n =
  ThinkingConfig
    <$> arbitraryReducedMaybe n -- thinkingConfigIncludeThoughts :: Maybe Bool
    <*> arbitraryReducedMaybe n -- thinkingConfigThinkingBudget :: Maybe Int
    <*> arbitraryReducedMaybe n -- thinkingConfigThinkingLevel :: Maybe E'ThinkingLevel
  
instance Arbitrary Tool where
  arbitrary = sized genTool

genTool :: Int -> Gen Tool
genTool n =
  Tool
    <$> arbitraryReducedMaybe n -- toolFunctionDeclarations :: Maybe [FunctionDeclaration]
    <*> arbitraryReducedMaybe n -- toolGoogleSearchRetrieval :: Maybe GoogleSearchRetrieval
    <*> arbitraryReducedMaybeValue n -- toolCodeExecution :: Maybe A.Value
    <*> arbitraryReducedMaybe n -- toolGoogleSearch :: Maybe GoogleSearch
    <*> arbitraryReducedMaybe n -- toolComputerUse :: Maybe ComputerUse
    <*> arbitraryReducedMaybeValue n -- toolUrlContext :: Maybe A.Value
    <*> arbitraryReducedMaybe n -- toolFileSearch :: Maybe FileSearch
    <*> arbitraryReducedMaybe n -- toolMcpServers :: Maybe [McpServer]
    <*> arbitraryReducedMaybe n -- toolGoogleMaps :: Maybe GoogleMaps
  
instance Arbitrary ToolConfig where
  arbitrary = sized genToolConfig

genToolConfig :: Int -> Gen ToolConfig
genToolConfig n =
  ToolConfig
    <$> arbitraryReducedMaybe n -- toolConfigFunctionCallingConfig :: Maybe FunctionCallingConfig
    <*> arbitraryReducedMaybe n -- toolConfigRetrievalConfig :: Maybe RetrievalConfig
  
instance Arbitrary TopCandidates where
  arbitrary = sized genTopCandidates

genTopCandidates :: Int -> Gen TopCandidates
genTopCandidates n =
  TopCandidates
    <$> arbitraryReducedMaybe n -- topCandidatesCandidates :: Maybe [LogprobsResultCandidate]
  
instance Arbitrary TransferOwnershipRequest where
  arbitrary = sized genTransferOwnershipRequest

genTransferOwnershipRequest :: Int -> Gen TransferOwnershipRequest
genTransferOwnershipRequest n =
  TransferOwnershipRequest
    <$> arbitraryReducedMaybe n -- transferOwnershipRequestEmailAddress :: Maybe Text
  
instance Arbitrary TunedModel where
  arbitrary = sized genTunedModel

genTunedModel :: Int -> Gen TunedModel
genTunedModel n =
  TunedModel
    <$> arbitraryReducedMaybe n -- tunedModelTunedModelSource :: Maybe TunedModelSource
    <*> arbitraryReducedMaybe n -- tunedModelBaseModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelName :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelDescription :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelTemperature :: Maybe Float
    <*> arbitraryReducedMaybe n -- tunedModelTopP :: Maybe Float
    <*> arbitraryReducedMaybe n -- tunedModelTopK :: Maybe Int
    <*> arbitraryReducedMaybe n -- tunedModelState :: Maybe E'State4
    <*> arbitraryReducedMaybe n -- tunedModelCreateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelUpdateTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelTuningTask :: Maybe TuningTask
    <*> arbitraryReducedMaybe n -- tunedModelReaderProjectNumbers :: Maybe [Text]
  
instance Arbitrary TunedModelSource where
  arbitrary = sized genTunedModelSource

genTunedModelSource :: Int -> Gen TunedModelSource
genTunedModelSource n =
  TunedModelSource
    <$> arbitraryReducedMaybe n -- tunedModelSourceTunedModel :: Maybe Text
    <*> arbitraryReducedMaybe n -- tunedModelSourceBaseModel :: Maybe Text
  
instance Arbitrary TuningExample where
  arbitrary = sized genTuningExample

genTuningExample :: Int -> Gen TuningExample
genTuningExample n =
  TuningExample
    <$> arbitraryReducedMaybe n -- tuningExampleTextInput :: Maybe Text
    <*> arbitraryReducedMaybe n -- tuningExampleOutput :: Maybe Text
  
instance Arbitrary TuningExamples where
  arbitrary = sized genTuningExamples

genTuningExamples :: Int -> Gen TuningExamples
genTuningExamples n =
  TuningExamples
    <$> arbitraryReducedMaybe n -- tuningExamplesExamples :: Maybe [TuningExample]
  
instance Arbitrary TuningSnapshot where
  arbitrary = sized genTuningSnapshot

genTuningSnapshot :: Int -> Gen TuningSnapshot
genTuningSnapshot n =
  TuningSnapshot
    <$> arbitraryReducedMaybe n -- tuningSnapshotStep :: Maybe Int
    <*> arbitraryReducedMaybe n -- tuningSnapshotEpoch :: Maybe Int
    <*> arbitraryReducedMaybe n -- tuningSnapshotMeanLoss :: Maybe Float
    <*> arbitraryReducedMaybe n -- tuningSnapshotComputeTime :: Maybe Text
  
instance Arbitrary TuningTask where
  arbitrary = sized genTuningTask

genTuningTask :: Int -> Gen TuningTask
genTuningTask n =
  TuningTask
    <$> arbitraryReducedMaybe n -- tuningTaskStartTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- tuningTaskCompleteTime :: Maybe Text
    <*> arbitraryReducedMaybe n -- tuningTaskSnapshots :: Maybe [TuningSnapshot]
    <*> arbitraryReducedMaybe n -- tuningTaskTrainingData :: Maybe Dataset
    <*> arbitraryReducedMaybe n -- tuningTaskHyperparameters :: Maybe Hyperparameters
  
instance Arbitrary UploadToFileSearchStoreRequest where
  arbitrary = sized genUploadToFileSearchStoreRequest

genUploadToFileSearchStoreRequest :: Int -> Gen UploadToFileSearchStoreRequest
genUploadToFileSearchStoreRequest n =
  UploadToFileSearchStoreRequest
    <$> arbitraryReducedMaybe n -- uploadToFileSearchStoreRequestDisplayName :: Maybe Text
    <*> arbitraryReducedMaybe n -- uploadToFileSearchStoreRequestCustomMetadata :: Maybe [CustomMetadata]
    <*> arbitraryReducedMaybe n -- uploadToFileSearchStoreRequestChunkingConfig :: Maybe ChunkingConfig
    <*> arbitraryReducedMaybe n -- uploadToFileSearchStoreRequestMimeType :: Maybe Text
  
instance Arbitrary UrlContextMetadata where
  arbitrary = sized genUrlContextMetadata

genUrlContextMetadata :: Int -> Gen UrlContextMetadata
genUrlContextMetadata n =
  UrlContextMetadata
    <$> arbitraryReducedMaybe n -- urlContextMetadataUrlMetadata :: Maybe [UrlMetadata]
  
instance Arbitrary UrlMetadata where
  arbitrary = sized genUrlMetadata

genUrlMetadata :: Int -> Gen UrlMetadata
genUrlMetadata n =
  UrlMetadata
    <$> arbitraryReducedMaybe n -- urlMetadataRetrievedUrl :: Maybe Text
    <*> arbitraryReducedMaybe n -- urlMetadataUrlRetrievalStatus :: Maybe E'UrlRetrievalStatus
  
instance Arbitrary UsageMetadata where
  arbitrary = sized genUsageMetadata

genUsageMetadata :: Int -> Gen UsageMetadata
genUsageMetadata n =
  UsageMetadata
    <$> arbitraryReducedMaybe n -- usageMetadataPromptTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- usageMetadataCachedContentTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- usageMetadataCandidatesTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- usageMetadataToolUsePromptTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- usageMetadataThoughtsTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- usageMetadataTotalTokenCount :: Maybe Int
    <*> arbitraryReducedMaybe n -- usageMetadataPromptTokensDetails :: Maybe [ModalityTokenCount]
    <*> arbitraryReducedMaybe n -- usageMetadataCacheTokensDetails :: Maybe [ModalityTokenCount]
    <*> arbitraryReducedMaybe n -- usageMetadataCandidatesTokensDetails :: Maybe [ModalityTokenCount]
    <*> arbitraryReducedMaybe n -- usageMetadataToolUsePromptTokensDetails :: Maybe [ModalityTokenCount]
  
instance Arbitrary VideoFileMetadata where
  arbitrary = sized genVideoFileMetadata

genVideoFileMetadata :: Int -> Gen VideoFileMetadata
genVideoFileMetadata n =
  VideoFileMetadata
    <$> arbitraryReducedMaybe n -- videoFileMetadataVideoDuration :: Maybe Text
  
instance Arbitrary VideoMetadata where
  arbitrary = sized genVideoMetadata

genVideoMetadata :: Int -> Gen VideoMetadata
genVideoMetadata n =
  VideoMetadata
    <$> arbitraryReducedMaybe n -- videoMetadataStartOffset :: Maybe Text
    <*> arbitraryReducedMaybe n -- videoMetadataEndOffset :: Maybe Text
    <*> arbitraryReducedMaybe n -- videoMetadataFps :: Maybe Double
  
instance Arbitrary VoiceConfig where
  arbitrary = sized genVoiceConfig

genVoiceConfig :: Int -> Gen VoiceConfig
genVoiceConfig n =
  VoiceConfig
    <$> arbitraryReducedMaybe n -- voiceConfigPrebuiltVoiceConfig :: Maybe PrebuiltVoiceConfig
  
instance Arbitrary Web where
  arbitrary = sized genWeb

genWeb :: Int -> Gen Web
genWeb n =
  Web
    <$> arbitraryReducedMaybe n -- webUri :: Maybe Text
    <*> arbitraryReducedMaybe n -- webTitle :: Maybe Text
  
instance Arbitrary WhiteSpaceConfig where
  arbitrary = sized genWhiteSpaceConfig

genWhiteSpaceConfig :: Int -> Gen WhiteSpaceConfig
genWhiteSpaceConfig n =
  WhiteSpaceConfig
    <$> arbitraryReducedMaybe n -- whiteSpaceConfigMaxTokensPerChunk :: Maybe Int
    <*> arbitraryReducedMaybe n -- whiteSpaceConfigMaxOverlapTokens :: Maybe Int
  



instance Arbitrary E'Alt where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'AnswerStyle where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Behavior where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'BlockReason where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'BlockReason2 where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Category where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Environment where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'FinishReason where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'GranteeType where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Language where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Level where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'MediaResolution where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Modality where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Mode where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Mode2 where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Operation where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Outcome where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Probability where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Reason where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'ResponseModalities where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Role where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Scheduling where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Source where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'State where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'State2 where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'State3 where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'State4 where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'State5 where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'TaskType where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'ThinkingLevel where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Threshold where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Type where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'UrlRetrievalStatus where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary E'Xgafv where
  arbitrary = arbitraryBoundedEnum

