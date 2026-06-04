{-# OPTIONS_GHC -Wno-orphans #-}

module Api.ApiDocs.OpenApi () where

import Autodocodec.OpenAPI (declareNamedSchemaViaCodec)
import Data.OpenApi (ToParamSchema (..), ToSchema (..))
import Gitlab.Branch
import Gitlab.Group
import Gitlab.Job
import Gitlab.Lib
import Gitlab.MergeRequest
import Gitlab.Meta
import Gitlab.Project

instance ToParamSchema (Id a) where
  toParamSchema _ = mempty -- todo

instance ToSchema Version where
  declareNamedSchema = declareNamedSchemaViaCodec

instance ToSchema Metadata where
  declareNamedSchema = declareNamedSchemaViaCodec

instance ToSchema Project where
  declareNamedSchema = declareNamedSchemaViaCodec

instance ToSchema Job where
  declareNamedSchema = declareNamedSchemaViaCodec

instance ToSchema Group where
  declareNamedSchema = declareNamedSchemaViaCodec

instance ToSchema MergeRequest where
  declareNamedSchema = declareNamedSchemaViaCodec

instance ToSchema Branch where
  declareNamedSchema = declareNamedSchemaViaCodec
