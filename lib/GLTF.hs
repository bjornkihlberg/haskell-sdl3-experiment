module GLTF where

import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.HashMap.Strict qualified as HS
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Word (Word32)

data Primitive = Primitive
  { attributes :: HS.HashMap Text Word32
  , indices :: Word32
  }

instance Aeson.FromJSON Primitive where
  parseJSON = Aeson.withObject "GLTF.Primitive" \o -> do
    attributes <- o .: "attributes"
    indices <- o .: "indices"
    pure Primitive{attributes, indices}

data Mesh = Mesh
  { name :: Text
  , primitives :: Vector Primitive
  }

instance Aeson.FromJSON Mesh where
  parseJSON = Aeson.withObject "GLTF.Mesh" \o -> do
    name <- o .: "name"
    primitives <- o .: "primitives"
    pure Mesh{name, primitives}

data AttributeType
  = FloatScalar
  | FloatVec2
  | FloatVec3
  | FloatVec4
  | Index
  deriving (Eq)

data Accessor = Accessor
  { bufferView :: Word32
  , count :: Word32
  , attributeType :: AttributeType
  }

instance Aeson.FromJSON Accessor where
  parseJSON = Aeson.withObject "GLTF.Accessor" \o -> do
    bufferView <- o .: "bufferView"
    count <- o .: "count"
    componentType :: Word32 <- o .: "componentType"
    typ :: String <- o .: "type"
    Just (attributeType :: AttributeType) <-
      pure case (componentType, typ) of
        (5126, "SCALAR") -> Just FloatScalar
        (5126, "VEC2") -> Just FloatVec2
        (5126, "VEC3") -> Just FloatVec3
        (5126, "VEC4") -> Just FloatVec4
        (5123, "SCALAR") -> Just Index
        _ -> Nothing
    pure Accessor{bufferView, count, attributeType}

data BufferTarget = ArrayBuffer | ElementBuffer
  deriving (Eq)

data BufferView = BufferView
  { buffer :: Word32
  , byteLength :: Word32
  , byteOffset :: Word32
  , target :: BufferTarget
  }

instance Aeson.FromJSON BufferView where
  parseJSON = Aeson.withObject "GLTF.BufferView" \o -> do
    buffer <- o .: "buffer"
    byteLength <- o .: "byteLength"
    byteOffset <- o .: "byteOffset"
    Just (target :: BufferTarget) <- do
      target :: Word32 <- o .: "target"
      pure case target of
        34962 -> Just ArrayBuffer
        34963 -> Just ElementBuffer
        _ -> Nothing
    pure BufferView{buffer, byteLength, byteOffset, target}

data BufferRef = BufferRef
  { byteLength :: Word32
  , uri :: FilePath
  }

instance Aeson.FromJSON BufferRef where
  parseJSON = Aeson.withObject "GLTF.BufferRef" \o -> do
    byteLength <- o .: "byteLength"
    uri <- o .: "uri"
    pure BufferRef{byteLength, uri}

data GLTF = GLTF
  { meshes :: Vector Mesh
  , accessors :: Vector Accessor
  , bufferViews :: Vector BufferView
  , buffers :: Vector BufferRef
  }

instance Aeson.FromJSON GLTF where
  parseJSON = Aeson.withObject "GLTF" \o -> do
    meshes <- o .: "meshes"
    accessors <- o .: "accessors"
    bufferViews <- o .: "bufferViews"
    buffers <- o .: "buffers"
    pure GLTF{meshes, accessors, bufferViews, buffers}

loadFile :: FilePath -> IO (Maybe GLTF)
loadFile = Aeson.decodeFileStrict
