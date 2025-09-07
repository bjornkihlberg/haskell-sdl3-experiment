module Mesh (
  MeshData (..),
  AttributeData (..),
  loadGLTFMeshData,
) where

import Control.Exception qualified as Exception
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.ByteString qualified as BS
import Data.Foldable qualified as Foldable
import Data.HashMap.Strict qualified as HS
import Data.Text (Text)
import Data.Traversable qualified as Traversable
import Data.Vector ((!))
import Data.Word (Word32)
import Foreign qualified
import Foreign.C qualified as C
import GLTF (GLTF)
import GLTF qualified hiding (GLTF)
import Linear qualified

data AttributeData
  = ScalarAttribute [C.CFloat]
  | Vec2Attribute [Linear.V2 C.CFloat]
  | Vec3Attribute [Linear.V3 C.CFloat]
  | Vec4Attribute [Linear.V4 C.CFloat]
  deriving (Show)

attributeLength :: AttributeData -> Word32
attributeLength =
  toEnum . \case
    ScalarAttribute xs -> length xs
    Vec2Attribute xs -> length xs
    Vec3Attribute xs -> length xs
    Vec4Attribute xs -> length xs

data MeshData = MeshData
  { indexData :: [C.CUShort]
  , indexCount :: Word32
  , vertexData :: HS.HashMap Text AttributeData
  , vertexCount :: Word32
  }
  deriving (Show)

peekByteString :: forall a. (Foreign.Storable a) => BS.ByteString -> IO [a]
peekByteString rawData = BS.useAsCStringLen rawData \(Foreign.castPtr @C.CChar @a -> dataPtr, n) ->
  Exception.assert (n `mod` Foreign.sizeOf @a undefined == 0) $
    Foreign.peekArray (n `div` Foreign.sizeOf @a undefined) dataPtr

loadGLTFMeshData :: FilePath -> IO (Maybe (HS.HashMap Text MeshData))
loadGLTFMeshData fp = runMaybeT do
  gltf :: GLTF <- MaybeT $ GLTF.loadFile $ "./meshes/" <> fp
  Trans.lift do
    Exception.assert (Foldable.length gltf.buffers == 1) $ pure ()
    buffer :: BS.ByteString <- BS.readFile $ "./meshes/" <> (gltf.buffers ! 0).uri

    HS.fromList <$> Traversable.for (Foldable.toList gltf.meshes) \(mesh :: GLTF.Mesh) -> do
      Exception.assert (Foldable.length mesh.primitives == 1) $ pure ()

      let GLTF.Primitive{attributes, indices} = mesh.primitives ! 0
          indicesAccessor :: GLTF.Accessor = gltf.accessors ! fromEnum indices
      Exception.assert (indicesAccessor.attributeType == GLTF.Index) $ pure ()

      let indexCount :: Word32 = indicesAccessor.count
      Exception.assert (mod indexCount 3 == 0) $ pure ()

      GLTF.BufferView{target = GLTF.ElementBuffer, buffer = 0, byteOffset = indices0, byteLength = indicesN} <-
        pure $ gltf.bufferViews ! fromEnum indicesAccessor.bufferView
      Exception.assert (indicesN == indexCount * 2) $ pure ()

      let rawIndexData = BS.take (fromEnum indicesN) $ BS.drop (fromEnum indices0) buffer
      Exception.assert (BS.length rawIndexData == fromEnum indicesN) $ pure ()

      indexData :: [C.CUShort] <- peekByteString rawIndexData
      Exception.assert (length indexData == fromEnum indexCount) $ pure ()

      attributeData :: HS.HashMap Text (Word32, AttributeData) <-
        Traversable.for attributes \((gltf.accessors !) . fromEnum -> GLTF.Accessor{attributeType, bufferView, count}) -> do
          let GLTF.BufferView{buffer = bix, byteLength, byteOffset, target} = gltf.bufferViews ! fromEnum bufferView
          Exception.assert (bix == 0) $ pure ()
          Exception.assert (target == GLTF.ArrayBuffer) $ pure ()
          let rawData :: BS.ByteString = BS.take (fromEnum byteLength) $ BS.drop (fromEnum byteOffset) buffer
          (n :: Word32, attributeData :: AttributeData) <- case attributeType of
            GLTF.FloatScalar -> (1,) . ScalarAttribute <$> peekByteString @C.CFloat rawData
            GLTF.FloatVec2 -> (2,) . Vec2Attribute <$> peekByteString @(Linear.V2 C.CFloat) rawData
            GLTF.FloatVec3 -> (3,) . Vec3Attribute <$> peekByteString @(Linear.V3 C.CFloat) rawData
            GLTF.FloatVec4 -> (4,) . Vec4Attribute <$> peekByteString @(Linear.V4 C.CFloat) rawData
            GLTF.Index -> error "GLTF.Index is not a valid vertex attribute type"
          Exception.assert (fromEnum byteLength == BS.length rawData) $ pure ()
          Exception.assert (byteLength == count * n * 4) $ pure ()
          Exception.assert (attributeLength attributeData == count) $ pure ()
          pure (count, attributeData)

      vertexCount : vertexCounts <- pure $ fst <$> Foldable.toList attributeData
      Exception.assert (all (== vertexCount) vertexCounts) $ pure ()
      let vertexData :: HS.HashMap Text AttributeData = snd <$> attributeData

      pure (mesh.name :: Text, MeshData{indexData, indexCount, vertexData, vertexCount})
