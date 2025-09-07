module Main where

import Control.Arrow ((>>>))
import Control.Arrow qualified as Arrow
import Control.Monad qualified as Control
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.MSF qualified as Trans.MSF
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.MonadicStreamFunction (MSF)
import Data.MonadicStreamFunction qualified as MSF hiding (MSF)
import Data.Text (Text)
import Data.Word (Word32, Word64)
import Foreign qualified
import Foreign.C qualified as C
import Foreign.Storable.Generic (W (W))
import Graphics qualified
import Linear qualified
import MSF.Camera (Camera (..))
import MSF.Camera qualified as Camera
import Mesh qualified
import SDL qualified

-- https://www.youtube.com/playlist?list=PLI3kBEQ3yd-CbQfRchF70BPLF9G1HEzhy
-- https://github.com/TheSpydog/SDL_gpu_examples
-- https://hackage.haskell.org/package/inline-c
-- https://wiki.libsdl.org/SDL3/CategoryGPU
-- https://github.com/manjaroman2/pressuresim_sdl3_gpu_examples/blob/main/instance-indexed.c
-- https://hackage.haskell.org/package/linear

stage :: String -> IO ()
stage msg = putStrLn $ "\x1b[;32m" <> msg <> "\x1b[;0m"

sizeofFloat :: Word32
sizeofFloat = 4

sizeofUnsignedShort :: Word32
sizeofUnsignedShort = 2

type VertexPositionRepr = Linear.V3 C.CFloat
type VertexNormalRepr = Linear.V3 C.CFloat
type VertexTexcoordRepr = Linear.V2 C.CFloat
type InstancePositionRepr = Linear.V3 C.CFloat

type VertexRepr = W (VertexPositionRepr, VertexNormalRepr, VertexTexcoordRepr)
type InstanceRepr = InstancePositionRepr

vertex :: VertexPositionRepr -> VertexNormalRepr -> VertexTexcoordRepr -> VertexRepr
vertex position normal texcoord = W $ coerce (position, normal, texcoord)

data MeshGPUBufferReference = MeshGPUBufferReference
  { indexCount :: Word32
  , firstIndex :: Word32
  , vertexIndex :: Word32
  }

main :: IO ()
main = Graphics.runGraphics Graphics.Config{title = "Hello, Graphics!", width = 1280, height = 720, debugMode = True} do
  (vertexGPUBuffer :: SDL.GPUBuffer, indexGPUBuffer :: SDL.GPUBuffer, meshGPUBufferReferences :: HM.HashMap Text MeshGPUBufferReference) <- do
    Just (meshesData :: HM.HashMap Text Mesh.MeshData) <- liftIO $ Mesh.loadGLTFMeshData "roompoc.gltf"
    (reverse -> vertexBufferData :: [VertexRepr], indexBufferData :: [C.CUShort], meshGPUBufferReferences :: HM.HashMap Text MeshGPUBufferReference, _, _) <-
      Control.foldM
        ( \(vertexBufferData, indexBufferData, refacc, firstIndex :: Word32, vertexIndex :: Word32) (meshName :: Text, meshData :: Mesh.MeshData) -> do
            Just (Mesh.Vec3Attribute vertexPositionData) <- pure $ HM.lookup "POSITION" meshData.vertexData
            Just (Mesh.Vec3Attribute vertexNormalData) <- pure $ HM.lookup "NORMAL" meshData.vertexData
            Just (Mesh.Vec2Attribute vertexTexcoordData) <- pure $ HM.lookup "TEXCOORD_0" meshData.vertexData
            pure
              ( let loop :: [VertexRepr] -> ([VertexPositionRepr], [VertexNormalRepr], [VertexTexcoordRepr]) -> [VertexRepr]
                    loop acc = \case
                      ([], [], []) -> acc
                      (x0 : xs0, x1 : xs1, x2 : xs2) -> loop (vertex x0 x1 x2 : acc) (xs0, xs1, xs2)
                      _ -> error "something went wrong here"
                 in loop vertexBufferData (vertexPositionData, vertexNormalData, vertexTexcoordData)
              , indexBufferData <> meshData.indexData
              , HM.insert meshName MeshGPUBufferReference{indexCount = meshData.indexCount, firstIndex, vertexIndex} refacc
              , firstIndex + meshData.indexCount
              , vertexIndex + meshData.vertexCount
              )
        )
        ([], [], HM.empty, 0, 0)
        (HM.toList meshesData)

    vertexGPUBuffer <- Graphics.staticGPUBuffer @VertexRepr [SDL.GPUBufferUsageFlagsVertex] vertexBufferData
    indexGPUBuffer <- Graphics.staticGPUBuffer @C.CUShort [SDL.GPUBufferUsageFlagsIndex] indexBufferData

    pure (vertexGPUBuffer, indexGPUBuffer, meshGPUBufferReferences)

  -- Just (_world :: World) <- pure $ genWorld 1234

  Control.unless (["wall01", "wall02", "floor01", "floor02"] `HS.isSubsetOf` HM.keysSet meshGPUBufferReferences) $
    error "missing meshes"

  instanceGPUBuffer :: SDL.GPUBuffer <-
    Graphics.staticGPUBuffer @InstanceRepr
      [SDL.GPUBufferUsageFlagsVertex]
      [ Linear.V3 0.0 0.0 0.0
      , Linear.V3 2.0 0.0 0.0
      , Linear.V3 0.0 2.0 0.0
      ]

  indirectGPUBuffer :: SDL.GPUBuffer <- do
    Just (mesh01Ref :: MeshGPUBufferReference) <- pure $ HM.lookup "floor01" meshGPUBufferReferences
    Just (mesh02Ref :: MeshGPUBufferReference) <- pure $ HM.lookup "floor02" meshGPUBufferReferences
    Graphics.staticGPUBuffer @SDL.GPUIndexedIndirectDrawCommand
      [SDL.GPUBufferUsageFlagsIndirect]
      [ SDL.GPUIndexedIndirectDrawCommand
          { num_indices = mesh01Ref.indexCount
          , num_instances = 2
          , first_index = mesh01Ref.firstIndex
          , vertex_offset = mesh01Ref.vertexIndex
          , first_instance = 0
          }
      , SDL.GPUIndexedIndirectDrawCommand
          { num_indices = mesh02Ref.indexCount
          , num_instances = 1
          , first_index = mesh02Ref.firstIndex
          , vertex_offset = mesh02Ref.vertexIndex
          , first_instance = 2
          }
      ]

  device <- Graphics.getDevice
  window <- Graphics.getWindow
  (windowWidth, windowHeight) <- Graphics.getWindowSize

  textureAtlas :: SDL.GPUTexture <- Graphics.staticGPUSamplerTexture "roompoc256.png"

  mainGP :: SDL.GPUGraphicsPipeline <- do
    (Graphics.colorFormatFromGPUTextureFormat -> format) <- liftIO $ SDL.getGPUSwapchainTextureFormat device window
    vertexShader :: BS.ByteString <- liftIO $ BS.readFile "shader.vert"
    fragmentShader :: BS.ByteString <- liftIO $ BS.readFile "shader.frag"
    Graphics.graphicsPipeline
      "mainGP"
      Graphics.GraphicsPipeline
        { vertexShader
        , fragmentShader
        , vertexShaderUniformCount = 1
        , fragmentShaderSamplerCount = 1
        , primitiveType = Graphics.Triangle
        , wireFrame = False
        , culling = Just Graphics.Back
        , depthTesting = Just Graphics.DepthTesting{write = True, comparison = Graphics.Lt}
        , colorTargets = [Graphics.ColorTarget{format, blending = Nothing}]
        , vertexAttributeFormats = [Graphics.Vec3, Graphics.Vec3, Graphics.Vec2]
        , instanceAttributeFormats = [Graphics.Vec3]
        }

  Just (textureSampler :: SDL.GPUSampler) <-
    liftIO $
      SDL.createGPUSampler
        device
        SDL.GPUSamplerCreateInfo
          { min_filter = SDL.GPUFilterNearest
          , mag_filter = SDL.GPUFilterNearest
          , mipmap_mode = SDL.GPUSamplerMipmapModeNearest
          , address_mode_u = SDL.GPUSamplerAddressModeRepeat
          , address_mode_v = SDL.GPUSamplerAddressModeRepeat
          , address_mode_w = SDL.GPUSamplerAddressModeRepeat
          , mip_lod_bias = 0.0
          , max_anisotropy = Nothing
          , compare_op = SDL.GPUCompareOpInvalid
          , min_lod = 0.0
          , max_lod = 0.0
          , enable_compare = False
          }

  Just (depthTexture :: SDL.GPUTexture) <-
    liftIO $
      SDL.createGPUTexture
        device
        SDL.GPUTextureCreateInfo
          { typ = SDL.GPUTextureType2D
          , format = SDL.D32_FLOAT
          , usage = [SDL.GPUTextureUsageFlagsDepthStencilTarget]
          , width = windowWidth
          , height = windowHeight
          , layer_count_or_depth = 1
          , num_levels = 1
          , sample_count = SDL.GPUSampleCount1
          }

  liftIO do
    let
      render :: Linear.M44 Float -> IO ()
      render cameraMatrix = do
        Just (cmd :: SDL.GPUCommandBuffer) <- SDL.acquireGPUCommandBuffer device
        Just (Just (swapchainTexture :: SDL.GPUTexture)) <- SDL.waitAndAcquireGPUSwapchainTexture cmd window
        renderPass :: SDL.GPURenderPass <-
          SDL.beginGPURenderPass
            cmd
            [ SDL.GPUColorTargetInfo
                { texture = swapchainTexture
                , mip_level = 0
                , layer_or_depth_plane = 0
                , clear_color = SDL.FColor{r = 0.2, g = 0.2, b = 0.2, a = 1.0}
                , load_op = SDL.GPULoadOpClear
                , store_op = SDL.GPUStoreOpStore
                , resolve_texture = Nothing
                , resolve_mip_level = 0
                , resolve_layer = 0
                , cycle = False
                , cycle_resolve_texture = False
                }
            ]
            $ Just
              SDL.GPUDepthStencilTargetInfo
                { texture = depthTexture
                , clear_depth = 1.0
                , load_op = SDL.GPULoadOpClear
                , store_op = SDL.GPUStoreOpStore
                , stencil_load_op = SDL.GPULoadOpDontCare
                , stencil_store_op = SDL.GPUStoreOpDontCare
                , cycle = False
                , clear_stencil = 0
                }

        let sizeOfM44 :: Int = Foreign.sizeOf @(Linear.M44 C.CFloat) undefined

        Foreign.allocaBytesAligned @() sizeOfM44 16 \ptr -> do
          Foreign.poke @(Linear.M44 C.CFloat) (Foreign.plusPtr ptr 0) $ coerce cameraMatrix
          SDL.pushGPUVertexUniformData cmd 0 ptr $ toEnum sizeOfM44

        SDL.bindGPUVertexBuffers renderPass 0 [SDL.GPUBufferBinding{buffer = vertexGPUBuffer, offset = 0}]
        SDL.bindGPUVertexBuffers renderPass 1 [SDL.GPUBufferBinding{buffer = instanceGPUBuffer, offset = 0}]
        SDL.bindGPUIndexBuffer renderPass SDL.GPUBufferBinding{buffer = indexGPUBuffer, offset = 0} SDL.GPUIndexElementSize16Bit
        SDL.bindGPUFragmentSamplers renderPass 0 [SDL.GPUTextureSamplerBinding{texture = textureAtlas, sampler = textureSampler}]

        SDL.bindGPUGraphicsPipeline renderPass mainGP

        SDL.drawGPUIndexedPrimitivesIndirect renderPass indirectGPUBuffer 0 2

        SDL.endGPURenderPass renderPass
        True <- SDL.submitGPUCommandBuffer cmd
        pure ()

    let inputS :: MSF IO () (Word64, [SDL.Event])
        inputS =
          MSF.constM do
            let loop :: [SDL.Event] -> IO [SDL.Event]
                loop acc =
                  SDL.pollEvent >>= \case
                    Nothing -> pure $ reverse acc
                    Just e -> loop (e : acc)
            (,) <$> SDL.getTicks <*> loop []

        quitEventHandlingS :: (Monad m) => MSF (MaybeT m) [SDL.Event] [SDL.Event]
        quitEventHandlingS = Trans.MSF.exitWhen (elem SDL.QuitEvent)

        sdlEventToCameraEventFoldler :: ([Camera.Event], (Bool, Bool, Bool, Bool)) -> SDL.Event -> ([Camera.Event], (Bool, Bool, Bool, Bool))
        sdlEventToCameraEventFoldler (acc :: [Camera.Event], s@(isShiftPressed :: Bool, isMiddlePressed :: Bool, isOrbiting :: Bool, isPanning :: Bool)) = \case
          SDL.KeyboardEvent{scancode = 225, repeat = False, down} -> (acc, (down, isMiddlePressed, isOrbiting, isPanning))
          SDL.MouseMotionEvent{relative}
            | isPanning -> (Camera.PanEvent relative : acc, s)
            | isOrbiting -> (Camera.OrbitEvent relative : acc, s)
          SDL.MouseButtonEvent{button = 2, down} ->
            (acc, (isShiftPressed, down, not isShiftPressed && down, isShiftPressed && down))
          SDL.MouseWheelEvent{amount} | not isShiftPressed && not isMiddlePressed -> (Camera.ZoomEvent amount : acc, s)
          _ -> (acc, s)

        cameraEventsS :: (Monad m) => MSF m [SDL.Event] [Camera.Event]
        cameraEventsS = MSF.feedback (False, False, False, False) $ Arrow.arr \(events :: [SDL.Event], s :: (Bool, Bool, Bool, Bool)) ->
          Arrow.first @(->) reverse $ foldl sdlEventToCameraEventFoldler ([], s) events

        cameraS :: (Monad m) => MSF m [Camera.Event] (Linear.M44 Float)
        cameraS =
          Camera.matrixS
            Camera.Config
              { fov = 0.5
              , minDistance = 0.001
              , maxDistance = 1000.0
              , width = windowWidth
              , height = windowHeight
              , minZoomAmount = -2.0
              , zoomSpeed = 0.2
              }
            Camera{target = 0.0, zRotation = 0.0, xRotation = 0.1, distance = 10.0}

        renderS :: MSF IO (Linear.M44 Float) ()
        renderS = MSF.arrM render

        gameS :: (Monad m) => MSF (MaybeT m) (Word64, [SDL.Event]) (Linear.M44 Float)
        gameS = Arrow.arr snd >>> quitEventHandlingS >>> cameraEventsS >>> cameraS

    Trans.MSF.reactimateMaybe (MSF.liftTransS inputS >>> gameS >>> MSF.liftTransS renderS)

    SDL.releaseGPUSampler device textureSampler

    stage "Done!"

  pure ()
