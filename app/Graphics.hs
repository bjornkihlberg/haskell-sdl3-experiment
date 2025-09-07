module Graphics (
  Config (..),
  Graphics,
  PrimitiveType (..),
  Culling (..),
  DepthComparison (..),
  DepthTesting (..),
  AttributeFormat (..),
  GraphicsPipeline (..),
  ColorFormat (..),
  ColorBlending (..),
  ColorTarget (..),
  runGraphics,
  getDevice,
  getWindow,
  getWindowSize,
  staticGPUBuffer,
  staticGPUSamplerTexture,
  graphicsPipeline,
  colorFormatFromGPUTextureFormat,
) where

import Control.Exception qualified as Exception
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Control.Monad.Trans.Reader (ReaderT (runReaderT))
import Control.Monad.Trans.Reader qualified as Reader
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe qualified as Maybe
import Data.Vector qualified as Vector
import Data.Word (Word32)
import Foreign qualified
import Foreign.C qualified as C
import SDL qualified
import SDL.Image qualified
import Shader qualified

data Context = Context
  { window :: SDL.Window
  , device :: SDL.GPUDevice
  , width :: Word32
  , height :: Word32
  }

data Config = Config
  { title :: String
  , width :: Word32
  , height :: Word32
  , debugMode :: Bool
  }

data PrimitiveType = Triangle | Line

data Culling = Back | Front

data DepthComparison = Lt | Gt

data DepthTesting = DepthTesting
  { write :: Bool
  , comparison :: DepthComparison
  }

data ColorFormat = RGBA | BGRA | SRGBA | SBGRA

-- https://learnopengl.com/Guest-Articles/2020/OIT/Weighted-Blended
data ColorBlending = Weighted | Ordered

data ColorTarget = ColorTarget
  { format :: ColorFormat
  , blending :: Maybe ColorBlending
  }

colorFormatToGPUTextureFormat :: ColorFormat -> SDL.GPUTextureFormat
colorFormatToGPUTextureFormat = \case
  RGBA -> SDL.R8G8B8A8_UNORM
  BGRA -> SDL.B8G8R8A8_UNORM
  SRGBA -> SDL.R8G8B8A8_UNORM_SRGB
  SBGRA -> SDL.B8G8R8A8_UNORM_SRGB

colorFormatFromGPUTextureFormat :: SDL.GPUTextureFormat -> ColorFormat
colorFormatFromGPUTextureFormat = \case
  SDL.R8G8B8A8_UNORM -> RGBA
  SDL.B8G8R8A8_UNORM -> BGRA
  SDL.R8G8B8A8_UNORM_SRGB -> SRGBA
  SDL.B8G8R8A8_UNORM_SRGB -> SBGRA
  x -> error $ show x <> " is not a valid color format"

data AttributeFormat = Scalar | Vec2 | Vec3 | Vec4
  deriving (Enum)

attributeSize :: AttributeFormat -> Word32
attributeSize = \case
  Scalar -> 4
  Vec2 -> 8
  Vec3 -> 12
  Vec4 -> 16

attributeToGPUVertexFormat :: AttributeFormat -> SDL.GPUVertexElementFormat
attributeToGPUVertexFormat = \case
  Scalar -> SDL.GPUVertexElementFormatFloat
  Vec2 -> SDL.GPUVertexElementFormatFloat2
  Vec3 -> SDL.GPUVertexElementFormatFloat3
  Vec4 -> SDL.GPUVertexElementFormatFloat4

data GraphicsPipeline = GraphicsPipeline
  { vertexShader :: BS.ByteString
  , fragmentShader :: BS.ByteString
  , vertexShaderUniformCount :: Word32
  , fragmentShaderSamplerCount :: Word32
  , primitiveType :: PrimitiveType
  , wireFrame :: Bool
  , culling :: Maybe Culling
  , depthTesting :: Maybe DepthTesting
  , colorTargets :: [ColorTarget]
  , vertexAttributeFormats :: [AttributeFormat]
  , instanceAttributeFormats :: [AttributeFormat]
  }

newtype Graphics a = Graphics (forall r. (ReaderT Context (ContT r IO)) a)
  deriving (Functor)

unGraphics :: Graphics a -> (ReaderT Context (ContT r IO)) a
unGraphics (Graphics mx) = mx

instance Applicative Graphics where
  pure x = Graphics $ pure x
  liftA2 f (Graphics mx) (Graphics my) = Graphics $ liftA2 f mx my

instance Monad Graphics where
  (Graphics mx) >>= f = Graphics (mx >>= unGraphics . f)

instance MonadIO Graphics where
  liftIO mx = Graphics $ liftIO mx

instance MonadFail Graphics where
  fail msg = Graphics $ fail msg

getDevice :: Graphics SDL.GPUDevice
getDevice = Graphics $ Reader.asks \e -> e.device

getWindow :: Graphics SDL.Window
getWindow = Graphics $ Reader.asks \e -> e.window

getWindowSize :: Graphics (Word32, Word32)
getWindowSize = Graphics $ Reader.asks \e -> (e.width, e.height)

runGraphics :: forall a. Config -> Graphics a -> IO a
runGraphics config (Graphics mx) = do
  True <- SDL.init
  Just (window :: SDL.Window) <- SDL.createWindow config.title (fromEnum config.width) (fromEnum config.height)
  Just (device :: SDL.GPUDevice) <- SDL.createGPUDevice config.debugMode
  True <- SDL.claimWindowForGPUDevice device window
  Just (width :: Word32, height :: Word32) <- SDL.getWindowSizeInPixels window
  result :: a <- evalContT $ runReaderT mx Context{window, device, width, height}
  SDL.releaseWindowFromGPUDevice device window
  SDL.destroyGPUDevice device
  SDL.destroyWindow window
  SDL.quit
  pure result

staticGPUBuffer :: forall a. (Foreign.Storable a) => NonEmpty SDL.GPUBufferUsageFlags -> [a] -> Graphics SDL.GPUBuffer
staticGPUBuffer usage gpuBufferData = do
  device :: SDL.GPUDevice <- getDevice
  Graphics $ Trans.lift $ ContT \k -> do
    let size :: Word32 = toEnum $ Foreign.sizeOf @a undefined * length gpuBufferData
    Just (gpuBuffer :: SDL.GPUBuffer) <- SDL.createGPUBuffer device SDL.GPUBufferCreateInfo{usage, size}

    Just (gpuTransferBuffer :: SDL.GPUTransferBuffer) <- SDL.createGPUTransferBuffer device SDL.GPUTransferBufferCreateInfo{usage = SDL.GPUTransferBufferUsageUpload, size}

    do
      Just (gpuTransferBufferPtr :: Foreign.Ptr ()) <- SDL.mapGPUTransferBuffer device gpuTransferBuffer False
      Foreign.pokeArray @a (Foreign.castPtr @() @a gpuTransferBufferPtr) gpuBufferData
    SDL.unmapGPUTransferBuffer device gpuTransferBuffer

    do
      Just (gpuCommandBuffer :: SDL.GPUCommandBuffer) <- SDL.acquireGPUCommandBuffer device

      do
        gpuCopyPass :: SDL.GPUCopyPass <- SDL.beginGPUCopyPass gpuCommandBuffer

        SDL.uploadToGPUBuffer
          gpuCopyPass
          SDL.GPUTransferBufferLocation{transfer_buffer = gpuTransferBuffer, offset = 0}
          SDL.GPUBufferRegion{buffer = gpuBuffer, offset = 0, size}
          False

        SDL.endGPUCopyPass gpuCopyPass

      Just (fence :: SDL.GPUFence) <- SDL.submitGPUCommandBufferAndAcquireFence gpuCommandBuffer
      True <- SDL.waitForGPUFences device True [fence]
      SDL.releaseGPUFence device fence

    SDL.releaseGPUTransferBuffer device gpuTransferBuffer
    result <- k gpuBuffer
    SDL.releaseGPUBuffer device gpuBuffer
    pure result

staticGPUSamplerTexture :: FilePath -> Graphics SDL.GPUTexture
staticGPUSamplerTexture fp = do
  SDL.Image.Surface{width, height, format, pixels, pitch} <- liftIO $ SDL.Image.load fp
  device :: SDL.GPUDevice <- getDevice
  Graphics $ Trans.lift $ ContT \k -> do
    Just (texture :: SDL.GPUTexture) <-
      SDL.createGPUTexture
        device
        SDL.GPUTextureCreateInfo
          { typ = SDL.GPUTextureType2D
          , format
          , usage = [SDL.GPUTextureUsageFlagsSampler]
          , width
          , height
          , layer_count_or_depth = 1
          , num_levels = 1
          , sample_count = SDL.GPUSampleCount1
          }

    do
      Just (transferBuffer :: SDL.GPUTransferBuffer) <-
        SDL.createGPUTransferBuffer
          device
          SDL.GPUTransferBufferCreateInfo
            { usage = SDL.GPUTransferBufferUsageUpload
            , size = toEnum $ BS.length pixels
            }

      do
        Just (pixelsPtr :: Foreign.Ptr ()) <- SDL.mapGPUTransferBuffer device transferBuffer False
        Foreign.pokeArray (Foreign.castPtr @() @C.CUChar pixelsPtr) $ coerce $ BS.unpack pixels
      SDL.unmapGPUTransferBuffer device transferBuffer

      do
        Just (gpuCommandBuffer :: SDL.GPUCommandBuffer) <- SDL.acquireGPUCommandBuffer device

        do
          gpuCopyPass :: SDL.GPUCopyPass <- SDL.beginGPUCopyPass gpuCommandBuffer

          SDL.uploadToGPUTexture
            gpuCopyPass
            SDL.GPUTextureTransferInfo
              { transfer_buffer = transferBuffer
              , offset = 0
              , pixels_per_row = Exception.assert (mod pitch 4 == 0) $ div pitch 4
              , rows_per_layer = height
              }
            SDL.GPUTextureRegion
              { texture
              , mip_level = 0
              , layer = 0
              , x = 0
              , y = 0
              , z = 0
              , w = width
              , h = height
              , d = 1
              }
            False

          SDL.endGPUCopyPass gpuCopyPass

        Just (fence :: SDL.GPUFence) <- SDL.submitGPUCommandBufferAndAcquireFence gpuCommandBuffer
        True <- SDL.waitForGPUFences device True [fence]
        SDL.releaseGPUFence device fence

      SDL.releaseGPUTransferBuffer device transferBuffer

    result <- k texture
    SDL.releaseGPUTexture device texture
    pure result

graphicsPipeline :: String -> GraphicsPipeline -> Graphics SDL.GPUGraphicsPipeline
graphicsPipeline name config = do
  device :: SDL.GPUDevice <- getDevice
  Graphics $ Trans.lift $ ContT \k -> do
    Just (vertexGPUShader :: SDL.GPUShader) <- do
      let shaderStage :: SDL.GPUShaderStage = SDL.GPUShaderStageVertex
      spirv :: BS.ByteString <- Shader.compile shaderStage (name <> ".vertexShader") config.vertexShader
      SDL.createGPUShader
        device
        SDL.GPUShaderCreateInfo
          { code = spirv
          , entrypoint = "main"
          , stage = shaderStage
          , num_samplers = 0
          , num_storage_textures = 0
          , num_storage_buffers = 0
          , num_uniform_buffers = config.vertexShaderUniformCount
          }
    Just (fragmentGPUShader :: SDL.GPUShader) <- do
      let shaderStage :: SDL.GPUShaderStage = SDL.GPUShaderStageFragment
      spirv :: BS.ByteString <- Shader.compile shaderStage (name <> ".fragmentShader") config.fragmentShader
      SDL.createGPUShader
        device
        SDL.GPUShaderCreateInfo
          { code = spirv
          , entrypoint = "main"
          , stage = shaderStage
          , num_samplers = config.fragmentShaderSamplerCount
          , num_storage_textures = 0
          , num_storage_buffers = 0
          , num_uniform_buffers = 0
          }
    Just (gp :: SDL.GPUGraphicsPipeline) <-
      SDL.createGPUGraphicsPipeline
        device
        SDL.GPUGraphicsPipelineCreateInfo
          { vertex_shader = vertexGPUShader
          , fragment_shader = fragmentGPUShader
          , vertex_input_state =
              SDL.GPUVertexInputState
                { vertex_buffer_descriptions =
                    let vertexbufferPitch :: Word32 = foldl (\acc x -> acc + attributeSize x) 0 config.vertexAttributeFormats
                        vertexBufferDescription =
                          [ SDL.GPUVertexBufferDescription
                            { slot = 0
                            , pitch = vertexbufferPitch
                            , input_rate = SDL.GPUVertexInputRateVertex
                            }
                          | vertexbufferPitch > 0
                          ]
                        indexbufferPitch :: Word32 = foldl (\acc x -> acc + attributeSize x) 0 config.instanceAttributeFormats
                        indexBufferDescription =
                          [ SDL.GPUVertexBufferDescription
                            { slot = 1
                            , pitch = indexbufferPitch
                            , input_rate = SDL.GPUVertexInputRateInstance
                            }
                          | indexbufferPitch > 0
                          ]
                     in Vector.fromList $ vertexBufferDescription <> indexBufferDescription
                , vertex_attributes =
                    let
                      vertexAttributes :: [SDL.GPUVertexAttribute]
                      vertexAttributes =
                        let loop :: Word32 -> Word32 -> [AttributeFormat] -> [SDL.GPUVertexAttribute] -> [SDL.GPUVertexAttribute]
                            loop _ _ [] acc = reverse acc
                            loop offset location (x : xs) acc =
                              loop (offset + attributeSize x) (succ location) xs $
                                SDL.GPUVertexAttribute
                                  { location
                                  , buffer_slot = 0
                                  , offset
                                  , format = attributeToGPUVertexFormat x
                                  }
                                  : acc
                         in loop 0 0 config.vertexAttributeFormats []
                      instanceAttributes :: [SDL.GPUVertexAttribute]
                      instanceAttributes =
                        let loop :: Word32 -> Word32 -> [AttributeFormat] -> [SDL.GPUVertexAttribute] -> [SDL.GPUVertexAttribute]
                            loop _ _ [] acc = reverse acc
                            loop offset location (x : xs) acc =
                              loop (offset + attributeSize x) (succ location) xs $
                                SDL.GPUVertexAttribute
                                  { location
                                  , buffer_slot = 1
                                  , offset
                                  , format = attributeToGPUVertexFormat x
                                  }
                                  : acc
                         in loop 0 (toEnum (length vertexAttributes)) config.instanceAttributeFormats []
                     in
                      Vector.fromList $ vertexAttributes <> instanceAttributes
                }
          , primitive_type = case config.primitiveType of
              Triangle -> SDL.GPUPrimitiveTypeTriangleList
              Line -> SDL.GPUPrimitiveTypeLineList
          , rasterizer_state =
              SDL.GPURasterizerState
                { fill_mode = if config.wireFrame then SDL.GPUFillModeLine else SDL.GPUFillModeFill
                , cull_mode = case config.culling of
                    Nothing -> SDL.GPUCullModeNone
                    Just Front -> SDL.GPUCullModeFront
                    Just Back -> SDL.GPUCullModeBack
                , front_face = SDL.GPUFrontFaceCounterClockwise
                , depth_bias_constant_factor = 0
                , depth_bias_clamp = 0
                , depth_bias_slope_factor = 0
                , enable_depth_bias = False
                , enable_depth_clip = False
                }
          , multisample_state =
              SDL.GPUMultisampleState
                { sample_count = SDL.GPUSampleCount1
                , enable_alpha_to_coverage = False
                }
          , depth_stencil_state =
              case config.depthTesting of
                Nothing ->
                  SDL.GPUDepthStencilState
                    { compare_op = Nothing
                    , back_stencil_state = Nothing
                    , front_stencil_state = Nothing
                    , compare_mask = 0
                    , write_mask = 0
                    , enable_depth_write = False
                    }
                Just DepthTesting{write, comparison} ->
                  SDL.GPUDepthStencilState
                    { compare_op = Just case comparison of
                        Lt -> SDL.GPUCompareOpLess
                        Gt -> SDL.GPUCompareOpGreater
                    , back_stencil_state = Nothing
                    , front_stencil_state = Nothing
                    , compare_mask = 0
                    , write_mask = 0
                    , enable_depth_write = write
                    }
          , target_info =
              SDL.GPUGraphicsPipelineTargetInfo
                { color_target_descriptions =
                    Vector.fromList $
                      flip map config.colorTargets \colorTarget ->
                        SDL.GPUColorTargetDescription
                          { format = colorFormatToGPUTextureFormat colorTarget.format
                          , blend_state = case colorTarget.blending of
                              Nothing ->
                                SDL.GPUColorTargetBlendState
                                  { src_color_blendfactor = SDL.GPUBlendFactorInvalid
                                  , dst_color_blendfactor = SDL.GPUBlendFactorInvalid
                                  , color_blend_op = SDL.GPUBlendOpInvalid
                                  , src_alpha_blendfactor = SDL.GPUBlendFactorInvalid
                                  , dst_alpha_blendfactor = SDL.GPUBlendFactorInvalid
                                  , alpha_blend_op = SDL.GPUBlendOpInvalid
                                  , color_write_mask = Nothing
                                  , enable_blend = False
                                  }
                              Just Weighted -> error "not implemented for weighted blending"
                              Just Ordered -> error "not implemented for ordered blending"
                          }
                , depth_stencil_format = if Maybe.isJust config.depthTesting then Just SDL.D32_FLOAT else Nothing
                }
          }

    SDL.releaseGPUShader device fragmentGPUShader
    SDL.releaseGPUShader device vertexGPUShader

    result <- k gp
    SDL.releaseGPUGraphicsPipeline device gp
    pure result
