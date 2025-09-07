{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module SDL (
  GPUIndexedIndirectDrawCommand (..),
  SDL.Internal.Event (..),
  SDL.Internal.Window,
  SDL.Internal.GPUDevice,
  SDL.Internal.GPUCommandBuffer,
  SDL.Internal.GPURenderPass,
  SDL.Internal.GPUTexture,
  SDL.Internal.GPUShader,
  SDL.Internal.GPUGraphicsPipeline,
  SDL.Internal.GPUBuffer,
  SDL.Internal.GPUFence,
  SDL.Internal.GPUTransferBuffer,
  SDL.Internal.GPUCopyPass,
  SDL.Internal.GPUShaderStage (..),
  SDL.Internal.FColor (..),
  SDL.Internal.GPULoadOp (..),
  SDL.Internal.GPUStoreOp (..),
  SDL.Internal.GPUColorTargetInfo (..),
  SDL.Internal.GPUDepthStencilTargetInfo (..),
  SDL.Internal.GPUShaderCreateInfo (..),
  SDL.Internal.GPUVertexElementFormat (..),
  SDL.Internal.GPUVertexAttribute (..),
  SDL.Internal.GPUVertexInputRate (..),
  SDL.Internal.GPUVertexBufferDescription (..),
  SDL.Internal.GPUVertexInputState (..),
  SDL.Internal.GPUPrimitiveType (..),
  SDL.Internal.GPUFillMode (..),
  SDL.Internal.GPUCullMode (..),
  SDL.Internal.GPUFrontFace (..),
  SDL.Internal.GPURasterizerState (..),
  SDL.Internal.GPUSampleCount (..),
  SDL.Internal.GPUMultisampleState (..),
  SDL.Internal.GPUCompareOp (..),
  SDL.Internal.GPUStencilOp (..),
  SDL.Internal.GPUStencilOpState (..),
  SDL.Internal.GPUDepthStencilState (..),
  SDL.Internal.GPUTextureFormat (..),
  SDL.Internal.GPUBlendFactor (..),
  SDL.Internal.GPUBlendOp (..),
  SDL.Internal.GPUColorComponentFlags (..),
  SDL.Internal.GPUColorTargetBlendState (..),
  SDL.Internal.GPUColorTargetDescription (..),
  SDL.Internal.GPUGraphicsPipelineTargetInfo (..),
  SDL.Internal.GPUGraphicsPipelineCreateInfo (..),
  SDL.Internal.GPUBufferUsageFlags (..),
  SDL.Internal.GPUBufferCreateInfo (..),
  SDL.Internal.GPUTransferBufferUsage (..),
  SDL.Internal.GPUTransferBufferCreateInfo (..),
  SDL.Internal.GPUTransferBufferLocation (..),
  SDL.Internal.GPUBufferRegion (..),
  SDL.Internal.GPUBufferBinding (..),
  SDL.Internal.GPUIndexElementSize (..),
  SDL.Internal.GPUTextureCreateInfo (..),
  SDL.Internal.GPUTextureType (..),
  SDL.Internal.GPUTextureUsageFlags (..),
  SDL.Internal.GPUTextureTransferInfo (..),
  SDL.Internal.GPUTextureRegion (..),
  SDL.Internal.GPUSamplerCreateInfo (..),
  SDL.Internal.GPUSampler (..),
  SDL.Internal.GPUFilter (..),
  SDL.Internal.GPUSamplerMipmapMode (..),
  SDL.Internal.GPUSamplerAddressMode (..),
  SDL.Internal.GPUTextureSamplerBinding (..),
  getError,
  getTicks,
  init,
  quit,
  createWindow,
  destroyWindow,
  createGPUDevice,
  destroyGPUDevice,
  claimWindowForGPUDevice,
  releaseWindowFromGPUDevice,
  pollEvent,
  acquireGPUCommandBuffer,
  submitGPUCommandBuffer,
  submitGPUCommandBufferAndAcquireFence,
  waitForGPUFences,
  releaseGPUFence,
  waitAndAcquireGPUSwapchainTexture,
  getGPUSwapchainTextureFormat,
  beginGPURenderPass,
  endGPURenderPass,
  createGPUShader,
  releaseGPUShader,
  createGPUGraphicsPipeline,
  releaseGPUGraphicsPipeline,
  bindGPUGraphicsPipeline,
  createGPUBuffer,
  releaseGPUBuffer,
  createGPUTransferBuffer,
  releaseGPUTransferBuffer,
  mapGPUTransferBuffer,
  unmapGPUTransferBuffer,
  beginGPUCopyPass,
  endGPUCopyPass,
  uploadToGPUBuffer,
  bindGPUVertexBuffers,
  bindGPUIndexBuffer,
  drawGPUPrimitives,
  drawGPUIndexedPrimitives,
  drawGPUIndexedPrimitivesIndirect,
  pushGPUVertexUniformData,
  createGPUTexture,
  releaseGPUTexture,
  uploadToGPUTexture,
  createGPUSampler,
  releaseGPUSampler,
  bindGPUFragmentSamplers,
  getWindowSizeInPixels,
)
where

import Control.Exception qualified as Exception
import Control.Monad qualified as Control
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Data.ByteString qualified as BS
import Data.Coerce (Coercible, coerce)
import Data.Foldable qualified as Foldable
import Data.List.NonEmpty (NonEmpty)
import Data.String qualified as String
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Vector.Storable qualified as Vector.Storable
import Data.Word (Word32, Word64)
import Foreign qualified
import Foreign.C qualified as C
import Language.C.Inline qualified as C.Inline
import Linear qualified
import SDL.Internal qualified
import Prelude hiding (init, repeat)

C.Inline.context $ C.Inline.baseCtx <> C.Inline.bsCtx <> C.Inline.vecCtx <> SDL.Internal.ctx

C.Inline.include "<SDL3/SDL_init.h>"
C.Inline.include "<SDL3/SDL_gpu.h>"
C.Inline.include "<SDL3/SDL_timer.h>"

enumToEnum :: forall a b. (Enum a, Enum b) => a -> b
enumToEnum = toEnum @b . fromEnum @a

new :: (Foreign.Storable a) => a -> ContT r IO (Foreign.Ptr a)
new x = ContT $ Exception.bracket (Foreign.new x) Foreign.free

nullableToMaybe :: (Coercible (Foreign.Ptr a) b) => Foreign.Ptr a -> Maybe b
nullableToMaybe ptr
  | ptr == Foreign.nullPtr = Nothing
  | otherwise = Just $ coerce ptr

alloca :: forall a r. (Foreign.Storable a) => ContT r IO (Foreign.Ptr a)
alloca = ContT $ Foreign.alloca @a

allocNewMaybe :: (Foreign.Storable a) => Maybe a -> (Foreign.Ptr a -> IO b) -> IO b
allocNewMaybe x =
  Exception.bracket
    (maybe (pure Foreign.nullPtr) Foreign.new x)
    (\ptr -> Control.unless (ptr == Foreign.nullPtr) $ Foreign.free ptr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUIndexedIndirectDrawCommand
data GPUIndexedIndirectDrawCommand = GPUIndexedIndirectDrawCommand
  { num_indices :: Word32
  , num_instances :: Word32
  , first_index :: Word32
  , vertex_offset :: Word32
  , first_instance :: Word32
  }

instance Foreign.Storable GPUIndexedIndirectDrawCommand where
  sizeOf _ = 20
  alignment _ = 4
  peek (ptr :: Foreign.Ptr GPUIndexedIndirectDrawCommand) =
    GPUIndexedIndirectDrawCommand
      <$> Foreign.peek (Foreign.plusPtr ptr 0)
      <*> Foreign.peek (Foreign.plusPtr ptr 4)
      <*> Foreign.peek (Foreign.plusPtr ptr 8)
      <*> Foreign.peek (Foreign.plusPtr ptr 12)
      <*> Foreign.peek (Foreign.plusPtr ptr 16)
  poke (ptr :: Foreign.Ptr GPUIndexedIndirectDrawCommand) cmd = do
    Foreign.poke (Foreign.plusPtr ptr 0) cmd.num_indices
    Foreign.poke (Foreign.plusPtr ptr 4) cmd.num_instances
    Foreign.poke (Foreign.plusPtr ptr 8) cmd.first_index
    Foreign.poke (Foreign.plusPtr ptr 12) cmd.vertex_offset
    Foreign.poke (Foreign.plusPtr ptr 16) cmd.first_instance

-- https://wiki.libsdl.org/SDL3/SDL_GetError
getError :: IO String
getError = C.peekCString =<< [C.Inline.exp| const char* { SDL_GetError() } |]

-- https://wiki.libsdl.org/SDL3/SDL_GetTicks
getTicks :: IO Word64
getTicks = coerce [C.Inline.exp| unsigned long { SDL_GetTicks() } |]

-- https://wiki.libsdl.org/SDL3/SDL_Init
init :: IO Bool
init = Foreign.toBool @C.CBool <$> [C.Inline.exp| bool { SDL_Init(SDL_INIT_VIDEO) } |]

-- https://wiki.libsdl.org/SDL3/SDL_Quit
quit :: IO ()
quit = [C.Inline.exp| void { SDL_Quit() } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateWindow
createWindow :: String -> Int -> Int -> IO (Maybe SDL.Internal.Window)
createWindow (String.fromString @BS.ByteString -> t) (toEnum . max 1 -> w) (toEnum . max 1 -> h) =
  nullableToMaybe <$> [C.Inline.exp| SDL_Window* { SDL_CreateWindow($bs-cstr:t, $(int w), $(int h), SDL_WINDOW_VULKAN) } |]

-- https://wiki.libsdl.org/SDL3/SDL_DestroyWindow
destroyWindow :: SDL.Internal.Window -> IO ()
destroyWindow (SDL.Internal.Window w) = [C.Inline.exp| void { SDL_DestroyWindow($(SDL_Window* w)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUDevice
createGPUDevice :: Bool -> IO (Maybe SDL.Internal.GPUDevice)
createGPUDevice (Foreign.fromBool @C.CBool -> debugMode) =
  nullableToMaybe <$> [C.Inline.exp| SDL_GPUDevice* { SDL_CreateGPUDevice(SDL_GPU_SHADERFORMAT_SPIRV, $(bool debugMode), "vulkan") } |]

-- https://wiki.libsdl.org/SDL3/SDL_DestroyGPUDevice
destroyGPUDevice :: SDL.Internal.GPUDevice -> IO ()
destroyGPUDevice (SDL.Internal.GPUDevice d) = [C.Inline.exp| void { SDL_DestroyGPUDevice($(SDL_GPUDevice* d)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ClaimWindowForGPUDevice
claimWindowForGPUDevice :: SDL.Internal.GPUDevice -> SDL.Internal.Window -> IO Bool
claimWindowForGPUDevice (SDL.Internal.GPUDevice d) (SDL.Internal.Window w) =
  Foreign.toBool <$> [C.Inline.exp| bool { SDL_ClaimWindowForGPUDevice($(SDL_GPUDevice* d), $(SDL_Window* w)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseWindowFromGPUDevice
releaseWindowFromGPUDevice :: SDL.Internal.GPUDevice -> SDL.Internal.Window -> IO ()
releaseWindowFromGPUDevice (SDL.Internal.GPUDevice d) (SDL.Internal.Window w) =
  [C.Inline.exp| void { SDL_ReleaseWindowFromGPUDevice($(SDL_GPUDevice* d), $(SDL_Window* w)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_PollEvent
pollEvent :: IO (Maybe SDL.Internal.Event)
pollEvent =
  Foreign.allocaBytesAligned
    (fromEnum [C.Inline.pure| size_t { sizeof(SDL_Event) } |])
    (fromEnum [C.Inline.pure| size_t { _Alignof(SDL_Event) } |])
    \(ptr :: Foreign.Ptr ()) -> do
      (Foreign.toBool @C.CBool -> yes) <- [C.Inline.exp| bool { SDL_PollEvent($(void* ptr)) } |]
      if yes
        then do
          tag <- [C.Inline.exp| unsigned int { ((SDL_Event*)$(void* ptr))->type } |]
          -- https://wiki.libsdl.org/SDL3/SDL_EventType
          case tag of
            0x100 -> pure $ Just SDL.Internal.QuitEvent
            0x300 -> do
              (fromEnum @C.CInt -> scancode) <- [C.Inline.exp| int { ((SDL_KeyboardEvent*)$(void* ptr))->scancode } |]
              (Foreign.toBool @C.CBool -> repeat) <- [C.Inline.exp| bool { ((SDL_KeyboardEvent*)$(void* ptr))->repeat } |]
              pure $ Just SDL.Internal.KeyboardEvent{down = True, scancode, repeat}
            0x301 -> do
              (fromEnum @C.CInt -> scancode) <- [C.Inline.exp| int { ((SDL_KeyboardEvent*)$(void* ptr))->scancode } |]
              pure $ Just SDL.Internal.KeyboardEvent{down = False, repeat = False, scancode}
            0x400 -> do
              C.CFloat x <- [C.Inline.exp| float { ((SDL_MouseMotionEvent*)$(void* ptr))->x } |]
              C.CFloat y <- [C.Inline.exp| float { ((SDL_MouseMotionEvent*)$(void* ptr))->y } |]
              C.CFloat dx <- [C.Inline.exp| float { ((SDL_MouseMotionEvent*)$(void* ptr))->xrel } |]
              C.CFloat dy <- [C.Inline.exp| float { ((SDL_MouseMotionEvent*)$(void* ptr))->yrel } |]
              pure $ Just SDL.Internal.MouseMotionEvent{position = Linear.V2 x y, relative = Linear.V2 dx dy}
            0x401 -> do
              C.CFloat x <- [C.Inline.exp| float { ((SDL_MouseButtonEvent*)$(void* ptr))->x } |]
              C.CFloat y <- [C.Inline.exp| float { ((SDL_MouseButtonEvent*)$(void* ptr))->y } |]
              C.CUChar button <- [C.Inline.exp| unsigned char { ((SDL_MouseButtonEvent*)$(void* ptr))->button } |]
              pure $ Just SDL.Internal.MouseButtonEvent{down = True, position = Linear.V2 x y, button}
            0x402 -> do
              C.CFloat x <- [C.Inline.exp| float { ((SDL_MouseButtonEvent*)$(void* ptr))->x } |]
              C.CFloat y <- [C.Inline.exp| float { ((SDL_MouseButtonEvent*)$(void* ptr))->y } |]
              C.CUChar button <- [C.Inline.exp| unsigned char { ((SDL_MouseButtonEvent*)$(void* ptr))->button } |]
              pure $ Just SDL.Internal.MouseButtonEvent{down = False, position = Linear.V2 x y, button}
            0x403 -> do
              C.CFloat amount <- [C.Inline.exp| float { ((SDL_MouseWheelEvent*)$(void* ptr))->y } |]
              C.CFloat x <- [C.Inline.exp| float { ((SDL_MouseWheelEvent*)$(void* ptr))->mouse_x } |]
              C.CFloat y <- [C.Inline.exp| float { ((SDL_MouseWheelEvent*)$(void* ptr))->mouse_y } |]
              pure $ Just SDL.Internal.MouseWheelEvent{position = Linear.V2 x y, amount}
            _ -> pure Nothing
        else pure Nothing

-- https://wiki.libsdl.org/SDL3/SDL_AcquireGPUCommandBuffer
acquireGPUCommandBuffer :: SDL.Internal.GPUDevice -> IO (Maybe SDL.Internal.GPUCommandBuffer)
acquireGPUCommandBuffer (SDL.Internal.GPUDevice d) =
  nullableToMaybe <$> [C.Inline.exp| SDL_GPUCommandBuffer* { SDL_AcquireGPUCommandBuffer($(SDL_GPUDevice* d)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_SubmitGPUCommandBuffer
submitGPUCommandBuffer :: SDL.Internal.GPUCommandBuffer -> IO Bool
submitGPUCommandBuffer (SDL.Internal.GPUCommandBuffer c) =
  Foreign.toBool <$> [C.Inline.exp| bool { SDL_SubmitGPUCommandBuffer($(SDL_GPUCommandBuffer* c)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_SubmitGPUCommandBufferAndAcquireFence
submitGPUCommandBufferAndAcquireFence :: SDL.Internal.GPUCommandBuffer -> IO (Maybe SDL.Internal.GPUFence)
submitGPUCommandBufferAndAcquireFence (SDL.Internal.GPUCommandBuffer c) =
  nullableToMaybe <$> [C.Inline.exp| SDL_GPUFence* { SDL_SubmitGPUCommandBufferAndAcquireFence($(SDL_GPUCommandBuffer* c)) } |]

reprFences :: Vector SDL.Internal.GPUFence -> Vector.Storable.Vector (Foreign.Ptr SDL.Internal.GPUFenceRepr)
reprFences xs = Vector.convert (coerce xs :: Vector (Foreign.Ptr SDL.Internal.GPUFenceRepr))

-- https://wiki.libsdl.org/SDL3/SDL_WaitForGPUFences
waitForGPUFences :: SDL.Internal.GPUDevice -> Bool -> Vector SDL.Internal.GPUFence -> IO Bool
waitForGPUFences (SDL.Internal.GPUDevice d) (Foreign.fromBool @C.CBool -> waitAll) (reprFences -> fs) =
  Foreign.toBool <$> [C.Inline.exp| bool { SDL_WaitForGPUFences($(SDL_GPUDevice* d), $(bool waitAll), $vec-ptr:(SDL_GPUFence *const* fs), $vec-len:fs) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUFence
releaseGPUFence :: SDL.Internal.GPUDevice -> SDL.Internal.GPUFence -> IO ()
releaseGPUFence (SDL.Internal.GPUDevice d) (SDL.Internal.GPUFence f) =
  [C.Inline.exp| void { SDL_ReleaseGPUFence($(SDL_GPUDevice* d), $(SDL_GPUFence* f)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_WaitAndAcquireGPUSwapchainTexture
waitAndAcquireGPUSwapchainTexture :: SDL.Internal.GPUCommandBuffer -> SDL.Internal.Window -> IO (Maybe (Maybe SDL.Internal.GPUTexture))
waitAndAcquireGPUSwapchainTexture (SDL.Internal.GPUCommandBuffer c) (SDL.Internal.Window w) =
  Foreign.alloca \(ptrptr :: Foreign.Ptr (Foreign.Ptr SDL.Internal.GPUTextureRepr)) -> do
    (Foreign.toBool @C.CBool -> success) <- [C.Inline.exp| bool { SDL_WaitAndAcquireGPUSwapchainTexture($(SDL_GPUCommandBuffer* c), $(SDL_Window* w), $(SDL_GPUTexture** ptrptr), NULL, NULL) } |]
    if success
      then Just . nullableToMaybe <$> Foreign.peek ptrptr
      else pure Nothing

-- https://wiki.libsdl.org/SDL3/SDL_GetGPUSwapchainTextureFormat
getGPUSwapchainTextureFormat :: SDL.Internal.GPUDevice -> SDL.Internal.Window -> IO SDL.Internal.GPUTextureFormat
getGPUSwapchainTextureFormat (SDL.Internal.GPUDevice d) (SDL.Internal.Window w) =
  peekTextureFormat <$> [C.Inline.exp| SDL_GPUTextureFormat { SDL_GetGPUSwapchainTextureFormat($(SDL_GPUDevice* d), $(SDL_Window* w)) } |]
 where
  peekTextureFormat :: C.CInt -> SDL.Internal.GPUTextureFormat
  peekTextureFormat = toEnum @SDL.Internal.GPUTextureFormat . fromEnum @C.CInt

reprGPUColorTargetInfos :: Vector SDL.Internal.GPUColorTargetInfo -> Vector.Storable.Vector SDL.Internal.GPUColorTargetInfoRepr
reprGPUColorTargetInfos = Vector.convert . Vector.map SDL.Internal.reprGPUColorTargetInfo

reprGPUDepthStencilTargetInfo :: Maybe SDL.Internal.GPUDepthStencilTargetInfo -> Maybe SDL.Internal.GPUDepthStencilTargetInfoRepr
reprGPUDepthStencilTargetInfo = fmap SDL.Internal.reprGPUDepthStencilTargetInfo

-- https://wiki.libsdl.org/SDL3/SDL_BeginGPURenderPass
beginGPURenderPass :: SDL.Internal.GPUCommandBuffer -> Vector SDL.Internal.GPUColorTargetInfo -> Maybe SDL.Internal.GPUDepthStencilTargetInfo -> IO SDL.Internal.GPURenderPass
beginGPURenderPass (SDL.Internal.GPUCommandBuffer c) (reprGPUColorTargetInfos -> tis) (reprGPUDepthStencilTargetInfo -> dsi) = do
  allocNewMaybe dsi \ptr -> coerce [C.Inline.exp| SDL_GPURenderPass* { SDL_BeginGPURenderPass($(SDL_GPUCommandBuffer* c), $vec-ptr:(SDL_GPUColorTargetInfo* tis), $vec-len:tis, $(SDL_GPUDepthStencilTargetInfo* ptr)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_EndGPURenderPass
endGPURenderPass :: SDL.Internal.GPURenderPass -> IO ()
endGPURenderPass (SDL.Internal.GPURenderPass r) = [C.Inline.exp| void { SDL_EndGPURenderPass($(SDL_GPURenderPass* r)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUShader
createGPUShader :: SDL.Internal.GPUDevice -> SDL.Internal.GPUShaderCreateInfo -> IO (Maybe SDL.Internal.GPUShader)
createGPUShader
  (SDL.Internal.GPUDevice d)
  SDL.Internal.GPUShaderCreateInfo
    { code
    , entrypoint = String.fromString @BS.ByteString -> entrypoint
    , stage = toEnum @C.CInt . fromEnum @SDL.Internal.GPUShaderStage -> stage
    , num_samplers = C.CUInt -> num_samplers
    , num_storage_textures = C.CUInt -> num_storage_textures
    , num_storage_buffers = C.CUInt -> num_storage_buffers
    , num_uniform_buffers = C.CUInt -> num_uniform_buffers
    } =
    nullableToMaybe
      <$> [C.Inline.block|
          SDL_GPUShader* {
            SDL_GPUShaderCreateInfo createInfo = {
              .code_size = $bs-len:code,
              .code = $bs-ptr:code,
              .entrypoint = $bs-cstr:entrypoint,
              .format = SDL_GPU_SHADERFORMAT_SPIRV,
              .stage = $(int stage),
              .num_samplers = $(unsigned int num_samplers),
              .num_storage_textures = $(unsigned int num_storage_textures),
              .num_storage_buffers = $(unsigned int num_storage_buffers),
              .num_uniform_buffers = $(unsigned int num_uniform_buffers),
            };
            return SDL_CreateGPUShader($(SDL_GPUDevice* d), &createInfo);
          } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUShader
releaseGPUShader :: SDL.Internal.GPUDevice -> SDL.Internal.GPUShader -> IO ()
releaseGPUShader (SDL.Internal.GPUDevice d) (SDL.Internal.GPUShader s) =
  [C.Inline.exp| void { SDL_ReleaseGPUShader($(SDL_GPUDevice* d), $(SDL_GPUShader* s)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUGraphicsPipeline
createGPUGraphicsPipeline :: SDL.Internal.GPUDevice -> SDL.Internal.GPUGraphicsPipelineCreateInfo -> IO (Maybe SDL.Internal.GPUGraphicsPipeline)
createGPUGraphicsPipeline (SDL.Internal.GPUDevice d) gpco = evalContT do
  gpcoPtr :: Foreign.Ptr SDL.Internal.GPUGraphicsPipelineCreateInfoRepr <- new =<< SDL.Internal.reprGPUGraphicsPipelineCreateInfo gpco
  Trans.lift $ fmap nullableToMaybe [C.Inline.exp| SDL_GPUGraphicsPipeline* { SDL_CreateGPUGraphicsPipeline($(SDL_GPUDevice* d), $(SDL_GPUGraphicsPipelineCreateInfo* gpcoPtr)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUGraphicsPipeline
releaseGPUGraphicsPipeline :: SDL.Internal.GPUDevice -> SDL.Internal.GPUGraphicsPipeline -> IO ()
releaseGPUGraphicsPipeline (SDL.Internal.GPUDevice d) (SDL.Internal.GPUGraphicsPipeline gp) =
  [C.Inline.exp| void { SDL_ReleaseGPUGraphicsPipeline($(SDL_GPUDevice* d), $(SDL_GPUGraphicsPipeline* gp)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_BindGPUGraphicsPipeline
bindGPUGraphicsPipeline :: SDL.Internal.GPURenderPass -> SDL.Internal.GPUGraphicsPipeline -> IO ()
bindGPUGraphicsPipeline (SDL.Internal.GPURenderPass r) (SDL.Internal.GPUGraphicsPipeline g) =
  [C.Inline.exp| void { SDL_BindGPUGraphicsPipeline($(SDL_GPURenderPass* r), $(SDL_GPUGraphicsPipeline* g)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUBuffer
createGPUBuffer :: SDL.Internal.GPUDevice -> SDL.Internal.GPUBufferCreateInfo -> IO (Maybe SDL.Internal.GPUBuffer)
createGPUBuffer (SDL.Internal.GPUDevice d) (SDL.Internal.reprGPUBufferCreateInfo -> bci) = evalContT do
  bciPtr :: Foreign.Ptr SDL.Internal.GPUBufferCreateInfoRepr <- new bci
  Trans.lift $ fmap nullableToMaybe [C.Inline.exp| SDL_GPUBuffer* { SDL_CreateGPUBuffer($(SDL_GPUDevice* d), $(SDL_GPUBufferCreateInfo* bciPtr)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUBuffer
releaseGPUBuffer :: SDL.Internal.GPUDevice -> SDL.Internal.GPUBuffer -> IO ()
releaseGPUBuffer (SDL.Internal.GPUDevice d) (SDL.Internal.GPUBuffer b) =
  [C.Inline.exp| void { SDL_ReleaseGPUBuffer($(SDL_GPUDevice* d), $(SDL_GPUBuffer* b)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUTransferBuffer
createGPUTransferBuffer :: SDL.Internal.GPUDevice -> SDL.Internal.GPUTransferBufferCreateInfo -> IO (Maybe SDL.Internal.GPUTransferBuffer)
createGPUTransferBuffer (SDL.Internal.GPUDevice d) (SDL.Internal.reprGPUTransferBufferCreateInfo -> tbci) = evalContT do
  tbciPtr :: Foreign.Ptr SDL.Internal.GPUTransferBufferCreateInfoRepr <- new tbci
  Trans.lift $ fmap nullableToMaybe [C.Inline.exp| SDL_GPUTransferBuffer* { SDL_CreateGPUTransferBuffer($(SDL_GPUDevice* d), $(SDL_GPUTransferBufferCreateInfo* tbciPtr)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUTransferBuffer
releaseGPUTransferBuffer :: SDL.Internal.GPUDevice -> SDL.Internal.GPUTransferBuffer -> IO ()
releaseGPUTransferBuffer (SDL.Internal.GPUDevice d) (SDL.Internal.GPUTransferBuffer b) =
  [C.Inline.exp| void { SDL_ReleaseGPUTransferBuffer($(SDL_GPUDevice* d), $(SDL_GPUTransferBuffer* b)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_MapGPUTransferBuffer
mapGPUTransferBuffer :: SDL.Internal.GPUDevice -> SDL.Internal.GPUTransferBuffer -> Bool -> IO (Maybe (Foreign.Ptr ()))
mapGPUTransferBuffer (SDL.Internal.GPUDevice d) (SDL.Internal.GPUTransferBuffer b) (Foreign.fromBool @C.CBool -> c) = do
  nullableToMaybe <$> [C.Inline.exp| void* { SDL_MapGPUTransferBuffer($(SDL_GPUDevice* d), $(SDL_GPUTransferBuffer* b), $(bool c)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_UnmapGPUTransferBuffer
unmapGPUTransferBuffer :: SDL.Internal.GPUDevice -> SDL.Internal.GPUTransferBuffer -> IO ()
unmapGPUTransferBuffer (SDL.Internal.GPUDevice d) (SDL.Internal.GPUTransferBuffer b) =
  [C.Inline.exp| void { SDL_UnmapGPUTransferBuffer($(SDL_GPUDevice* d), $(SDL_GPUTransferBuffer* b)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_BeginGPUCopyPass
beginGPUCopyPass :: SDL.Internal.GPUCommandBuffer -> IO SDL.Internal.GPUCopyPass
beginGPUCopyPass (SDL.Internal.GPUCommandBuffer c) = coerce [C.Inline.exp| SDL_GPUCopyPass* { SDL_BeginGPUCopyPass($(SDL_GPUCommandBuffer* c)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_EndGPUCopyPass
endGPUCopyPass :: SDL.Internal.GPUCopyPass -> IO ()
endGPUCopyPass (SDL.Internal.GPUCopyPass c) = [C.Inline.exp| void { SDL_EndGPUCopyPass($(SDL_GPUCopyPass* c)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_UploadToGPUBuffer
uploadToGPUBuffer :: SDL.Internal.GPUCopyPass -> SDL.Internal.GPUTransferBufferLocation -> SDL.Internal.GPUBufferRegion -> Bool -> IO ()
uploadToGPUBuffer (SDL.Internal.GPUCopyPass cp) (SDL.Internal.reprGPUTransferBufferLocation -> tbl) (SDL.Internal.reprGPUBufferRegion -> br) (Foreign.fromBool @C.CBool -> c) = evalContT do
  tblPtr :: Foreign.Ptr SDL.Internal.GPUTransferBufferLocationRepr <- new tbl
  brPtr :: Foreign.Ptr SDL.Internal.GPUBufferRegionRepr <- new br
  Trans.lift [C.Inline.exp| void { SDL_UploadToGPUBuffer($(SDL_GPUCopyPass* cp), $(SDL_GPUTransferBufferLocation* tblPtr) , $(SDL_GPUBufferRegion* brPtr), $(bool c)) } |]

reprGPUBufferBindings :: NonEmpty SDL.Internal.GPUBufferBinding -> Vector.Storable.Vector SDL.Internal.GPUBufferBindingRepr
reprGPUBufferBindings = Vector.Storable.fromList . Foldable.toList . fmap SDL.Internal.reprGPUBufferBinding

-- https://wiki.libsdl.org/SDL3/SDL_BindGPUVertexBuffers
bindGPUVertexBuffers :: SDL.Internal.GPURenderPass -> Word32 -> NonEmpty SDL.Internal.GPUBufferBinding -> IO ()
bindGPUVertexBuffers (SDL.Internal.GPURenderPass r) (C.CUInt -> i0) (reprGPUBufferBindings -> bs) =
  [C.Inline.exp| void { SDL_BindGPUVertexBuffers($(SDL_GPURenderPass* r), $(unsigned int i0), $vec-ptr:(SDL_GPUBufferBinding* bs), $vec-len:bs) } |]

-- https://wiki.libsdl.org/SDL3/SDL_BindGPUIndexBuffer
bindGPUIndexBuffer :: SDL.Internal.GPURenderPass -> SDL.Internal.GPUBufferBinding -> SDL.Internal.GPUIndexElementSize -> IO ()
bindGPUIndexBuffer (SDL.Internal.GPURenderPass r) (SDL.Internal.reprGPUBufferBinding -> b) (SDL.Internal.reprGPUIndexElementSize -> ies) = evalContT do
  bPtr :: Foreign.Ptr SDL.Internal.GPUBufferBindingRepr <- new b
  Trans.lift [C.Inline.exp| void { SDL_BindGPUIndexBuffer($(SDL_GPURenderPass* r), $(SDL_GPUBufferBinding* bPtr), $(SDL_GPUIndexElementSize ies)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_DrawGPUPrimitives
drawGPUPrimitives :: SDL.Internal.GPURenderPass -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
drawGPUPrimitives (SDL.Internal.GPURenderPass r) (C.CUInt -> nv) (C.CUInt -> ni) (C.CUInt -> v0) (C.CUInt -> i0) =
  [C.Inline.exp| void { SDL_DrawGPUPrimitives($(SDL_GPURenderPass* r), $(unsigned int nv), $(unsigned int ni), $(unsigned int v0), $(unsigned int i0)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_DrawGPUIndexedPrimitives
drawGPUIndexedPrimitives :: SDL.Internal.GPURenderPass -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
drawGPUIndexedPrimitives (SDL.Internal.GPURenderPass r) (C.CUInt -> nix) (C.CUInt -> nin) (C.CUInt -> ix0) (C.CUInt -> v0) (C.CUInt -> in0) =
  [C.Inline.exp| void { SDL_DrawGPUIndexedPrimitives($(SDL_GPURenderPass* r), $(unsigned int nix), $(unsigned int nin), $(unsigned int ix0), $(unsigned int v0), $(unsigned int in0)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_DrawGPUIndexedPrimitivesIndirect
drawGPUIndexedPrimitivesIndirect :: SDL.Internal.GPURenderPass -> SDL.Internal.GPUBuffer -> Word32 -> Word32 -> IO ()
drawGPUIndexedPrimitivesIndirect (SDL.Internal.GPURenderPass r) (SDL.Internal.GPUBuffer b) (C.CUInt -> n0) (C.CUInt -> n) =
  [C.Inline.exp| void { SDL_DrawGPUIndexedPrimitivesIndirect($(SDL_GPURenderPass* r), $(SDL_GPUBuffer* b), $(unsigned int n0), $(unsigned int n)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_PushGPUVertexUniformData
pushGPUVertexUniformData :: SDL.Internal.GPUCommandBuffer -> Word32 -> Foreign.Ptr () -> Word32 -> IO ()
pushGPUVertexUniformData (SDL.Internal.GPUCommandBuffer c) (C.CUInt -> i) d (C.CUInt -> n) =
  [C.Inline.exp| void { SDL_PushGPUVertexUniformData($(SDL_GPUCommandBuffer* c), $(unsigned int i), $(void* d), $(unsigned int n)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUTexture
createGPUTexture :: SDL.Internal.GPUDevice -> SDL.Internal.GPUTextureCreateInfo -> IO (Maybe SDL.Internal.GPUTexture)
createGPUTexture (SDL.Internal.GPUDevice d) (SDL.Internal.reprGPUTextureCreateInfo -> tci) = evalContT do
  tciPtr :: Foreign.Ptr SDL.Internal.GPUTextureCreateInfoRepr <- new tci
  Trans.lift $ nullableToMaybe <$> [C.Inline.exp| SDL_GPUTexture* { SDL_CreateGPUTexture($(SDL_GPUDevice* d), $(SDL_GPUTextureCreateInfo* tciPtr)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUTexture
releaseGPUTexture :: SDL.Internal.GPUDevice -> SDL.Internal.GPUTexture -> IO ()
releaseGPUTexture (SDL.Internal.GPUDevice d) (SDL.Internal.GPUTexture t) =
  [C.Inline.exp| void { SDL_ReleaseGPUTexture($(SDL_GPUDevice* d), $(SDL_GPUTexture* t)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_UploadToGPUTexture
uploadToGPUTexture :: SDL.Internal.GPUCopyPass -> SDL.Internal.GPUTextureTransferInfo -> SDL.Internal.GPUTextureRegion -> Bool -> IO ()
uploadToGPUTexture (SDL.Internal.GPUCopyPass cp) (SDL.Internal.reprGPUTextureTransferInfo -> tti) (SDL.Internal.reprGPUTextureRegion -> tr) (Foreign.fromBool @C.CBool -> c) = evalContT do
  ttiPtr :: Foreign.Ptr SDL.Internal.GPUTextureTransferInfoRepr <- new tti
  trPtr :: Foreign.Ptr SDL.Internal.GPUTextureRegionRepr <- new tr
  Trans.lift [C.Inline.exp| void { SDL_UploadToGPUTexture($(SDL_GPUCopyPass* cp), $(SDL_GPUTextureTransferInfo* ttiPtr), $(SDL_GPUTextureRegion* trPtr), $(bool c)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_CreateGPUSampler
createGPUSampler :: SDL.Internal.GPUDevice -> SDL.Internal.GPUSamplerCreateInfo -> IO (Maybe SDL.Internal.GPUSampler)
createGPUSampler (SDL.Internal.GPUDevice d) (SDL.Internal.replGPUSamplerCreateInfo -> sci) = evalContT do
  sciPtr :: Foreign.Ptr SDL.Internal.GPUSamplerCreateInfoRepr <- new sci
  Trans.lift $ nullableToMaybe <$> [C.Inline.exp| SDL_GPUSampler* { SDL_CreateGPUSampler($(SDL_GPUDevice* d), $(SDL_GPUSamplerCreateInfo* sciPtr)) } |]

-- https://wiki.libsdl.org/SDL3/SDL_ReleaseGPUSampler
releaseGPUSampler :: SDL.Internal.GPUDevice -> SDL.Internal.GPUSampler -> IO ()
releaseGPUSampler (SDL.Internal.GPUDevice d) (SDL.Internal.GPUSampler s) =
  [C.Inline.exp| void { SDL_ReleaseGPUSampler($(SDL_GPUDevice* d), $(SDL_GPUSampler* s)) } |]

reprGPUTextureSamplerBindings :: NonEmpty SDL.Internal.GPUTextureSamplerBinding -> Vector.Storable.Vector SDL.Internal.GPUTextureSamplerBindingRepr
reprGPUTextureSamplerBindings = Vector.Storable.fromList . Foldable.toList . fmap SDL.Internal.reprGPUTextureSamplerBinding

-- https://wiki.libsdl.org/SDL3/SDL_BindGPUFragmentSamplers
bindGPUFragmentSamplers :: SDL.Internal.GPURenderPass -> Word32 -> NonEmpty SDL.Internal.GPUTextureSamplerBinding -> IO ()
bindGPUFragmentSamplers (SDL.Internal.GPURenderPass r) (C.CUInt -> i0) (reprGPUTextureSamplerBindings -> sbs) =
  [C.Inline.exp| void { SDL_BindGPUFragmentSamplers($(SDL_GPURenderPass* r), $(unsigned int i0), $vec-ptr:(SDL_GPUTextureSamplerBinding* sbs), $vec-len:sbs) } |]

-- https://wiki.libsdl.org/SDL3/SDL_GenerateMipmapsForGPUTexture

-- https://wiki.libsdl.org/SDL3/SDL_GetWindowSizeInPixels
getWindowSizeInPixels :: SDL.Internal.Window -> IO (Maybe (Word32, Word32))
getWindowSizeInPixels (SDL.Internal.Window win) = evalContT do
  wPtr :: Foreign.Ptr C.CInt <- alloca
  hPtr :: Foreign.Ptr C.CInt <- alloca
  Trans.lift do
    (Foreign.toBool @C.CBool -> success :: Bool) <- [C.Inline.exp| bool { SDL_GetWindowSizeInPixels($(SDL_Window* win), $(int* wPtr), $(int* hPtr)) } |]
    if success
      then do
        winW :: C.CInt <- Foreign.peek wPtr
        winH :: C.CInt <- Foreign.peek hPtr
        pure $ Just (enumToEnum @C.CInt @Word32 winW, enumToEnum @C.CInt @Word32 winH)
      else pure Nothing
