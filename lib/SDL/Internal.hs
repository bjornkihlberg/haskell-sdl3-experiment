{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module SDL.Internal (
  WindowRepr,
  Window (..),
  GPUDeviceRepr,
  GPUDevice (..),
  GPUCommandBufferRepr,
  GPUCommandBuffer (..),
  GPUTextureRepr,
  GPUTexture (..),
  GPURenderPassRepr,
  GPURenderPass (..),
  GPUShaderRepr,
  GPUShader (..),
  GPUGraphicsPipelineRepr,
  GPUGraphicsPipeline (..),
  GPUFenceRepr,
  GPUFence (..),
  GPUBufferRepr,
  GPUBuffer (..),
  GPUTransferBufferRepr,
  GPUTransferBuffer (..),
  GPUCopyPassRepr,
  GPUCopyPass (..),
  FColor (..),
  GPULoadOp (..),
  GPUStoreOp (..),
  GPUColorTargetInfoRepr,
  GPUColorTargetInfo (..),
  GPUDepthStencilTargetInfoRepr,
  GPUDepthStencilTargetInfo (..),
  GPUShaderCreateInfo (..),
  GPUShaderStage (..),
  GPUVertexElementFormat (..),
  GPUVertexAttribute (..),
  GPUVertexInputRate (..),
  GPUVertexBufferDescription (..),
  GPUVertexInputState (..),
  GPUPrimitiveType (..),
  GPUFillMode (..),
  GPUCullMode (..),
  GPUFrontFace (..),
  GPURasterizerState (..),
  GPUSampleCount (..),
  GPUMultisampleState (..),
  GPUCompareOp (..),
  GPUStencilOp (..),
  GPUStencilOpState (..),
  GPUDepthStencilState (..),
  GPUTextureFormat (..),
  GPUBlendFactor (..),
  GPUBlendOp (..),
  GPUColorComponentFlags (..),
  GPUColorTargetBlendState (..),
  GPUColorTargetDescription (..),
  GPUGraphicsPipelineTargetInfo (..),
  GPUGraphicsPipelineCreateInfoRepr,
  GPUGraphicsPipelineCreateInfo (..),
  GPUBufferCreateInfoRepr,
  GPUBufferCreateInfo (..),
  GPUBufferUsageFlags (..),
  GPUTransferBufferCreateInfoRepr,
  GPUTransferBufferCreateInfo (..),
  GPUTransferBufferUsage (..),
  GPUTransferBufferLocationRepr,
  GPUTransferBufferLocation (..),
  GPUBufferRegionRepr,
  GPUBufferRegion (..),
  GPUBufferBindingRepr,
  GPUBufferBinding (..),
  GPUIndexElementSizeRepr,
  GPUIndexElementSize (..),
  GPUTextureCreateInfoRepr,
  GPUTextureCreateInfo (..),
  GPUTextureType (..),
  GPUTextureUsageFlags (..),
  GPUTextureTransferInfoRepr,
  GPUTextureTransferInfo (..),
  GPUTextureRegionRepr,
  GPUTextureRegion (..),
  GPUSamplerCreateInfoRepr,
  GPUSamplerCreateInfo (..),
  GPUSamplerRepr,
  GPUSampler (..),
  GPUFilter (..),
  GPUSamplerMipmapMode (..),
  GPUSamplerAddressMode (..),
  GPUTextureSamplerBindingRepr,
  GPUTextureSamplerBinding (..),
  Event (..),
  ctx,
  reprGPUColorTargetInfo,
  reprGPUDepthStencilTargetInfo,
  reprGPUGraphicsPipelineCreateInfo,
  reprGPUBufferCreateInfo,
  reprGPUTransferBufferCreateInfo,
  reprGPUTransferBufferLocation,
  reprGPUBufferRegion,
  reprGPUBufferBinding,
  reprGPUIndexElementSize,
  reprGPUTextureCreateInfo,
  reprGPUTextureTransferInfo,
  reprGPUTextureRegion,
  replGPUSamplerCreateInfo,
  reprGPUTextureSamplerBinding,
)
where

import Control.Exception qualified as Exception
import Control.Monad.Trans.Class qualified as Trans
import Control.Monad.Trans.Cont (ContT (ContT))
import Data.ByteString qualified as BS
import Data.Coerce (coerce)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe qualified as Maybe
import Data.Set (Set)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Data.Word (Word8)
import Foreign (Word32, (.|.))
import Foreign qualified
import Foreign.C qualified as C
import Foreign.Storable.Generic (W (W))
import Language.C.Inline.Context (Context (ctxTypesTable))
import Language.C.Types qualified as C.Types
import Linear qualified
import Prelude hiding (init)

mallocArray :: forall a r. (Foreign.Storable a) => Int -> ContT r IO (Foreign.Ptr a)
mallocArray n = ContT $ Exception.bracket (Foreign.mallocArray @a n) Foreign.free

vectorToPtr :: forall a b r. (Foreign.Storable b) => (a -> ContT r IO b) -> Vector a -> ContT r IO (Foreign.Ptr b)
vectorToPtr repr xs = do
  xsPtr :: Foreign.Ptr b <- mallocArray @b $ Vector.length xs
  Trans.lift . Foreign.pokeArray xsPtr =<< traverse repr (Vector.toList xs)
  pure xsPtr

-- https://wiki.libsdl.org/SDL3/SDL_Window
data WindowRepr
newtype Window = Window (Foreign.Ptr WindowRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUDevice
data GPUDeviceRepr
newtype GPUDevice = GPUDevice (Foreign.Ptr GPUDeviceRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUCommandBuffer
data GPUCommandBufferRepr
newtype GPUCommandBuffer = GPUCommandBuffer (Foreign.Ptr GPUCommandBufferRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUTexture
data GPUTextureRepr
newtype GPUTexture = GPUTexture (Foreign.Ptr GPUTextureRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPURenderPass
data GPURenderPassRepr
newtype GPURenderPass = GPURenderPass (Foreign.Ptr GPURenderPassRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUShader
data GPUShaderRepr
newtype GPUShader = GPUShader (Foreign.Ptr GPUShaderRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUGraphicsPipeline
data GPUGraphicsPipelineRepr
newtype GPUGraphicsPipeline = GPUGraphicsPipeline (Foreign.Ptr GPUGraphicsPipelineRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUFence
data GPUFenceRepr
newtype GPUFence = GPUFence (Foreign.Ptr GPUFenceRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUBuffer
data GPUBufferRepr
newtype GPUBuffer = GPUBuffer (Foreign.Ptr GPUBufferRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUTransferBuffer
data GPUTransferBufferRepr
newtype GPUTransferBuffer = GPUTransferBuffer (Foreign.Ptr GPUTransferBufferRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUCopyPass
data GPUCopyPassRepr
newtype GPUCopyPass = GPUCopyPass (Foreign.Ptr GPUCopyPassRepr)

-- https://wiki.libsdl.org/SDL3/SDL_GPUSampler
data GPUSamplerRepr
newtype GPUSampler = GPUSampler (Foreign.Ptr GPUSamplerRepr)

-- https://wiki.libsdl.org/SDL3/SDL_FColor
type FColorRepr = W (C.CFloat, C.CFloat, C.CFloat, C.CFloat)
data FColor = FColor {r :: Float, g :: Float, b :: Float, a :: Float}

-- https://wiki.libsdl.org/SDL3/SDL_GPULoadOp
type GPULoadOpRepr = C.CInt
data GPULoadOp = GPULoadOpLoad | GPULoadOpClear | GPULoadOpDontCare
  deriving (Enum)

-- https://wiki.libsdl.org/SDL3/SDL_GPUStoreOp
type GPUStoreOpRepr = C.CInt
data GPUStoreOp = GPUStoreOpStore | GPUStoreOpDontCare | GPUStoreOpResolve | GPUStoreOpReslveAndStore
  deriving (Enum)

-- https://wiki.libsdl.org/SDL3/SDL_GPUColorTargetInfo
type GPUColorTargetInfoRepr =
  W
    ( Foreign.Ptr GPUTextureRepr
    , C.CUInt
    , C.CUInt
    , FColorRepr
    , GPULoadOpRepr
    , GPUStoreOpRepr
    , Foreign.Ptr GPUTextureRepr
    , C.CUInt
    , C.CUInt
    , C.CBool
    , C.CBool
    , C.CUChar
    , C.CUChar
    )

data GPUColorTargetInfo = GPUColorTargetInfo
  { texture :: GPUTexture
  , mip_level :: Word32
  , layer_or_depth_plane :: Word32
  , clear_color :: FColor
  , load_op :: GPULoadOp
  , store_op :: GPUStoreOp
  , resolve_texture :: Maybe GPUTexture
  , resolve_mip_level :: Word32
  , resolve_layer :: Word32
  , cycle :: Bool
  , cycle_resolve_texture :: Bool
  }

reprGPUColorTargetInfo :: GPUColorTargetInfo -> GPUColorTargetInfoRepr
reprGPUColorTargetInfo x =
  W $
    coerce
      ( x.texture
      , x.mip_level
      , x.layer_or_depth_plane
      , (C.CFloat x.clear_color.r, x.clear_color.g, x.clear_color.b, x.clear_color.a)
      , toEnum @C.CInt $ fromEnum x.load_op
      , toEnum @C.CInt $ fromEnum x.store_op
      , maybe (Foreign.nullPtr @GPUTextureRepr) coerce x.resolve_texture
      , x.resolve_mip_level
      , x.resolve_layer
      , Foreign.fromBool @C.CBool x.cycle
      , Foreign.fromBool @C.CBool x.cycle_resolve_texture
      , 0 :: C.CUChar
      , 0 :: C.CUChar
      )

-- https://wiki.libsdl.org/SDL3/SDL_GPUDepthStencilTargetInfo
type GPUDepthStencilTargetInfoRepr =
  W
    ( Foreign.Ptr GPUTextureRepr
    , C.CFloat
    , GPULoadOpRepr
    , GPUStoreOpRepr
    , GPULoadOpRepr
    , GPUStoreOpRepr
    , C.CBool
    , C.CUChar
    , C.CUChar
    , C.CUChar
    )

data GPUDepthStencilTargetInfo = GPUDepthStencilTargetInfo
  { texture :: GPUTexture
  , clear_depth :: Float
  , load_op :: GPULoadOp
  , store_op :: GPUStoreOp
  , stencil_load_op :: GPULoadOp
  , stencil_store_op :: GPUStoreOp
  , cycle :: Bool
  , clear_stencil :: Word8
  }

reprGPUDepthStencilTargetInfo :: GPUDepthStencilTargetInfo -> GPUDepthStencilTargetInfoRepr
reprGPUDepthStencilTargetInfo x =
  W $
    coerce
      ( x.texture
      , x.clear_depth
      , toEnum @C.CInt $ fromEnum x.load_op
      , toEnum @C.CInt $ fromEnum x.store_op
      , toEnum @C.CInt $ fromEnum x.stencil_load_op
      , toEnum @C.CInt $ fromEnum x.stencil_store_op
      , Foreign.fromBool @C.CBool x.cycle
      , x.clear_stencil
      , 0 :: C.CUChar
      , 0 :: C.CUChar
      )

-- https://wiki.libsdl.org/SDL3/SDL_GPUShaderStage
data GPUShaderStage = GPUShaderStageVertex | GPUShaderStageFragment
  deriving (Enum)

-- https://wiki.libsdl.org/SDL3/SDL_GPUShaderCreateInfo
data GPUShaderCreateInfo = GPUShaderCreateInfo
  { code :: BS.ByteString
  , entrypoint :: String
  , stage :: GPUShaderStage
  , num_samplers :: Word32
  , num_storage_textures :: Word32
  , num_storage_buffers :: Word32
  , num_uniform_buffers :: Word32
  }

-- https://wiki.libsdl.org/SDL3/SDL_GPUVertexElementFormat
data GPUVertexElementFormat
  = GPUVertexElementFormatFloat
  | GPUVertexElementFormatFloat2
  | GPUVertexElementFormatFloat3
  | GPUVertexElementFormatFloat4

type GPUVertexElementFormatRepr = C.CInt

instance Enum GPUVertexElementFormat where
  toEnum = \case
    9 -> GPUVertexElementFormatFloat
    10 -> GPUVertexElementFormatFloat2
    11 -> GPUVertexElementFormatFloat3
    12 -> GPUVertexElementFormatFloat4
    x -> error $ show x <> " is not a valid representation of GPUVertexElementFormat"
  fromEnum = \case
    GPUVertexElementFormatFloat -> 9
    GPUVertexElementFormatFloat2 -> 10
    GPUVertexElementFormatFloat3 -> 11
    GPUVertexElementFormatFloat4 -> 12

-- https://wiki.libsdl.org/SDL3/SDL_GPUVertexAttribute
data GPUVertexAttribute = GPUVertexAttribute
  { location :: Word32
  , buffer_slot :: Word32
  , format :: GPUVertexElementFormat
  , offset :: Word32
  }

type GPUVertexAttributeRepr =
  W
    ( C.CUInt
    , C.CUInt
    , GPUVertexElementFormatRepr
    , C.CUInt
    )

reprGPUVertexAttribute :: GPUVertexAttribute -> GPUVertexAttributeRepr
reprGPUVertexAttribute o =
  W
    ( C.CUInt o.location
    , C.CUInt o.buffer_slot
    , toEnum @GPUVertexElementFormatRepr $ fromEnum @GPUVertexElementFormat o.format
    , C.CUInt o.offset
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUVertexInputRate
data GPUVertexInputRate = GPUVertexInputRateVertex | GPUVertexInputRateInstance
  deriving (Enum)

type GPUVertexInputRateRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUVertexBufferDescription
data GPUVertexBufferDescription = GPUVertexBufferDescription
  { slot :: Word32
  , pitch :: Word32
  , input_rate :: GPUVertexInputRate
  }

type GPUVertexBufferDescriptionRepr =
  W
    ( C.CUInt
    , C.CUInt
    , GPUVertexInputRateRepr
    , C.CUInt
    )

reprGPUVertexBufferDescription :: GPUVertexBufferDescription -> GPUVertexBufferDescriptionRepr
reprGPUVertexBufferDescription o =
  W
    ( C.CUInt o.slot
    , C.CUInt o.pitch
    , toEnum @GPUVertexInputRateRepr $ fromEnum @GPUVertexInputRate o.input_rate
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUVertexInputState
data GPUVertexInputState = GPUVertexInputState
  { vertex_buffer_descriptions :: Vector GPUVertexBufferDescription
  , vertex_attributes :: Vector GPUVertexAttribute
  }

type GPUVertexInputStateRepr =
  W
    ( Foreign.Ptr GPUVertexBufferDescriptionRepr
    , C.CUInt
    , Foreign.Ptr GPUVertexAttributeRepr
    , C.CUInt
    )

reprGPUVertexInputState :: GPUVertexInputState -> ContT r IO GPUVertexInputStateRepr
reprGPUVertexInputState o = do
  vertex_buffer_descriptions :: Foreign.Ptr GPUVertexBufferDescriptionRepr <- vectorToPtr (pure . reprGPUVertexBufferDescription) o.vertex_buffer_descriptions
  vertex_attributes :: Foreign.Ptr GPUVertexAttributeRepr <- vectorToPtr (pure . reprGPUVertexAttribute) o.vertex_attributes
  pure $
    W
      ( vertex_buffer_descriptions
      , toEnum @C.CUInt $ Vector.length o.vertex_buffer_descriptions
      , vertex_attributes
      , toEnum @C.CUInt $ Vector.length o.vertex_attributes
      )

-- https://wiki.libsdl.org/SDL3/SDL_GPUPrimitiveType
data GPUPrimitiveType
  = GPUPrimitiveTypeTriangleList
  | GPUPrimitiveTypeTriangleStrip
  | GPUPrimitiveTypeLineList
  | GPUPrimitiveTypeLineStrip
  | GPUPrimitiveTypePointList
  deriving (Enum)

type GPUPrimitiveTypeRepr = C.CInt

reprGPUPrimitiveType :: GPUPrimitiveType -> GPUPrimitiveTypeRepr
reprGPUPrimitiveType = toEnum @GPUPrimitiveTypeRepr . fromEnum @GPUPrimitiveType

-- https://wiki.libsdl.org/SDL3/SDL_GPUFillMode
data GPUFillMode = GPUFillModeFill | GPUFillModeLine
  deriving (Enum)

type GPUFillModeRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUCullMode
data GPUCullMode = GPUCullModeNone | GPUCullModeFront | GPUCullModeBack
  deriving (Enum)

type GPUCullModeRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUFrontFace
data GPUFrontFace = GPUFrontFaceCounterClockwise | GPUFrontFaceClockwise
  deriving (Enum)

type GPUFrontFaceRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPURasterizerState
data GPURasterizerState = GPURasterizerState
  { fill_mode :: GPUFillMode
  , cull_mode :: GPUCullMode
  , front_face :: GPUFrontFace
  , depth_bias_constant_factor :: Float
  , depth_bias_clamp :: Float
  , depth_bias_slope_factor :: Float
  , enable_depth_bias :: Bool
  , enable_depth_clip :: Bool
  }

type GPURasterizerStateRepr =
  W
    ( GPUFillModeRepr
    , GPUCullModeRepr
    , GPUFrontFaceRepr
    , C.CFloat
    , C.CFloat
    , C.CFloat
    , C.CBool
    , C.CBool
    , C.CUChar
    , C.CUChar
    )

reprGPURasterizerState :: GPURasterizerState -> GPURasterizerStateRepr
reprGPURasterizerState o =
  W
    ( toEnum @GPUFillModeRepr $ fromEnum @GPUFillMode o.fill_mode
    , toEnum @GPUCullModeRepr $ fromEnum @GPUCullMode o.cull_mode
    , toEnum @GPUFrontFaceRepr $ fromEnum @GPUFrontFace o.front_face
    , C.CFloat o.depth_bias_constant_factor
    , C.CFloat o.depth_bias_clamp
    , C.CFloat o.depth_bias_slope_factor
    , Foreign.fromBool @C.CBool o.enable_depth_bias
    , Foreign.fromBool @C.CBool o.enable_depth_clip
    , 0
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUSampleCount
data GPUSampleCount = GPUSampleCount1 | GPUSampleCount2 | GPUSampleCount3 | GPUSampleCount4
  deriving (Enum)

type GPUSampleCountRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUMultisampleState
data GPUMultisampleState = GPUMultisampleState
  { sample_count :: GPUSampleCount
  , enable_alpha_to_coverage :: Bool
  }

type GPUMultisampleStateRepr =
  W
    ( GPUSampleCountRepr
    , C.CUInt
    , C.CBool
    , C.CBool
    , C.CUChar
    , C.CUChar
    )

reprGPUMultisampleState :: GPUMultisampleState -> GPUMultisampleStateRepr
reprGPUMultisampleState o =
  W
    ( toEnum @GPUSampleCountRepr $ fromEnum @GPUSampleCount o.sample_count
    , 0
    , 0
    , Foreign.fromBool @C.CBool o.enable_alpha_to_coverage
    , 0
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUCompareOp
data GPUCompareOp
  = GPUCompareOpInvalid
  | GPUCompareOpNever
  | GPUCompareOpLess
  | GPUCompareOpEqual
  | GPUCompareOpLessOrEqual
  | GPUCompareOpGreater
  | GPUCompareOpNotEqual
  | GPUCompareOpGreaterOrEqual
  | GPUCompareOpAlways
  deriving (Enum)

type GPUCompareOpRepr = C.CInt

reprGPUCompareOp :: GPUCompareOp -> GPUCompareOpRepr
reprGPUCompareOp = toEnum @GPUCompareOpRepr . fromEnum @GPUCompareOp

-- https://wiki.libsdl.org/SDL3/SDL_GPUStencilOp
data GPUStencilOp
  = GPUStencilOpInvalid
  | GPUStencilOpKeep
  | GPUStencilOpZero
  | GPUStencilOpReplace
  | GPUStencilOpIncrementAndClamp
  | GPUStencilOpDecrementAndClamp
  | GPUStencilOpInvert
  | GPUStencilOpIncrementAndWrap
  | GPUStencilOpDecrementAndWrap
  deriving (Enum)

type GPUStencilOpRepr = C.CInt

reprGPUStencilOp :: GPUStencilOp -> GPUStencilOpRepr
reprGPUStencilOp = toEnum @GPUStencilOpRepr . fromEnum @GPUStencilOp

-- https://wiki.libsdl.org/SDL3/SDL_GPUStencilOpState
data GPUStencilOpState = GPUStencilOpState
  { fail_op :: GPUStencilOp
  , pass_op :: GPUStencilOp
  , depth_fail_op :: GPUStencilOp
  , compare_op :: GPUCompareOp
  }

type GPUStencilOpStateRepr =
  W
    ( GPUStencilOpRepr
    , GPUStencilOpRepr
    , GPUStencilOpRepr
    , GPUCompareOpRepr
    )

defaultGPUStencilOpStateRepr :: GPUStencilOpStateRepr
defaultGPUStencilOpStateRepr = W (0, 0, 0, 0)

reprGPUStencilOpState :: GPUStencilOpState -> GPUStencilOpStateRepr
reprGPUStencilOpState o =
  W
    ( reprGPUStencilOp o.fail_op
    , reprGPUStencilOp o.pass_op
    , reprGPUStencilOp o.depth_fail_op
    , reprGPUCompareOp o.compare_op
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUDepthStencilState
data GPUDepthStencilState = GPUDepthStencilState
  { compare_op :: Maybe GPUCompareOp
  , back_stencil_state :: Maybe GPUStencilOpState
  , front_stencil_state :: Maybe GPUStencilOpState
  , compare_mask :: Word8
  , write_mask :: Word8
  , enable_depth_write :: Bool
  }

type GPUDepthStencilStateRepr =
  W
    ( GPUCompareOpRepr
    , GPUStencilOpStateRepr
    , GPUStencilOpStateRepr
    , C.CUChar
    , C.CUChar
    , C.CBool
    , C.CBool
    , C.CBool
    , C.CUChar
    , C.CUChar
    , C.CUChar
    )

reprGPUDepthStencilState :: GPUDepthStencilState -> GPUDepthStencilStateRepr
reprGPUDepthStencilState o =
  W
    ( reprGPUCompareOp $ Maybe.fromMaybe GPUCompareOpInvalid o.compare_op
    , maybe defaultGPUStencilOpStateRepr reprGPUStencilOpState o.back_stencil_state
    , maybe defaultGPUStencilOpStateRepr reprGPUStencilOpState o.front_stencil_state
    , C.CUChar o.compare_mask
    , C.CUChar o.write_mask
    , Foreign.fromBool @C.CBool $ Maybe.isJust o.compare_op
    , Foreign.fromBool @C.CBool o.enable_depth_write
    , Foreign.fromBool @C.CBool (Maybe.isJust o.back_stencil_state || Maybe.isJust o.front_stencil_state)
    , 0
    , 0
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureFormat
data GPUTextureFormat
  = GPUTextureFormatInvalid
  | R8G8B8A8_UNORM
  | B8G8R8A8_UNORM
  | R8G8B8A8_UNORM_SRGB
  | B8G8R8A8_UNORM_SRGB
  | D16_UNORM
  | D32_FLOAT
  | D32_FLOAT_S8_UINT
  deriving (Show)

type GPUTextureFormatRepr = C.CInt

defaultGPUTextureFormat :: GPUTextureFormatRepr
defaultGPUTextureFormat = 0

reprGPUTextureFormat :: GPUTextureFormat -> GPUTextureFormatRepr
reprGPUTextureFormat = toEnum @GPUTextureFormatRepr . fromEnum @GPUTextureFormat

instance Enum GPUTextureFormat where
  toEnum = \case
    0 -> GPUTextureFormatInvalid
    4 -> R8G8B8A8_UNORM
    12 -> B8G8R8A8_UNORM
    52 -> R8G8B8A8_UNORM_SRGB
    53 -> B8G8R8A8_UNORM_SRGB
    58 -> D16_UNORM
    60 -> D32_FLOAT
    62 -> D32_FLOAT_S8_UINT
    x -> error $ show x <> " is not a valid representation of GPUTextureFormat"
  fromEnum = \case
    GPUTextureFormatInvalid -> 0
    R8G8B8A8_UNORM -> 4
    B8G8R8A8_UNORM -> 12
    R8G8B8A8_UNORM_SRGB -> 52
    B8G8R8A8_UNORM_SRGB -> 53
    D16_UNORM -> 58
    D32_FLOAT -> 60
    D32_FLOAT_S8_UINT -> 62

-- https://wiki.libsdl.org/SDL3/SDL_GPUBlendFactor
data GPUBlendFactor
  = GPUBlendFactorInvalid
  | GPUBlendFactorZero
  | GPUBlendFactorOne
  | GPUBlendFactorSrcColor
  | GPUBlendFactorOneMinusSrcColor
  | GPUBlendFactorDstColor
  | GPUBlendFactorOneMinusDstColor
  | GPUBlendFactorSrcAlpha
  | GPUBlendFactorOneMinusSrcAlpha
  | GPUBlendFactorDstAlpha
  | GPUBlendFactorOneMinusDstAlpha
  | GPUBlendFactorConstantColor
  | GPUBlendFactorOneMinusConstantColor
  | GPUBlendFactorSrcAlphaSaturate
  deriving (Enum)

type GPUBlendFactorRepr = C.CInt

reprGPUBlendFactor :: GPUBlendFactor -> GPUBlendFactorRepr
reprGPUBlendFactor = toEnum @GPUBlendFactorRepr . fromEnum @GPUBlendFactor

-- https://wiki.libsdl.org/SDL3/SDL_GPUBlendOp
data GPUBlendOp
  = GPUBlendOpInvalid
  | GPUBlendOpAdd
  | GPUBlendOpSubtract
  | GPUBlendOpReverseSubtract
  | GPUBlendOpMin
  | GPUBlendOpMax
  deriving (Enum)

type GPUBlendOpRepr = C.CInt

reprGPUBlendOp :: GPUBlendOp -> GPUBlendOpRepr
reprGPUBlendOp = toEnum @GPUBlendOpRepr . fromEnum @GPUBlendOp

-- https://wiki.libsdl.org/SDL3/SDL_GPUColorComponentFlags
data GPUColorComponentFlags
  = GPUColorComponentFlagsR
  | GPUColorComponentFlagsG
  | GPUColorComponentFlagsB
  | GPUColorComponentFlagsA
  deriving (Eq, Ord)

type GPUColorComponentFlagsRepr = C.CInt

reprGPUColorComponentFlags :: GPUColorComponentFlags -> GPUColorComponentFlagsRepr
reprGPUColorComponentFlags = \case
  GPUColorComponentFlagsR -> Foreign.shiftL 1 0
  GPUColorComponentFlagsG -> Foreign.shiftL 1 1
  GPUColorComponentFlagsB -> Foreign.shiftL 1 2
  GPUColorComponentFlagsA -> Foreign.shiftL 1 3

-- https://wiki.libsdl.org/SDL3/SDL_GPUColorTargetBlendState
data GPUColorTargetBlendState = GPUColorTargetBlendState
  { src_color_blendfactor :: GPUBlendFactor
  , dst_color_blendfactor :: GPUBlendFactor
  , color_blend_op :: GPUBlendOp
  , src_alpha_blendfactor :: GPUBlendFactor
  , dst_alpha_blendfactor :: GPUBlendFactor
  , alpha_blend_op :: GPUBlendOp
  , color_write_mask :: Maybe (Set GPUColorComponentFlags)
  , enable_blend :: Bool
  }

type GPUColorTargetBlendStateRepr =
  W
    ( GPUBlendFactorRepr
    , GPUBlendFactorRepr
    , GPUBlendOpRepr
    , GPUBlendFactorRepr
    , GPUBlendFactorRepr
    , GPUBlendOpRepr
    , GPUColorComponentFlagsRepr
    , C.CBool
    , C.CBool
    , C.CUChar
    , C.CUChar
    )

reprGPUColorTargetBlendState :: GPUColorTargetBlendState -> GPUColorTargetBlendStateRepr
reprGPUColorTargetBlendState o =
  W
    ( reprGPUBlendFactor o.src_color_blendfactor
    , reprGPUBlendFactor o.dst_color_blendfactor
    , reprGPUBlendOp o.color_blend_op
    , reprGPUBlendFactor o.src_alpha_blendfactor
    , reprGPUBlendFactor o.dst_alpha_blendfactor
    , reprGPUBlendOp o.alpha_blend_op
    , maybe 0 (foldl (\acc (reprGPUColorComponentFlags -> x) -> acc .|. x) 0) o.color_write_mask
    , Foreign.fromBool @C.CBool o.enable_blend
    , Foreign.fromBool @C.CBool $ Maybe.isJust o.color_write_mask
    , 0
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUColorTargetDescription
data GPUColorTargetDescription = GPUColorTargetDescription
  { format :: GPUTextureFormat
  , blend_state :: GPUColorTargetBlendState
  }

type GPUColorTargetDescriptionRepr =
  W
    ( GPUTextureFormatRepr
    , GPUColorTargetBlendStateRepr
    )

reprGPUColorTargetDescription :: GPUColorTargetDescription -> GPUColorTargetDescriptionRepr
reprGPUColorTargetDescription o =
  W
    ( reprGPUTextureFormat o.format
    , reprGPUColorTargetBlendState o.blend_state
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUGraphicsPipelineTargetInfo
data GPUGraphicsPipelineTargetInfo = GPUGraphicsPipelineTargetInfo
  { color_target_descriptions :: Vector GPUColorTargetDescription
  , depth_stencil_format :: Maybe GPUTextureFormat
  }

type GPUGraphicsPipelineTargetInfoRepr =
  W
    ( Foreign.Ptr GPUColorTargetDescriptionRepr
    , C.CUInt
    , GPUTextureFormatRepr
    , C.CBool
    , C.CUChar
    , C.CUChar
    , C.CUChar
    )

reprGPUGraphicsPipelineTargetInfo :: GPUGraphicsPipelineTargetInfo -> ContT r IO GPUGraphicsPipelineTargetInfoRepr
reprGPUGraphicsPipelineTargetInfo o = do
  color_target_descriptions :: Foreign.Ptr GPUColorTargetDescriptionRepr <- vectorToPtr (pure . reprGPUColorTargetDescription) o.color_target_descriptions
  pure $
    W
      ( color_target_descriptions
      , toEnum @C.CUInt $ Vector.length o.color_target_descriptions
      , maybe defaultGPUTextureFormat reprGPUTextureFormat o.depth_stencil_format
      , Foreign.fromBool @C.CBool $ Maybe.isJust o.depth_stencil_format
      , 0
      , 0
      , 0
      )

-- https://wiki.libsdl.org/SDL3/SDL_GPUGraphicsPipelineCreateInfo
data GPUGraphicsPipelineCreateInfo = GPUGraphicsPipelineCreateInfo
  { vertex_shader :: GPUShader
  , fragment_shader :: GPUShader
  , vertex_input_state :: GPUVertexInputState
  , primitive_type :: GPUPrimitiveType
  , rasterizer_state :: GPURasterizerState
  , multisample_state :: GPUMultisampleState
  , depth_stencil_state :: GPUDepthStencilState
  , target_info :: GPUGraphicsPipelineTargetInfo
  }

-- https://wiki.libsdl.org/SDL3/SDL_PropertiesID
type PropertiesIDRepr = C.CUInt

type GPUGraphicsPipelineCreateInfoRepr =
  W
    ( Foreign.Ptr GPUShaderRepr
    , Foreign.Ptr GPUShaderRepr
    , GPUVertexInputStateRepr
    , GPUPrimitiveTypeRepr
    , GPURasterizerStateRepr
    , GPUMultisampleStateRepr
    , GPUDepthStencilStateRepr
    , GPUGraphicsPipelineTargetInfoRepr
    , PropertiesIDRepr
    )

reprGPUGraphicsPipelineCreateInfo :: GPUGraphicsPipelineCreateInfo -> ContT r IO GPUGraphicsPipelineCreateInfoRepr
reprGPUGraphicsPipelineCreateInfo o = do
  vertex_input_state :: GPUVertexInputStateRepr <- reprGPUVertexInputState o.vertex_input_state
  target_info :: GPUGraphicsPipelineTargetInfoRepr <- reprGPUGraphicsPipelineTargetInfo o.target_info
  pure $
    W
      ( coerce o.vertex_shader
      , coerce o.fragment_shader
      , vertex_input_state
      , reprGPUPrimitiveType o.primitive_type
      , reprGPURasterizerState o.rasterizer_state
      , reprGPUMultisampleState o.multisample_state
      , reprGPUDepthStencilState o.depth_stencil_state
      , target_info
      , 0
      )

-- https://wiki.libsdl.org/SDL3/SDL_GPUBufferUsageFlags
data GPUBufferUsageFlags
  = GPUBufferUsageFlagsVertex
  | GPUBufferUsageFlagsIndex
  | GPUBufferUsageFlagsIndirect
  | GPUBufferUsageFlagsGraphicsStorageRead
  | GPUBufferUsageFlagsComputeStorageRead
  | GPUBufferUsageFlagsComputeStorageWrite

type GPUBufferUsageFlagsRepr = C.CUInt

reprGPUBufferUsageFlags :: GPUBufferUsageFlags -> GPUBufferUsageFlagsRepr
reprGPUBufferUsageFlags = \case
  GPUBufferUsageFlagsVertex -> Foreign.shiftL 1 0
  GPUBufferUsageFlagsIndex -> Foreign.shiftL 1 1
  GPUBufferUsageFlagsIndirect -> Foreign.shiftL 1 2
  GPUBufferUsageFlagsGraphicsStorageRead -> Foreign.shiftL 1 3
  GPUBufferUsageFlagsComputeStorageRead -> Foreign.shiftL 1 4
  GPUBufferUsageFlagsComputeStorageWrite -> Foreign.shiftL 1 5

-- https://wiki.libsdl.org/SDL3/SDL_GPUBufferCreateInfo
data GPUBufferCreateInfo = GPUBufferCreateInfo
  { usage :: NonEmpty GPUBufferUsageFlags
  , size :: Word32
  }

type GPUBufferCreateInfoRepr =
  W
    ( GPUBufferUsageFlagsRepr
    , C.CUInt
    )

reprGPUBufferCreateInfo :: GPUBufferCreateInfo -> GPUBufferCreateInfoRepr
reprGPUBufferCreateInfo o =
  W
    ( foldl (\acc (reprGPUBufferUsageFlags -> x) -> acc .|. x) (reprGPUBufferUsageFlags (NonEmpty.head o.usage)) (NonEmpty.tail o.usage)
    , C.CUInt o.size
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUTransferBufferUsage
data GPUTransferBufferUsage
  = GPUTransferBufferUsageUpload
  | GPUTransferBufferUsageDownload
  deriving (Enum)

type GPUTransferBufferUsageRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUTransferBufferCreateInfo
data GPUTransferBufferCreateInfo = GPUTransferBufferCreateInfo
  { usage :: GPUTransferBufferUsage
  , size :: Word32
  }

type GPUTransferBufferCreateInfoRepr =
  W
    ( GPUTransferBufferUsageRepr
    , C.CUInt
    )

reprGPUTransferBufferCreateInfo :: GPUTransferBufferCreateInfo -> GPUTransferBufferCreateInfoRepr
reprGPUTransferBufferCreateInfo o =
  W
    ( toEnum @GPUTransferBufferUsageRepr $ fromEnum @GPUTransferBufferUsage o.usage
    , C.CUInt o.size
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUTransferBufferLocation
data GPUTransferBufferLocation = GPUTransferBufferLocation
  { transfer_buffer :: GPUTransferBuffer
  , offset :: Word32
  }

type GPUTransferBufferLocationRepr =
  W
    ( Foreign.Ptr GPUTransferBufferRepr
    , C.CUInt
    )

reprGPUTransferBufferLocation :: GPUTransferBufferLocation -> GPUTransferBufferLocationRepr
reprGPUTransferBufferLocation o = coerce $ W (o.transfer_buffer, o.offset)

-- https://wiki.libsdl.org/SDL3/SDL_GPUBufferRegion
data GPUBufferRegion = GPUBufferRegion
  { buffer :: GPUBuffer
  , offset :: Word32
  , size :: Word32
  }

type GPUBufferRegionRepr =
  W
    ( Foreign.Ptr GPUBufferRepr
    , C.CUInt
    , C.CUInt
    )

reprGPUBufferRegion :: GPUBufferRegion -> GPUBufferRegionRepr
reprGPUBufferRegion o = coerce $ W (o.buffer, o.offset, o.size)

-- https://wiki.libsdl.org/SDL3/SDL_GPUBufferBinding
data GPUBufferBinding = GPUBufferBinding
  { buffer :: GPUBuffer
  , offset :: Word32
  }

type GPUBufferBindingRepr =
  W
    ( Foreign.Ptr GPUBufferRepr
    , C.CUInt
    )

reprGPUBufferBinding :: GPUBufferBinding -> GPUBufferBindingRepr
reprGPUBufferBinding o = coerce $ W (o.buffer, o.offset)

-- https://wiki.libsdl.org/SDL3/SDL_GPUIndexElementSize
data GPUIndexElementSize
  = GPUIndexElementSize16Bit
  | GPUIndexElementSize32Bit
  deriving (Enum)

type GPUIndexElementSizeRepr = C.CInt

reprGPUIndexElementSize :: GPUIndexElementSize -> GPUIndexElementSizeRepr
reprGPUIndexElementSize = toEnum @GPUIndexElementSizeRepr . fromEnum @GPUIndexElementSize

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureType
data GPUTextureType
  = GPUTextureType2D
  | GPUTextureType2DArray
  | GPUTextureType3D
  | GPUTextureTypeCube
  | GPUTextureTypeCubeArray
  deriving (Enum)

type GPUTextureTypeRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureUsageFlags
data GPUTextureUsageFlags
  = GPUTextureUsageFlagsSampler
  | GPUTextureUsageFlagsColorTarget
  | GPUTextureUsageFlagsDepthStencilTarget
  | GPUTextureUsageFlagsGraphicsStorageRead
  | GPUTextureUsageFlagsComputeStorageRead
  | GPUTextureUsageFlagsComputeStorageWrite
  | GPUTextureUsageFlagsComputeStorageReadWrite
  deriving (Enum, Eq, Ord)

type GPUTextureUsageFlagsRepr = C.CUInt

reprGPUTextureUsageFlags :: GPUTextureUsageFlags -> GPUTextureUsageFlagsRepr
reprGPUTextureUsageFlags = Foreign.shiftL 1 . fromEnum

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureCreateInfo
data GPUTextureCreateInfo = GPUTextureCreateInfo
  { typ :: GPUTextureType
  , format :: GPUTextureFormat
  , usage :: Set GPUTextureUsageFlags
  , width :: Word32
  , height :: Word32
  , layer_count_or_depth :: Word32
  , num_levels :: Word32
  , sample_count :: GPUSampleCount
  }

type GPUTextureCreateInfoRepr =
  W
    ( GPUTextureTypeRepr
    , GPUTextureFormatRepr
    , GPUTextureUsageFlagsRepr
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , GPUSampleCountRepr
    , PropertiesIDRepr
    )

reprGPUTextureCreateInfo :: GPUTextureCreateInfo -> GPUTextureCreateInfoRepr
reprGPUTextureCreateInfo o =
  W
    ( toEnum @GPUTextureTypeRepr $ fromEnum @GPUTextureType o.typ
    , reprGPUTextureFormat o.format
    , foldl (\acc (reprGPUTextureUsageFlags -> x) -> acc .|. x) 0 o.usage
    , C.CUInt o.width
    , C.CUInt o.height
    , C.CUInt o.layer_count_or_depth
    , C.CUInt o.num_levels
    , toEnum @GPUSampleCountRepr $ fromEnum @GPUSampleCount o.sample_count
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureTransferInfo
data GPUTextureTransferInfo = GPUTextureTransferInfo
  { transfer_buffer :: GPUTransferBuffer
  , offset :: Word32
  , pixels_per_row :: Word32
  , rows_per_layer :: Word32
  }

type GPUTextureTransferInfoRepr =
  W
    ( Foreign.Ptr GPUTransferBufferRepr
    , C.CUInt
    , C.CUInt
    , C.CUInt
    )

reprGPUTextureTransferInfo :: GPUTextureTransferInfo -> GPUTextureTransferInfoRepr
reprGPUTextureTransferInfo o =
  coerce $ W (o.transfer_buffer, o.offset, o.pixels_per_row, o.rows_per_layer)

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureRegion
data GPUTextureRegion = GPUTextureRegion
  { texture :: GPUTexture
  , mip_level :: Word32
  , layer :: Word32
  , x :: Word32
  , y :: Word32
  , z :: Word32
  , w :: Word32
  , h :: Word32
  , d :: Word32
  }

type GPUTextureRegionRepr =
  W
    ( Foreign.Ptr GPUTextureRepr
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , C.CUInt
    , C.CUInt
    )

reprGPUTextureRegion :: GPUTextureRegion -> GPUTextureRegionRepr
reprGPUTextureRegion o =
  coerce $ W (o.texture, o.mip_level, o.layer, o.x, o.y, o.z, o.w, o.h, o.d)

-- https://wiki.libsdl.org/SDL3/SDL_GPUFilter
data GPUFilter
  = GPUFilterNearest
  | GPUFilterLinear
  deriving (Enum)

type GPUFilterRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUSamplerMipmapMode
data GPUSamplerMipmapMode
  = GPUSamplerMipmapModeNearest
  | GPUSamplerMipmapModeLinear
  deriving (Enum)

type GPUSamplerMipmapModeRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUSamplerAddressMode
data GPUSamplerAddressMode
  = GPUSamplerAddressModeRepeat
  | GPUSamplerAddressModeMirroredRepeat
  | GPUSamplerAddressModeClampToEdge
  deriving (Enum)

type GPUSamplerAddressModeRepr = C.CInt

-- https://wiki.libsdl.org/SDL3/SDL_GPUSamplerCreateInfo
data GPUSamplerCreateInfo = GPUSamplerCreateInfo
  { min_filter :: GPUFilter
  , mag_filter :: GPUFilter
  , mipmap_mode :: GPUSamplerMipmapMode
  , address_mode_u :: GPUSamplerAddressMode
  , address_mode_v :: GPUSamplerAddressMode
  , address_mode_w :: GPUSamplerAddressMode
  , mip_lod_bias :: Float
  , max_anisotropy :: Maybe Float
  , compare_op :: GPUCompareOp
  , min_lod :: Float
  , max_lod :: Float
  , enable_compare :: Bool
  }

type GPUSamplerCreateInfoRepr =
  W
    ( GPUFilterRepr
    , GPUFilterRepr
    , GPUSamplerMipmapModeRepr
    , GPUSamplerAddressModeRepr
    , GPUSamplerAddressModeRepr
    , GPUSamplerAddressModeRepr
    , C.CFloat
    , C.CFloat
    , GPUCompareOpRepr
    , C.CFloat
    , C.CFloat
    , C.CBool
    , C.CBool
    , C.CUChar
    , C.CUChar
    )

replGPUSamplerCreateInfo :: GPUSamplerCreateInfo -> GPUSamplerCreateInfoRepr
replGPUSamplerCreateInfo o =
  W
    ( toEnum @GPUFilterRepr $ fromEnum @GPUFilter o.min_filter
    , toEnum @GPUFilterRepr $ fromEnum @GPUFilter o.mag_filter
    , toEnum @GPUSamplerMipmapModeRepr $ fromEnum @GPUSamplerMipmapMode o.mipmap_mode
    , toEnum @GPUSamplerAddressModeRepr $ fromEnum @GPUSamplerAddressMode o.address_mode_u
    , toEnum @GPUSamplerAddressModeRepr $ fromEnum @GPUSamplerAddressMode o.address_mode_v
    , toEnum @GPUSamplerAddressModeRepr $ fromEnum @GPUSamplerAddressMode o.address_mode_w
    , C.CFloat o.mip_lod_bias
    , maybe 0.0 C.CFloat o.max_anisotropy
    , toEnum @GPUCompareOpRepr $ fromEnum @GPUCompareOp o.compare_op
    , C.CFloat o.min_lod
    , C.CFloat o.max_lod
    , Foreign.fromBool @C.CBool $ Maybe.isJust o.max_anisotropy
    , Foreign.fromBool @C.CBool o.enable_compare
    , 0
    , 0
    )

-- https://wiki.libsdl.org/SDL3/SDL_GPUTextureSamplerBinding
data GPUTextureSamplerBinding = GPUTextureSamplerBinding
  { texture :: GPUTexture
  , sampler :: GPUSampler
  }

type GPUTextureSamplerBindingRepr =
  W
    ( Foreign.Ptr GPUTextureRepr
    , Foreign.Ptr GPUSamplerRepr
    )

reprGPUTextureSamplerBinding :: GPUTextureSamplerBinding -> GPUTextureSamplerBindingRepr
reprGPUTextureSamplerBinding o = coerce $ W (o.texture, o.sampler)

-- https://wiki.libsdl.org/SDL3/SDL_Event
data Event
  = -- https://wiki.libsdl.org/SDL3/SDL_QuitEvent
    QuitEvent
  | -- https://wiki.libsdl.org/SDL3/SDL_KeyboardEvent
    KeyboardEvent {scancode :: Int, repeat :: Bool, down :: Bool}
  | -- https://wiki.libsdl.org/SDL3/SDL_MouseMotionEvent
    MouseMotionEvent {position :: Linear.V2 Float, relative :: Linear.V2 Float}
  | -- https://wiki.libsdl.org/SDL3/SDL_MouseButtonEvent
    MouseButtonEvent {position :: Linear.V2 Float, button :: Word8, down :: Bool}
  | -- https://wiki.libsdl.org/SDL3/SDL_MouseWheelEvent
    MouseWheelEvent {position :: Linear.V2 Float, amount :: Float}
  deriving (Show, Eq)

ctx :: Context
ctx =
  mempty
    { ctxTypesTable =
        [ (C.Types.TypeName "SDL_Window", [t|WindowRepr|])
        , (C.Types.TypeName "SDL_GPUDevice", [t|GPUDeviceRepr|])
        , (C.Types.TypeName "SDL_GPUCommandBuffer", [t|GPUCommandBufferRepr|])
        , (C.Types.TypeName "SDL_GPUTexture", [t|GPUTextureRepr|])
        , (C.Types.TypeName "SDL_GPURenderPass", [t|GPURenderPassRepr|])
        , (C.Types.TypeName "SDL_GPUColorTargetInfo", [t|GPUColorTargetInfoRepr|])
        , (C.Types.TypeName "SDL_GPUDepthStencilTargetInfo", [t|GPUDepthStencilTargetInfoRepr|])
        , (C.Types.TypeName "SDL_GPUShader", [t|GPUShaderRepr|])
        , (C.Types.TypeName "SDL_GPUGraphicsPipeline", [t|GPUGraphicsPipelineRepr|])
        , (C.Types.TypeName "SDL_GPUGraphicsPipelineCreateInfo", [t|GPUGraphicsPipelineCreateInfoRepr|])
        , (C.Types.TypeName "SDL_GPUTextureFormat", [t|GPUTextureFormatRepr|])
        , (C.Types.TypeName "SDL_GPUFence", [t|GPUFenceRepr|])
        , (C.Types.TypeName "SDL_GPUBuffer", [t|GPUBufferRepr|])
        , (C.Types.TypeName "SDL_GPUBufferCreateInfo", [t|GPUBufferCreateInfoRepr|])
        , (C.Types.TypeName "SDL_GPUTransferBuffer", [t|GPUTransferBufferRepr|])
        , (C.Types.TypeName "SDL_GPUTransferBufferCreateInfo", [t|GPUTransferBufferCreateInfoRepr|])
        , (C.Types.TypeName "SDL_GPUCopyPass", [t|GPUCopyPassRepr|])
        , (C.Types.TypeName "SDL_GPUTransferBufferLocation", [t|GPUTransferBufferLocationRepr|])
        , (C.Types.TypeName "SDL_GPUBufferRegion", [t|GPUBufferRegionRepr|])
        , (C.Types.TypeName "SDL_GPUBufferBinding", [t|GPUBufferBindingRepr|])
        , (C.Types.TypeName "SDL_GPUIndexElementSize", [t|GPUIndexElementSizeRepr|])
        , (C.Types.TypeName "SDL_GPUTextureCreateInfo", [t|GPUTextureCreateInfoRepr|])
        , (C.Types.TypeName "SDL_GPUTextureTransferInfo", [t|GPUTextureTransferInfoRepr|])
        , (C.Types.TypeName "SDL_GPUTextureRegion", [t|GPUTextureRegionRepr|])
        , (C.Types.TypeName "SDL_GPUSamplerCreateInfo", [t|GPUSamplerCreateInfoRepr|])
        , (C.Types.TypeName "SDL_GPUSampler", [t|GPUSamplerRepr|])
        , (C.Types.TypeName "SDL_GPUTextureSamplerBinding", [t|GPUTextureSamplerBindingRepr|])
        ]
    }
