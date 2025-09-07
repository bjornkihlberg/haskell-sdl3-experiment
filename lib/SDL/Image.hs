{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module SDL.Image (
  Surface (..),
  load,
) where

import Control.Monad qualified as Control
import Data.ByteString qualified as BS
import Data.String (fromString)
import Data.Word (Word32)
import Foreign qualified
import Foreign.C qualified as C
import Foreign.Storable.Generic (W (W))
import Language.C.Inline qualified as C.Inline
import Numeric qualified
import SDL.Internal qualified

C.Inline.context $ C.Inline.baseCtx <> C.Inline.bsCtx

C.Inline.include "<SDL3_image/SDL_image.h>"
C.Inline.include "<SDL3/SDL_surface.h>"

-- https://wiki.libsdl.org/SDL3/SDL_PixelFormat
data PixelFormat
  = RGBA32
  | ARGB32
  | BGRA32
  | RGB24
  | BGR24
  deriving (Eq, Show)

type PixelFormatRepr = C.CUInt

rgba32Repr :: PixelFormatRepr
rgba32Repr = 0x16762004

-- https://wiki.libsdl.org/SDL3/SDL_SurfaceFlags
type SurfaceFlagsRepr = C.CUInt

-- https://wiki.libsdl.org/SDL3/SDL_Surface
data Surface = Surface
  { format :: SDL.Internal.GPUTextureFormat
  , width :: Word32
  , height :: Word32
  , pitch :: Word32
  , pixels :: BS.ByteString
  }

type SurfaceRepr =
  W
    ( SurfaceFlagsRepr
    , PixelFormatRepr
    , C.CInt
    , C.CInt
    , C.CInt
    , Foreign.Ptr ()
    , C.CInt
    , Foreign.Ptr ()
    )

i32Tou32 :: C.CInt -> Word32
i32Tou32 = toEnum @Word32 . fromEnum @C.CInt

pixelFormatToGPUTextureFormat :: PixelFormatRepr -> PixelFormat
pixelFormatToGPUTextureFormat = \case
  0x16762004 -> RGBA32
  0x16862004 -> ARGB32
  0x16362004 -> BGRA32
  0x17101803 -> RGB24
  0x17401803 -> BGR24
  x -> error $ "0x" <> Numeric.showHex x " is not a valid representation for PixelFormat"

load :: FilePath -> IO Surface
load (fromString @BS.ByteString -> fp) = do
  surface0ReprPtr :: Foreign.Ptr () <- [C.Inline.exp| void* { IMG_Load($bs-cstr:fp) } |]
  Control.when (surface0ReprPtr == Foreign.nullPtr) $ error $ "failed to load image " <> show fp

  W (_, pixelFormatToGPUTextureFormat -> format, _, _, _, _, _, _) <-
    Foreign.peek $ Foreign.castPtr @() @SurfaceRepr surface0ReprPtr

  surface1ReprPtr :: Foreign.Ptr () <-
    if format == RGBA32
      then pure surface0ReprPtr
      else do
        -- https://wiki.libsdl.org/SDL3/SDL_ConvertSurface
        surfaceReprPtr :: Foreign.Ptr () <- [C.Inline.exp| void* { SDL_ConvertSurface($(void* surface0ReprPtr), $(unsigned int rgba32Repr)) } |]
        Control.when (surfaceReprPtr == Foreign.nullPtr) $ error $ "failed to convert image " <> show fp
        [C.Inline.exp| void { SDL_DestroySurface($(void* surface0ReprPtr)) } |]
        pure surfaceReprPtr

  W (_, pixelFormatToGPUTextureFormat -> RGBA32, i32Tou32 -> width, i32Tou32 -> height, i32Tou32 -> pitch, pixelsPtr :: Foreign.Ptr (), _, _) <-
    Foreign.peek $ Foreign.castPtr @() @SurfaceRepr surface1ReprPtr

  pixels :: BS.ByteString <- BS.packCStringLen (Foreign.castPtr @() @C.CChar pixelsPtr, fromEnum @Word32 $ pitch * height)

  -- https://wiki.libsdl.org/SDL3/SDL_DestroySurface
  [C.Inline.exp| void { SDL_DestroySurface($(void* surface1ReprPtr)) } |]

  pure Surface{format = SDL.Internal.R8G8B8A8_UNORM, width, height, pitch, pixels}
