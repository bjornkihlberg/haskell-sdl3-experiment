module MSF.Camera (
  Camera (..),
  Event (..),
  Config (..),
  Turns (..),
  matrixS,
) where

import Control.Arrow qualified as Arrow
import Data.MonadicStreamFunction qualified as Dunai
import Data.Ord (clamp)
import Data.Word (Word32)
import Linear ((!*!))
import Linear qualified

newtype Turns = Turns Float
  deriving (Num, Fractional, Eq, Ord)

data Camera = Camera
  { target :: Linear.V3 Float
  , zRotation :: Turns
  , xRotation :: Turns
  , distance :: Float
  }

data Event
  = ZoomEvent Float
  | OrbitEvent (Linear.V2 Float)
  | PanEvent (Linear.V2 Float)

data Config = Config
  { fov :: Float
  , minDistance :: Float
  , maxDistance :: Float
  , width :: Word32
  , height :: Word32
  , minZoomAmount :: Float
  , zoomSpeed :: Float
  }

type CameraMatrix = Linear.M44 Float

turnsToRadians :: Turns -> Float
turnsToRadians (Turns x) = 2.0 * pi * x

correctCamera :: Config -> Camera -> Camera
correctCamera config camera =
  camera
    { distance = max config.minZoomAmount camera.distance
    , xRotation = clamp (-0.249, 0.249) camera.xRotation
    }

matrixS :: forall m. (Monad m) => Config -> Camera -> Dunai.MSF m [Event] CameraMatrix
matrixS config (correctCamera config -> camera) =
  let
    epsilon :: Float
    epsilon = 0.00001

    zoomSpeed :: Float
    zoomSpeed = config.zoomSpeed + 1.0

    projectionMatrix :: Linear.M44 Float =
      Linear.perspective
        (pi * clamp (epsilon, 1.0 - epsilon) config.fov)
        (fromIntegral config.width / fromIntegral config.height)
        (max epsilon config.minDistance)
        (max (config.minDistance + epsilon) config.maxDistance)

    cameraMatrix :: Camera -> CameraMatrix
    cameraMatrix Camera{target, zRotation = turnsToRadians -> z, distance = (zoomSpeed **) -> d, xRotation = turnsToRadians -> x} =
      let
        viewMatrix :: Linear.M44 Float =
          Linear.lookAt
            (target + Linear.V3 (d * sin z * cos x) (d * cos z * cos x) (d * sin x))
            target
            (Linear.V3 0.0 0.0 1.0)
       in
        Linear.transpose $ projectionMatrix !*! viewMatrix

    reduceCameraEvents :: [Event] -> (Float, Linear.V2 Float, Linear.V2 Float)
    reduceCameraEvents =
      foldl
        ( \(zoom, pan, orbit) -> \case
            ZoomEvent dzoom -> (zoom - dzoom, pan, orbit)
            OrbitEvent dorbit -> (zoom, pan, orbit + dorbit)
            PanEvent dpan -> (zoom, pan + dpan, orbit)
        )
        (0.0, 0.0, 0.0)

    cameraMachine :: ([Event], (CameraMatrix, Camera)) -> (CameraMatrix, (CameraMatrix, Camera))
    cameraMachine (reduceCameraEvents -> change, (mat, cam)) = case change of
      (0.0, 0.0, 0.0) -> (mat, (mat, cam))
      (dzoom, Linear.V2 lr ud, Linear.V2 longitude latitude) ->
        let cam' :: Camera
            cam' =
              correctCamera
                config
                Camera
                  { distance = cam.distance + dzoom
                  , zRotation = cam.zRotation + Turns (0.001 * longitude)
                  , xRotation = cam.xRotation + Turns (0.001 * latitude)
                  , target =
                      let z = turnsToRadians cam.zRotation
                          x = turnsToRadians cam.xRotation
                          c :: Float = 0.002 * (zoomSpeed ** (cam.distance + 1.0))
                       in cam.target
                            + Linear.V3
                              (c * (lr * cos z * cos x - ud * sin z * sin x + lr * cos z * abs (sin x)))
                              (c * (-(lr * sin z * cos x) - ud * cos z * sin x - lr * sin z * abs (sin x)))
                              (c * (ud * cos x))
                  }
            mat' :: Linear.M44 Float
            mat' = cameraMatrix cam'
         in (mat', (mat', cam'))
   in
    Dunai.feedback (cameraMatrix camera, camera) $ Arrow.arr cameraMachine
