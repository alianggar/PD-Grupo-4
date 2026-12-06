module Sprites
  ( Sprites(..)
  , nombreFrame, cargarImagen, cargarSecuencia, cargarSprites
  , buscarFrames, elegirFrame
  ) where

import Control.Exception (IOException, catch)
import qualified Data.Map as Map
import Graphics.Gloss
  ( BitmapFormat(..), Picture, PixelFormat(..), RowOrder(..)
  , bitmapOfForeignPtr, blank, scale
  )
-- Justificación: decodificación de imágenes PNG mediante JuicyPixels.
import Codec.Picture (convertRGBA8, imageData, imageHeight, imageWidth, readImage)
-- Justificación: obtención del ForeignPtr de píxeles para crear bitmaps en Gloss.
import Data.Vector.Storable (unsafeToForeignPtr0)

import Nivel (NivelData, tiposEnemigo)
import Tipos (Accion(..), dimensionesJugador)

-- Colección de fotogramas cargados para entidades y elementos del nivel.
data Sprites = Sprites
  { acciones   :: Map.Map String (Map.Map Accion [Picture])
  , plataforma :: [Picture]
  , fondo      :: [Picture]
  , meta       :: [Picture]
  } deriving (Eq, Show)

-- Construye la ruta de un fotograma numerado con tres cifras a partir de un prefijo.
nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n = prefijo ++ tresCifras (max 0 n) ++ ".png"
  where
    tresCifras k
      | k < 10    = "00" ++ show k
      | k < 100   = "0"  ++ show k
      | otherwise = show k

-- Lee una imagen PNG y la escala al tamaño indicado, devolviendo Nothing si falla.
cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta ancho alto =
  catch (leerYEscalar ruta ancho alto) manejarError
  where
    manejarError :: IOException -> IO (Maybe Picture)
    manejarError _ = return Nothing

    leerYEscalar :: FilePath -> Float -> Float -> IO (Maybe Picture)
    leerYEscalar r wObj hObj = do
      res <- readImage r
      case res of
        Left _    -> return Nothing
        Right dyn ->
          let rgba    = convertRGBA8 dyn
              wImg    = imageWidth rgba
              hImg    = imageHeight rgba
              (fp, _) = unsafeToForeignPtr0 (imageData rgba)
              picBase = bitmapOfForeignPtr wImg hImg (BitmapFormat TopToBottom PxRGBA) fp True
              sx      = wObj / fromIntegral wImg
              sy      = hObj / fromIntegral hImg
          in if wImg <= 0 || hImg <= 0
               then return Nothing
               else return (Just (scale sx sy picBase))

-- Carga secuencialmente fotogramas desde el índice 1 hasta encontrar el primero que falte.
cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = go 1
  where
    go n = do
      mPic <- cargarImagen (nombreFrame prefijo n) ancho alto
      case mPic of
        Nothing  -> return []
        Just pic -> do
          resto <- go (n + 1)
          return (pic : resto)

-- Carga todos los sprites del jugador, el escenario y los enemigos de un nivel.
cargarSprites :: Int -> NivelData -> IO Sprites
cargarSprites n nd = do
  let cargarAccionJug acc carpeta pref = do
        let (w, h) = dimensionesJugador acc
        fs <- cargarSecuencia ("sprites/player/" ++ carpeta ++ "/" ++ pref) w h
        return (acc, fs)
  accJugador <- sequence
    [ cargarAccionJug Caminar        "walk"      "walk"
    , cargarAccionJug Parado         "stop"      "stop"
    , cargarAccionJug SaltarSubiendo "jump_up"   "jump"
    , cargarAccionJug SaltarCayendo  "jump_down" "jump"
    , cargarAccionJug Agachar        "crouch"    "crouch"
    ]
  let baseNivel = "levels/" ++ show n ++ "/sprites/"
  fsPlat  <- cargarSecuencia (baseNivel ++ "platform/platform") 160 60
  fsFondo <- cargarSecuencia (baseNivel ++ "background/back") 1000 600
  fsMeta  <- cargarSecuencia (baseNivel ++ "meta/meta") 100 60
  let cargarEnemigoTipo tipo = do
        fs <- cargarSecuencia (baseNivel ++ "enemies/" ++ tipo ++ "/caminar/" ++ tipo) 100 100
        return (tipo, Map.singleton Caminar fs)
  accEnemigos <- mapM cargarEnemigoTipo (tiposEnemigo nd)
  let mapaAcciones = Map.fromList (("jugador", Map.fromList accJugador) : accEnemigos)
  return (Sprites mapaAcciones fsPlat fsFondo fsMeta)

-- Obtiene los fotogramas de una entidad y acción, o [] si no existen.
buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave accion sp =
  Map.findWithDefault [] accion (Map.findWithDefault Map.empty clave (acciones sp))

-- Selecciona cíclicamente el fotograma correspondiente a la fase de animación.
elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ []      = blank
elegirFrame fase fs = fs !! (floor fase `mod` length fs)