module Render
  ( dibujarObjeto, dibujarHUD
  , mensajeEstado, dibujarMundo
  ) where

import qualified Data.Map as Map
import Graphics.Gloss

import Jugador (Jugador, elegirAccion, faseAnim, mirandoDcha, posJugador, puntuacion, vidas)
import Mundo (Mundo(..), camaraX)
import Nivel (DatosEnemigo(..), NivelData(..))
import Objeto (Enemigo(..), Meta(..), Objeto(..), Plataforma(..), enemigosVivos)
import Sprites (Sprites(..), buscarFrames, elegirFrame)
import Tipos (Accion(..), EstadoJuego(..))

-- Dibuja un rectángulo sólido de respaldo con el tamaño y posición de la caja de colisión.
dibujarObjeto :: Objeto a => Color -> a -> Picture
dibujarObjeto col objeto =
  translate (x + ancho / 2) (y + alto / 2)
    (color col (rectangleSolid ancho alto))
  where
    (x, y, ancho, alto) = boundingBox objeto

-- Dibuja las capas de fondo del nivel repitiéndolas horizontalmente alrededor de la cámara.
dibujarFondos :: Float -> NivelData -> Sprites -> Picture
dibujarFondos cx nd sp =
  let fs = fondo sp
      seleccionados =
        if null (fondos nd)
          then fs
          else [fs !! (i - 1) | i <- fondos nd, i >= 1, i <= length fs]
      capas = if null seleccionados then fs else seleccionados
      kMin = floor ((cx - 1000) / 1000) :: Int
      kMax = ceiling ((cx + 1000) / 1000) :: Int
      repetir pic =
        Pictures
          [ translate (fromIntegral k * 1000) 0 pic
          | k <- [kMin .. kMax]
          ]
  in Pictures (map repetir capas)

-- Dibuja una plataforma con su sprite centrado en su caja de colisión (o rectángulo si no hay sprite).
dibujarPlataforma :: Float -> Sprites -> Plataforma -> Picture
dibujarPlataforma t sp p@(Plataforma (x, y, w, h)) =
  case plataforma sp of
    [] -> dibujarObjeto (greyN 0.4) p
    fs -> translate (x + w / 2) (y + h / 2) (elegirFrame t fs)

-- Dibuja la meta animada en su posición del mundo.
dibujarMeta :: Float -> Sprites -> Meta -> Picture
dibujarMeta t sp m@(Meta (x, y)) =
  case meta sp of
    [] -> dibujarObjeto green m
    fs -> translate (x + 35) (y + 40) (elegirFrame (t * 6) fs)

-- Dibuja un enemigo vivo orientado según su velocidad horizontal.
dibujarEnemigo :: Float -> NivelData -> Sprites -> Enemigo -> Picture
dibujarEnemigo t nd sp e =
  let clave = maybe (idEnemigo e) tipoSprite (Map.lookup (idEnemigo e) (enemigosData nd))
      frames = buscarFrames clave Caminar sp
      (ex, ey) = posEnemigo e
      dir = if fst (velEnemigo e) < 0 then -1 else 1
  in case frames of
       [] -> dibujarObjeto red e
       fs -> translate ex ey (scale dir 1 (elegirFrame (t * 8) fs))

-- Dibuja al jugador con el fotograma de su acción actual y su orientación horizontal.
dibujarJugador :: Sprites -> Jugador -> Picture
dibujarJugador sp j =
  let frames = buscarFrames "jugador" (elegirAccion j) sp
      (px, py) = posJugador j
      dir = if mirandoDcha j then 1 else -1
  in case frames of
       [] -> dibujarObjeto blue j
       fs -> translate px py (scale dir 1 (elegirFrame (faseAnim j) fs))

-- Dibuja el marcador fijo superior con el nivel, las vidas y la puntuación.
dibujarHUD :: Int -> Jugador -> Picture
dibujarHUD niv j =
  translate (-380) 265
    (scale 0.15 0.15
      (color black
        (text ("Nivel: " ++ show niv
            ++ "   Vidas: " ++ show (vidas j)
            ++ "   Puntos: " ++ show (puntuacion j)))))

-- Devuelve el texto a mostrar en el centro según el estado de la partida.
mensajeEstado :: EstadoJuego -> Maybe String
mensajeEstado Jugando         = Nothing
mensajeEstado PierdeVida      = Just "PIERDE VIDA"
mensajeEstado GameOver        = Just "GAME OVER"
mensajeEstado NivelCompletado = Just "NIVEL COMPLETADO"

-- Renderiza la escena completa desplazada por la cámara, el HUD fijo y el mensaje de estado.
dibujarMundo :: Mundo -> Picture
dibujarMundo m =
  Pictures
    [ translate (-cx) 0 escena
    , dibujarHUD (nivelNum m) (jugadorM m)
    , mensaje
    ]
  where
    cx = camaraX m
    t  = tiempoM m
    nd = nivelM m
    sp = spritesM m
    vivos = Map.elems (enemigosVivos (enemigosM m))

    escena =
      Pictures
        ( [dibujarFondos cx nd sp]
        ++ map (dibujarPlataforma t sp) (plataformasM m)
        ++ map (dibujarMeta t sp) (metasM m)
        ++ map (dibujarEnemigo t nd sp) vivos
        ++ [dibujarJugador sp (jugadorM m)]
        )

    mensaje =
      case mensajeEstado (estadoM m) of
        Nothing  -> Blank
        Just msg ->
          translate (-230) 0
            (scale 0.3 0.3
              (color black (text msg)))