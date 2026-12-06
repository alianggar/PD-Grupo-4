module Mundo
  ( Mundo(..)
  , posInicial, camaraX
  , construirMundo, actualizarMundo
  , guardarHistorial, deshacer, manejarEvento
  ) where

import qualified Data.Map as Map
import Graphics.Gloss.Interface.IO.Game
  ( Event(..), Key(..), KeyState(..), SpecialKey(..) )
import qualified Pila as P

import Jugador
  ( Jugador, agachar, aplicarGravedad, correr, crearJugador, levantar
  , moverYResolver, pararX, posJugador, reaparecer, resolverCaida
  , resolverColisionEnemigos, saltar, tocaMeta, vidas
  )
import Nivel (NivelData(..), enemigosDesdeMatriz, gridAPlataformas, metasDesdeMatriz)
import Objeto (Enemigo, Meta, Plataforma, animar)
import Sprites (Sprites)
import Tipos (EstadoJuego(..), Vector2D)

-- Estado completo de una partida en curso.
data Mundo = Mundo
  { jugadorM     :: Jugador
  , enemigosM    :: Map.Map Int Enemigo
  , plataformasM :: [Plataforma]
  , metasM       :: [Meta]
  , tiempoM      :: Float
  , estadoM      :: EstadoJuego
  , esperaM      :: Maybe Float
  , nivelNum     :: Int
  , nivelM       :: NivelData
  , spritesM     :: Sprites
  , historialM   :: P.Pila Vector2D
  , registradaM  :: Bool
  } deriving (Eq, Show)

-- Posición inicial por defecto del jugador en cada nivel.
posInicial :: Vector2D
posInicial = (90, 200)

-- Devuelve la coordenada horizontal de la cámara centrada en el jugador.
camaraX :: Mundo -> Float
camaraX m = fst (posJugador (jugadorM m))

-- Construye el estado inicial del mundo para un nivel con vidas, puntos y sprites dados.
construirMundo :: Int -> NivelData -> Int -> Int -> Sprites -> Mundo
construirMundo n nd v p ss =
  let mat = matrizNivel nd
  in Mundo
       { jugadorM     = crearJugador posInicial v p
       , enemigosM    = enemigosDesdeMatriz (enemigosData nd) mat
       , plataformasM = gridAPlataformas mat
       , metasM       = metasDesdeMatriz (metaOffset nd) mat
       , tiempoM      = 0
       , estadoM      = Jugando
       , esperaM      = Nothing
       , nivelNum     = n
       , nivelM       = nd
       , spritesM     = ss
       , historialM   = P.vacia
       , registradaM  = False
       }

-- Avanza la simulación del mundo dt segundos según su estado actual.
actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m =
  let tActual = tiempoM m
      tNuevo  = tActual + dt
  in case estadoM m of
       Jugando ->
         let j1 = moverYResolver dt (aplicarGravedad dt (jugadorM m)) (plataformasM m)
             es1 = Map.map (animar dt) (enemigosM m)
             (j2, es2, danoEnemigo) = resolverColisionEnemigos tActual j1 es1
             (j3, danoCaida) = if danoEnemigo
                               then (j2, False)
                               else resolverCaida j2
             huboDano = danoEnemigo || danoCaida
             (nuevoEstado, nuevaEspera)
               | vidas j3 <= 0          = (GameOver, Nothing)
               | huboDano               = (PierdeVida, Just tActual)
               | tocaMeta j3 (metasM m) = (NivelCompletado, Nothing)
               | otherwise              = (Jugando, Nothing)
         in m { jugadorM  = j3
              , enemigosM = es2
              , tiempoM   = tNuevo
              , estadoM   = nuevoEstado
              , esperaM   = nuevaEspera
              }

       PierdeVida ->
         case esperaM m of
           Just t0 | tActual - t0 >= 3 ->
             m { jugadorM = reaparecer posInicial (jugadorM m)
               , tiempoM  = tNuevo
               , estadoM  = Jugando
               , esperaM  = Nothing
               }
           _ -> m { tiempoM = tNuevo }

       GameOver ->
         m { tiempoM = tNuevo }

       NivelCompletado ->
         m { tiempoM = tNuevo }

-- Actualiza el mundo ante eventos de teclado durante el estado Jugando.
manejarEvento :: Event -> Mundo -> Mundo
manejarEvento ev m
  | estadoM m /= Jugando = m
  | otherwise = case ev of
      EventKey (SpecialKey KeyRight) Down _ _ ->
        let mGuardado = m { historialM = P.apila (posJugador (jugadorM m)) (historialM m) }
        in mGuardado { jugadorM = correr 100 (jugadorM mGuardado) }
      EventKey (SpecialKey KeyLeft) Down _ _ ->
        let mGuardado = m { historialM = P.apila (posJugador (jugadorM m)) (historialM m) }
        in mGuardado { jugadorM = correr (-100) (jugadorM mGuardado) }
      EventKey (SpecialKey KeyRight) Up _ _ ->
        m { jugadorM = pararX (jugadorM m) }
      EventKey (SpecialKey KeyLeft) Up _ _ ->
        m { jugadorM = pararX (jugadorM m) }
      EventKey (SpecialKey KeyUp) Down _ _ ->
        m { jugadorM = saltar (plataformasM m) (jugadorM m) }
      EventKey (SpecialKey KeyDown) Down _ _ ->
        m { jugadorM = agachar (plataformasM m) (jugadorM m) }
      EventKey (SpecialKey KeyDown) Up _ _ ->
        m { jugadorM = levantar (jugadorM m) }
      EventKey (Char c) Down _ _ | c == 'u' || c == 'U' ->
        if P.esVacia (historialM m)
          then m
          else m { jugadorM   = reaparecer (P.cima (historialM m)) (jugadorM m)
                 , historialM = P.desapila (historialM m)
                 }
      _ -> m

-- Apila la posición actual del jugador en el historial del mundo.
guardarHistorial :: Mundo -> Mundo
guardarHistorial m =
  let posActual = posJugador (jugadorM m)
  in m { historialM = P.apila posActual (historialM m) }

-- Restaura al jugador en reposo a la última posición guardada en el historial y la desapila.
deshacer :: Mundo -> Mundo
deshacer m
  | P.esVacia h = m
  | otherwise   = m { jugadorM   = reaparecer (P.cima h) (jugadorM m)
                    , historialM = P.desapila h
                    }
  where
    h = historialM m