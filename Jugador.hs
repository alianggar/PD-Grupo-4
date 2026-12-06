module Jugador
  ( Jugador
  , posJugador, velJugador, vidas, puntuacion, faseAnim, mirandoDcha, agachado
  , gravedad
  , crearJugador, reaparecer, mover
  , perderVida, sumarPuntos, conVelocidad
  , elegirAccion, dimensionesJugador
  , aplicarGravedad, estaEnSuelo, moverYResolver
  , resolverCaida, tocaMeta
  , correr, pararX, saltar, agachar, levantar
  , resolverColisionEnemigos
  ) where

import Data.List (find)
import qualified Data.Map as M
import Tipos
import Objeto

-- Jugador con posición (centro), velocidad, estado de vida y animación (constructor oculto).
data Jugador = Jugador
  { posJugador  :: Vector2D
  , velJugador  :: Vector2D
  , vidas       :: Int
  , puntuacion  :: Int
  , faseAnim    :: Float
  , mirandoDcha :: Bool
  , agachado    :: Bool
  } deriving (Eq, Show)

instance Objeto Jugador where
  posicion = posJugador
  boundingBox j =
    let (x, y) = posJugador j
        (w, h) = dimensionesJugador (elegirAccion j)
    in (x - w / 2, y - h / 2, w, h)
  animar _ j = j

-- Aceleración vertical de la gravedad en unidades por segundo al cuadrado.
gravedad :: Float
gravedad = -400

-- Crea un jugador en la posición dada con las vidas y puntos indicados, en reposo y mirando a la derecha.
crearJugador :: Vector2D -> Int -> Int -> Jugador
crearJugador posInicial v pts = Jugador
  { posJugador  = posInicial
  , velJugador  = (0, 0)
  , vidas       = v
  , puntuacion  = pts
  , faseAnim    = 0
  , mirandoDcha = True
  , agachado    = False
  }

-- Coloca al jugador en una nueva posición con velocidad nula.
reaparecer :: Vector2D -> Jugador -> Jugador
reaparecer nuevaPos j = j { posJugador = nuevaPos, velJugador = (0, 0) }

-- Desplaza la posición del jugador según los incrementos horizontal y vertical dados.
mover :: Float -> Float -> Jugador -> Jugador
mover dx dy j = j { posJugador = sumaVectores (posJugador j) (dx, dy) }

-- Resta una vida al jugador sin bajar nunca de 0.
perderVida :: Jugador -> Jugador
perderVida j = j { vidas = max 0 (vidas j - 1) }

-- Suma la cantidad indicada a la puntuación del jugador.
sumarPuntos :: Int -> Jugador -> Jugador
sumarPuntos n j = j { puntuacion = puntuacion j + n }

-- Establece la velocidad del jugador.
conVelocidad :: Vector2D -> Jugador -> Jugador
conVelocidad nuevaVelocidad j = j { velJugador = nuevaVelocidad }

-- Determina la acción actual del jugador según su velocidad y estado de agachado.
elegirAccion :: Jugador -> Accion
elegirAccion j
  | vy > 1     = SaltarSubiendo
  | vy < 0     = SaltarCayendo
  | agachado j = Agachar
  | vx == 0    = Parado
  | otherwise  = Caminar
  where
    (vx, vy) = velJugador j

-- Aplica el efecto de la gravedad a la velocidad vertical del jugador durante dt segundos.
aplicarGravedad :: Float -> Jugador -> Jugador
aplicarGravedad dt j =
  let (vx, vy) = velJugador j
  in j { velJugador = (vx, vy + gravedad * dt) }

-- Comprueba si hay alguna plataforma justo debajo de los pies del jugador.
estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo ps j =
  let (x, y, ancho, _) = boundingBox j
      franjaPies       = (x, y - 2, ancho, 2)
  in any (\(Plataforma caja) -> solapan franjaPies caja) ps

-- Desplaza al jugador en X e Y resolviendo colisiones con plataformas y actualiza su animación.
moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps = actualizarAnimacion vxInicial jY
  where
    vxInicial = fst (velJugador j)
    jX        = resolverEjeX dt ps j
    jY        = resolverEjeY dt ps jX

-- Avanza al jugador en el eje horizontal y resuelve el choque con la primera plataforma que solape.
resolverEjeX :: Float -> [Plataforma] -> Jugador -> Jugador
resolverEjeX dt ps j =
  let (x, y)           = posJugador j
      (vx, vy)         = velJugador j
      (_, _, ancho, _) = boundingBox j
      jMovido          = j { posJugador = (x + vx * dt, y) }
  in case find (colisionaCon jMovido) ps of
       Nothing -> jMovido
       Just (Plataforma (xPlat, _, anchoPlat, _))
         | vx > 0    -> jMovido { posJugador = (xPlat - ancho / 2, y), velJugador = (0, vy) }
         | vx < 0    -> jMovido { posJugador = (xPlat + anchoPlat + ancho / 2, y), velJugador = (0, vy) }
         | otherwise -> jMovido

-- Avanza al jugador en el eje vertical y resuelve el choque con la primera plataforma que solape.
resolverEjeY :: Float -> [Plataforma] -> Jugador -> Jugador
resolverEjeY dt ps j =
  let (x, y)          = posJugador j
      (vx, vy)        = velJugador j
      (_, _, _, alto) = boundingBox j
      jMovido         = j { posJugador = (x, y + vy * dt) }
  in case find (colisionaCon jMovido) ps of
       Nothing -> jMovido
       Just (Plataforma (_, yPlat, _, altoPlat))
         | vy <= 0   -> jMovido { posJugador = (x, yPlat + altoPlat + alto / 2), velJugador = (vx, 0) }
         | otherwise -> jMovido { posJugador = (x, yPlat - alto / 2), velJugador = (vx, 0) }

-- Actualiza la fase de animación y la orientación horizontal del jugador tras moverse.
actualizarAnimacion :: Float -> Jugador -> Jugador
actualizarAnimacion vxInicial j =
  let faseActual = faseAnim j
      nuevaFase  = case elegirAccion j of
        SaltarSubiendo | faseActual < 2 -> faseActual + 0.1
        SaltarCayendo  | faseActual < 5 -> faseActual + 0.1
        Caminar                         -> faseActual + 0.2
        _                               -> faseActual
      nuevaDir   = if vxInicial > 0
                     then True
                     else if vxInicial < 0
                            then False
                            else mirandoDcha j
  in j { faseAnim = nuevaFase, mirandoDcha = nuevaDir }

-- Comprueba si el jugador ha caído al vacío (y < -1000) y le resta una vida en ese caso.
resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
  | snd (posJugador j) < -1000 = (perderVida j, True)
  | otherwise                  = (j, False)

-- Comprueba si el jugador está tocando alguna de las metas del nivel.
tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta j = any (colisionaCon j)

-- Establece la velocidad horizontal del jugador y lo incorpora si estaba agachado.
correr :: Float -> Jugador -> Jugador
correr vx j =
  let (_, vy) = velJugador j
  in j { velJugador = (vx, vy), agachado = False }

-- Detiene el movimiento horizontal del jugador.
pararX :: Jugador -> Jugador
pararX j =
  let (_, vy) = velJugador j
  in j { velJugador = (0, vy) }

-- Hace saltar al jugador si está apoyado en el suelo.
saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
  | estaEnSuelo ps j =
      let (vx, _) = velJugador j
      in j { velJugador = (vx, 300), faseAnim = 0, agachado = False }
  | otherwise = j

-- Agacha al jugador deteniendo su movimiento si está apoyado en el suelo.
agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
  | estaEnSuelo ps j = j { velJugador = (0, 0), agachado = True }
  | otherwise        = j

-- Incorpora al jugador tras estar agachado y reinicia su fase de animación.
levantar :: Jugador -> Jugador
levantar j = j { agachado = False, faseAnim = 0 }

-- Resuelve el contacto del jugador con un enemigo vivo.
resolverColisionEnemigos:: Float-> Jugador-> M.Map Int Enemigo -> (Jugador, M.Map Int Enemigo, Bool)
resolverColisionEnemigos t j es =
    case colisiones of
        [] -> (j, es, False)

        (clave,e):_
            | ladoColision (boundingBox j)
                           (boundingBox e) == Arriba
              && puedeMorir e ->
                ( jugadorRebota
                , M.adjust matar clave es
                , False
                )

            | otherwise ->
                ( jugadorDanado
                , es
                , True
                )
            where
                (vx,_) = velJugador j

                jugadorRebota =
                    sumarPuntos 100
                        (conVelocidad (vx,200) j)

                dx = fst (posJugador j)
                     - fst (posEnemigo e)

                jugadorDanado =
                    conVelocidad
                        (signum dx * 150,100)
                        (perderVida j)
    where
        colisiones =
            [(clave,e) |
                (clave,e) <- M.toAscList (enemigosVivos es),
                colisionaCon j e]

        matar e = e { tiempoMuerte = Just t }