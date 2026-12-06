module Tipos
  ( Vector2D, BoundingBox
  , Grid, Celda(..), TipoEnemigo(..), EstadoJuego(..), Accion(..)
  , anchoBaldosa, altoBaldosa, yBaseNivel
  , escalarVector, sumaVectores, dimensionesJugador
  , parsearCelda, parsearGrid, celdaAChar
  , esSolido, esMeta, esEnemigo
  ) where

data Accion = Caminar | SaltarSubiendo | SaltarCayendo | Agachar | Parado
  deriving (Eq, Ord, Show)

-- Caja de colisión como (x, y, ancho, alto).
type BoundingBox = (Float, Float, Float, Float)

-- Vector o punto del plano como (x, y).
type Vector2D = (Float, Float)

-- Tipos de celda que puede haber en un mapa.
data Celda = Solido | Vacio | META | InicioEnemigo String
  deriving (Eq, Show)

-- Mapa del nivel como lista de filas de celdas.
type Grid = [[Celda]]

-- Tipos de enemigo según su comportamiento.
data TipoEnemigo = Patrulla | Perseguidor
  deriving (Eq, Show)

-- Estados posibles de la partida.
data EstadoJuego
  = Jugando
  | PierdeVida
  | GameOver
  | NivelCompletado
  deriving (Eq, Show)

-- Ancho en unidades del mundo de cada baldosa del nivel.
anchoBaldosa :: Float
anchoBaldosa = 140

-- Alto en unidades del mundo de cada baldosa del nivel.
altoBaldosa :: Float
altoBaldosa = 40

-- Coordenada vertical del borde inferior de la última fila del mapa.
yBaseNivel :: Float
yBaseNivel = -225

-- Multiplica un vector por un escalar.
escalarVector :: Float -> Vector2D -> Vector2D
escalarVector z (x1, y1) = (x1 * z, y1 * z)

-- Suma dos vectores componente a componente.
sumaVectores :: Vector2D -> Vector2D -> Vector2D
sumaVectores (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

-- Convierte un carácter del mapa en su celda correspondiente.
parsearCelda :: Char -> Celda
parsearCelda '#' = Solido
parsearCelda '.' = Vacio
parsearCelda 'M' = META
parsearCelda c   = InicioEnemigo [c]

-- Convierte las líneas de texto de un mapa en una rejilla de celdas.
parsearGrid :: [String] -> Grid
parsearGrid filas = map (map parsearCelda) filas

-- Convierte una celda en su carácter de mapa (inversa de parsearCelda).
celdaAChar :: Celda -> Char
celdaAChar Solido                = '#'
celdaAChar Vacio                 = '.'
celdaAChar META                  = 'M'
celdaAChar (InicioEnemigo (c:_)) = c
celdaAChar (InicioEnemigo [])    = '.'

-- Indica si la celda es un bloque sólido.
esSolido :: Celda -> Bool
esSolido Solido = True
esSolido _      = False

-- Indica si la celda es la meta.
esMeta :: Celda -> Bool
esMeta META = True
esMeta _    = False

-- Indica si la celda contiene el inicio de un enemigo.
esEnemigo :: Celda -> Bool
esEnemigo (InicioEnemigo _) = True
esEnemigo _                 = False

-- Devuelve el ancho y alto de la caja de colisión del jugador según su acción.
dimensionesJugador :: Accion -> Vector2D
dimensionesJugador Caminar        = (60, 90)
dimensionesJugador Parado         = (60, 90)
dimensionesJugador SaltarSubiendo = (40, 90)
dimensionesJugador SaltarCayendo  = (40, 90)
dimensionesJugador Agachar        = (40, 90)