module Objeto
  ( Objeto(..)
  , Plataforma(..), Meta(..), Enemigo(..)
  , solapan, colisionaCon, colisionaConAlguno
  , LadoColision(..), ladoColision
  , vivo, enemigosVivos
  ) where

import Tipos
import qualified Data.Map as M

-- Enemigo con identificador, posición, velocidad, dimensiones y tipo de comportamiento.
-- ampliar tipos para tarea 4
data Enemigo = Enemigo
    { idEnemigo :: String
    , posEnemigo :: Vector2D
    , velEnemigo :: Vector2D
    , dimEnemigo :: Vector2D
    , hitOffset :: BoundingBox
    , patronMov :: [Vector2D]
    , periodoMov :: Int
    , contador :: Int
    , indicePatron :: Int
    , tiempoMuerte :: Maybe Float
    , puedeMorir :: Bool
    } deriving (Eq, Show)

data LadoColision
    = Arriba | Abajo | Izquierda | Derecha
    deriving (Eq, Show)

-- Clase de los objetos con presencia en el mundo: posición, caja de colisión y animación.
class Objeto a where
    posicion    :: a -> Vector2D
    boundingBox :: a -> BoundingBox
    animar      :: Float -> a -> a
    animar _ = id

-- Plataforma sólida definida por su propia caja de colisión.
data Plataforma = Plataforma BoundingBox
    deriving (Eq, Show)

-- Meta del nivel situada en una posición.
data Meta = Meta { posMeta :: Vector2D }
    deriving (Eq, Show)

instance Objeto Plataforma where
    posicion (Plataforma (x, y, _, _)) = (x, y)
    boundingBox (Plataforma bb) = bb

instance Objeto Meta where
    posicion m = posMeta m
    boundingBox (Meta (x, y)) = (x, y, 70, 80)

-- modificacion instancia para tarea 4 
instance Objeto Enemigo where
    posicion e = posEnemigo e

    boundingBox e =
        let (x,y) = posEnemigo e
            (w,h) = dimEnemigo e
            (ox,oy,ow,oh) = hitOffset e
        in (x - w/2 + w*ox,
            y - h/2 + h*oy,
            w*ow,
            h*oh)

    animar dt e
        | null (patronMov e) = e

        | contador e >= periodoMov e =
            e { indicePatron = nuevoIndice
              , contador = 0
              , velEnemigo = nuevaVel
              , posEnemigo = avanzar nuevaVel
              }

        | otherwise =
            e { contador = contador e + 1
              , posEnemigo = avanzar (velEnemigo e)
              }
        where
            nuevoIndice =
                (indicePatron e + 1)
                `mod` length (patronMov e)

            nuevaVel = patronMov e !! nuevoIndice

            avanzar v =
                sumaVectores (posEnemigo e)
                    (escalarVector dt v)

-- Indica si dos cajas de colisión se solapan.
solapan :: BoundingBox -> BoundingBox -> Bool
solapan (x1, y1, l1, a1) (x2, y2, l2, a2) =
    (x1 < x2 + l2) && (x2 < x1 + l1) && (y1 < y2 + a2) && (y2 < y1 + a1)

-- Indica si las cajas de colisión de dos objetos se solapan.
colisionaCon :: (Objeto a, Objeto b) => a -> b -> Bool
colisionaCon a b = solapan (boundingBox a) (boundingBox b)

-- Indica si un objeto colisiona con al menos uno de una lista de objetos.
colisionaConAlguno :: (Objeto a, Objeto b) => a -> [b] -> Bool
colisionaConAlguno a xs = any (colisionaCon a) xs

-- Comprueba si un enemigo sigue vivo.
vivo :: Enemigo -> Bool
vivo e =
    not (puedeMorir e) ||
    tiempoMuerte e == Nothing

-- Obtiene únicamente los enemigos vivos.
enemigosVivos :: M.Map Int Enemigo -> M.Map Int Enemigo
enemigosVivos = M.filter vivo

-- Determina el lado de la segunda caja que recibe el impacto.
ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (xa,ya,wa,ha) (xb,yb,wb,hb)
    | minimo == abajo = Abajo
    | minimo == arriba = Arriba
    | minimo == izquierda = Izquierda
    | otherwise = Derecha
    where
        abajo = ya + ha - yb
        arriba = yb + hb - ya
        izquierda = xa + wa - xb
        derecha = xb + wb - xa

        minimo = minimum
            [abajo, arriba, izquierda, derecha]