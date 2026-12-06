module Matriz
  ( Pos
  , Matriz
  , posicionMundo
  ) where

import Data.Array (Array)
import Tipos (Celda, Vector2, altoBaldosa, anchoBaldosa, yBaseNivel)

type Pos    = (Int, Int)
type Matriz = Array Pos Celda

-- Calcula la esquina inferior izquierda en coordenadas del mundo de la celda (i, j).
posicionMundo :: Matriz -> Pos -> Vector2
posicionMundo m (i, j) =
  let (filas, _) = dimensiones m
      x = fromIntegral j * anchoBaldosa
      y = fromIntegral (filas - 1 - i) * altoBaldosa + yBaseNivel
  in (x, y)