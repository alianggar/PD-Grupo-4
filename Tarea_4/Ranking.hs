module Ranking
  ( mejorPorJugador
  , ranking
  ) where

import Data.List (foldl', sortBy)
import qualified Data.Map as M
import Partida (Entrada(..))

-- Calcula la puntuación máxima obtenida por cada jugador a partir de una lista de entradas.
mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldl' insertarMejor M.empty
  where
    insertarMejor acc e = M.insertWith max (nombreJugador e) (puntos e) acc

-- Devuelve las n mejores entradas ordenadas por mayor puntuación y por nombre en caso de empate.
ranking :: Int -> M.Map String Int -> [Entrada]
ranking n = map (uncurry Entrada) . take n . sortBy compara . M.toList
  where
    compara (n1, p1) (n2, p2) = case compare p2 p1 of
      EQ   -> compare n1 n2
      otro -> otro