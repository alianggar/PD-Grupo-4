module Matriz
  ( Pos, Matriz
  , gridAMatriz, matrizAGrid, dimensiones, celdaEn
  , vecinos, posicionesDe, conteoPorFila
  , distancias, metaAlcanzable, posicionMundo
  ) where

import Data.Array (Array, (!), accumArray, assocs, bounds, inRange, listArray)
import Tipos (Celda(..), Grid, Vector2D, altoBaldosa, anchoBaldosa, esMeta, esSolido, yBaseNivel)
import qualified Data.Map as M
import qualified Cola as C

type Pos    = (Int, Int)
type Matriz = Array Pos Celda


-- Convierte una rejilla en una matriz rectangular.
gridAMatriz :: Grid -> Matriz
gridAMatriz g =
    listArray ((0,0), (f-1,c-1))
        (concatMap completar g)
    where
        f = length g
        c = maximum (0 : map length g)
        completar fila =
            fila ++ replicate (c - length fila) Vacio

-- Convierte una matriz en una rejilla.
matrizAGrid :: Matriz -> Grid
matrizAGrid m =
    [[m ! (i,j) | j <- [j0..j1]]
                | i <- [i0..i1]]
    where
        ((i0,j0),(i1,j1)) = bounds m

-- Devuelve el número de filas y columnas.
dimensiones :: Matriz -> (Int, Int)
dimensiones m =
    (max 0 (i1-i0+1), max 0 (j1-j0+1))
    where
        ((i0,j0),(i1,j1)) = bounds m

-- Consulta una celda de forma segura.
celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m p
    | inRange (bounds m) p = Just (m ! p)
    | otherwise = Nothing

-- Obtiene los vecinos existentes y no sólidos.
vecinos :: Matriz -> Pos -> [Pos]
vecinos m (i,j) =
    [p | p <- candidatos,
         Just c <- [celdaEn m p],
         not (esSolido c)]
    where
        candidatos =
            [(i-1,j), (i+1,j), (i,j-1), (i,j+1)]

-- Obtiene las posiciones que cumplen una condición.
posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe condicion m =
    [p | (p,c) <- assocs m, condicion c]

-- Cuenta las celdas sólidas de cada fila.
conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m =
    accumArray (+) 0 (i0,i1)
        [(i,1) | ((i,_),c) <- assocs m,
                 esSolido c]
    where
        ((i0,_),(i1,_)) = bounds m

-- Calcula las distancias mínimas desde el origen.
distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m origen =
    case celdaEn m origen of
        Just c | not (esSolido c) ->
            bfs m
                (C.inserta (origen,0) C.vacia)
                (M.singleton origen 0)
        _ -> M.empty

-- Recorre la matriz en anchura mediante una cola.
bfs :: Matriz -> C.Cola (Pos, Int)
    -> M.Map Pos Int -> M.Map Pos Int
bfs m cola visitados
    | C.esVacia cola = visitados
    | otherwise = bfs m nuevaCola nuevosVisitados
    where
        (p,d) = C.primero cola
        nuevos = filter
            (`M.notMember` visitados)
            (vecinos m p)

        nuevaCola = foldl
            (\c v -> C.inserta (v,d+1) c)
            (C.resto cola) nuevos

        nuevosVisitados = foldl
            (\dic v -> M.insert v (d+1) dic)
            visitados nuevos

-- Comprueba si se puede alcanzar alguna meta.
metaAlcanzable :: Matriz -> Pos -> Bool
metaAlcanzable m origen =
    any (`M.member` alcanzables)
        (posicionesDe esMeta m)
    where
        alcanzables = distancias m origen

-- Calcula la esquina inferior izquierda en coordenadas del mundo de la celda (i, j).
posicionMundo :: Matriz -> Pos -> Vector2D
posicionMundo m (i, j) =
  let (filas, _) = dimensiones m
      x = fromIntegral j * anchoBaldosa
      y = fromIntegral (filas - 1 - i) * altoBaldosa + yBaseNivel
  in (x, y)