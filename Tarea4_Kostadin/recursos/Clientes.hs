{-# LANGUAGE ViewPatterns #-}

module Clientes
  ( vistaCola, longitud, concatena
  ) where

import qualified Cola as C

-- Descompone una cola en su primer elemento y el resto, o Nothing si está vacía.
vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola c
  | C.esVacia c = Nothing
  | otherwise   = Just (C.primero c, C.resto c)

-- Calcula el número de elementos almacenados en una cola.
longitud :: C.Cola a -> Int
longitud (vistaCola -> Nothing)      = 0
longitud (vistaCola -> Just (_, xs)) = 1 + longitud xs

-- Concatena dos colas conservando el orden de los elementos de ambas.
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 (vistaCola -> Nothing)      = c1
concatena c1 (vistaCola -> Just (x, xs)) = concatena (C.inserta x c1) xs