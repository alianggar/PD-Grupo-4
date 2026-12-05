module Dic
  ( Dic
  , vacio
  , inserta
  , busca
  , borra
  , esVacio
  , claves
  , aLista
  , deLista
  ) where

import Data.List (foldl', intercalate)

-- Tipo abstracto de datos diccionario implementado como árbol binario de búsqueda.
data Dic k v = H | N (Dic k v) k v (Dic k v)

instance (Eq k, Eq v) => Eq (Dic k v) where
  d1 == d2 = aLista d1 == aLista d2

instance (Show k, Show v) => Show (Dic k v) where
  show d = "{" ++ intercalate ", " (map muestraPar (aLista d)) ++ "}"
    where
      muestraPar (k, v) = show k ++ ":" ++ show v

instance Functor (Dic k) where
  fmap _ H           = H
  fmap f (N i k v d) = N (fmap f i) k (f v) (fmap f d)

-- Devuelve un diccionario vacío.
vacio :: Dic k v
vacio = H

-- Comprueba si un diccionario está vacío.
esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False

-- Inserta un par clave-valor en el diccionario, sustituyendo el valor si la clave ya existía.
inserta :: Ord k => k -> v -> Dic k v -> Dic k v
inserta k v H = N H k v H
inserta k v (N i kr vr d) = case compare k kr of
  LT -> N (inserta k v i) kr vr d
  EQ -> N i kr v d
  GT -> N i kr vr (inserta k v d)

-- Busca el valor asociado a una clave en el diccionario.
busca :: Ord k => k -> Dic k v -> Maybe v
busca _ H = Nothing
busca k (N i kr vr d) = case compare k kr of
  LT -> busca k i
  EQ -> Just vr
  GT -> busca k d

-- Elimina una clave y su valor asociado del diccionario si está presente.
borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H
borra k (N i kr vr d) = case compare k kr of
  LT -> N (borra k i) kr vr d
  EQ -> une i d
  GT -> N i kr vr (borra k d)

-- Devuelve el par clave-valor con la clave mínima de un diccionario.
minimo :: Dic k v -> Maybe (k, v)
minimo H           = Nothing
minimo (N H k v _) = Just (k, v)
minimo (N i _ _ _) = minimo i

-- Elimina el nodo con la clave mínima de un diccionario.
borraMin :: Dic k v -> Dic k v
borraMin H           = H
borraMin (N H _ _ d) = d
borraMin (N i k v d) = N (borraMin i) k v d

-- Une dos subárboles manteniendo el invariante de orden del árbol de búsqueda.
une :: Dic k v -> Dic k v -> Dic k v
une H d = d
une i H = i
une i d = case minimo d of
  Nothing       -> i
  Just (km, vm) -> N i km vm (borraMin d)

-- Devuelve la lista de todas las claves del diccionario en orden creciente.
claves :: Dic k v -> [k]
claves = map fst . aLista

-- Devuelve la lista de pares clave-valor del diccionario en orden creciente de clave.
aLista :: Dic k v -> [(k, v)]
aLista H           = []
aLista (N i k v d) = aLista i ++ [(k, v)] ++ aLista d

-- Construye un diccionario a partir de una lista de pares, prevaleciendo el último en claves repetidas.
deLista :: Ord k => [(k, v)] -> Dic k v
deLista = foldl' (\acc (k, v) -> inserta k v acc) vacio