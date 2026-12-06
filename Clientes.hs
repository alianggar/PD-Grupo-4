{-# LANGUAGE ViewPatterns #-}

module Clientes
  ( cimaSegura, elementos, vistaPila, invierte, evaluaRPN
  , vistaCola, longitud, concatena
  ) where

import qualified Cola as C
import qualified Pila as P
import Text.Read (readMaybe)

-- Devuelve la cima de una pila de forma segura.
cimaSegura :: P.Pila a -> Maybe a
cimaSegura p
    | P.esVacia p = Nothing
    | otherwise = Just (P.cima p)

-- Obtiene los elementos de la cima al fondo.
elementos :: P.Pila a -> [a]
elementos p
    | P.esVacia p = []
    | otherwise = P.cima p : elementos (P.desapila p)

-- Obtiene la cima y el resto de la pila.
vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila p
    | P.esVacia p = Nothing
    | otherwise = Just (P.cima p, P.desapila p)

-- Invierte el orden de los elementos de una pila.
invierte :: P.Pila a -> P.Pila a
invierte p = invertirAux p P.vacia

-- Invierte una pila utilizando un acumulador.
invertirAux :: P.Pila a -> P.Pila a -> P.Pila a
invertirAux (vistaPila -> Just (x, resto)) acum =
    invertirAux resto (P.apila x acum)
invertirAux _ acum = acum

-- Evalúa una expresión en notación polaca inversa.
evaluaRPN :: String -> Maybe Int
evaluaRPN expresion = evaluar (words expresion) P.vacia

-- Procesa los símbolos de la expresión.
evaluar :: [String] -> P.Pila Int -> Maybe Int
evaluar [] p =
    case vistaPila p of
        Just (x, resto)
            | P.esVacia resto -> Just x
        _ -> Nothing

evaluar (s:ss) p =
    case s of
        "+" -> operar (+) ss p
        "-" -> operar (-) ss p
        "*" -> operar (*) ss p
        _ -> case readMaybe s of
            Just n -> evaluar ss (P.apila n p)
            Nothing -> Nothing

-- Extrae dos operandos y aplica una operación.
operar :: (Int -> Int -> Int)
       -> [String] -> P.Pila Int -> Maybe Int
operar op ss p = do
    (b, p1) <- vistaPila p
    (a, p2) <- vistaPila p1
    evaluar ss (P.apila (op a b) p2)

-- Descompone una cola en su primer elemento y el resto, o Nothing si está vacía.
vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola c
  | C.esVacia c = Nothing
  | otherwise   = Just (C.primero c, C.resto c)

-- Calcula el número de elementos almacenados en una cola.
longitud :: C.Cola a -> Int
longitud (vistaCola -> Just (_, xs)) = 1 + longitud xs
longitud _                           = 0

-- Concatena dos colas conservando el orden de los elementos de ambas.
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 (vistaCola -> Just (x, xs)) = concatena (C.inserta x c1) xs
concatena c1 _                           = c1