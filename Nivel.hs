module Nivel
  ( ErrorNivel(..), NivelData(..), DatosEnemigo(..)
  , splitOn, buscarClave
  , parsearEnemigo, parsearFichero, validarNivel, parsearNivelCompleto
  , gridAPlataformas, metasDesdeMatriz, enemigosDesdeMatriz
  ) where

import Tipos
import Objeto
import qualified Data.List as L
import Text.Read (readMaybe)
import Matriz (Matriz, gridAMatriz, posicionMundo, posicionesDe)
import Data.Array (assocs)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)

-- Divide una cadena en trozos separados por el carácter dado.
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])  -> [a]
  (a, _:b) -> a : splitOn c b

-- Devuelve lo que sigue a la clave en la primera línea que empieza por ella.
buscarClave :: String -> [String] -> Maybe String
buscarClave _ [] = Nothing
buscarClave clave (x:xs) = case L.stripPrefix clave x of
  Just resto -> Just resto
  Nothing    -> buscarClave clave xs

-- Errores posibles al interpretar o validar un nivel.
data ErrorNivel
  = FormatoInvalido String
  | NivelSinMeta
  | NivelConVariasMetas Int
  | EnemigoDesconocido String
  | ErrorFichero String
  deriving (Eq, Show)

data DatosEnemigo = DatosEnemigo
  { idDatos      :: String
  , tipoSprite   :: String
  , periodoDatos :: Int
  , mortal       :: Bool
  , tamEnemigo   :: Vector2D
  , offsetCaja   :: BoundingBox
  , patronDatos  :: [Vector2D]
  } deriving (Eq, Show)

-- Datos de un nivel: nombre, fondos y mapa.
data NivelData = NivelData
  { nombreNivel  :: String
  , fondos       :: [Int]
  , matrizNivel  :: Matriz
  , metaOffset   :: Vector2D
  , enemigosData :: Map.Map String DatosEnemigo
  , tiposEnemigo :: [String]
  } deriving (Eq, Show)

-- Quita los espacios al principio y al final de una cadena.
trim :: String -> String
trim = f . f where f = reverse . dropWhile (`elem` " \t\r")

-- Convierte un Maybe en un Either con un FormatoInvalido y el mensaje dado.
auxEither :: String -> Maybe a -> Either ErrorNivel a
auxEither msg Nothing  = Left (FormatoInvalido msg)
auxEither _   (Just x) = Right x

-- Extrae la siguiente palabra separada por espacios junto con el resto de la cadena.
siguienteToken :: String -> Maybe (String, String)
siguienteToken s = case dropWhile (`elem` " \t\r") s of
  "" -> Nothing
  s' -> let (tok, resto) = break (`elem` " \t\r") s'
        in Just (tok, resto)

-- Extrae el siguiente bloque entre paréntesis (incluidos) junto con el resto de la cadena.
extraerParentesis :: String -> Maybe (String, String)
extraerParentesis s = case dropWhile (`elem` " \t\r") s of
  '(' : resto -> tomar 1 "(" resto
  _           -> Nothing
  where
    tomar :: Int -> String -> String -> Maybe (String, String)
    tomar 0 acc resto = Just (reverse acc, resto)
    tomar _ _ []      = Nothing
    tomar n acc (c:cs)
      | c == '('  = tomar (n + 1) (c:acc) cs
      | c == ')'  = tomar (n - 1) (c:acc) cs
      | otherwise = tomar n (c:acc) cs

-- Interpreta la definición textual de un enemigo de la cabecera del nivel.
parsearEnemigo :: String -> Maybe DatosEnemigo
parsearEnemigo linea = do
  (eid, r1)        <- siguienteToken linea
  (tipo, r2)       <- siguienteToken r1
  (periodoStr, r3) <- siguienteToken r2
  periodo          <- readMaybe periodoStr
  (mortalStr, r4)  <- siguienteToken r3
  esMortal         <- readMaybe mortalStr
  (tamStr, r5)     <- extraerParentesis r4
  tam              <- readMaybe tamStr
  (offStr, r6)     <- extraerParentesis r5
  off              <- readMaybe offStr
  patron           <- readMaybe (trim r6)
  return (DatosEnemigo eid tipo periodo esMortal tam off patron)

-- Lee consecutivamente las claves ENEMIGO 1:, ENEMIGO 2:, ... de la cabecera.
parsearEnemigosCabecera :: Int -> [String] -> Either ErrorNivel (Map.Map String DatosEnemigo)
parsearEnemigosCabecera k cabecera =
  case buscarClave ("ENEMIGO " ++ show k ++ ":") cabecera of
    Nothing  -> Right Map.empty
    Just val -> do
      datos <- auxEither ("ENEMIGO " ++ show k ++ " mal formado") (parsearEnemigo val)
      resto <- parsearEnemigosCabecera (k + 1) cabecera
      return (Map.insert (idDatos datos) datos resto)

-- Interpreta el campo META OFFSET (x, y) de la cabecera.
parsearMetaOffset :: String -> Maybe Vector2D
parsearMetaOffset s = case map (readMaybe . trim) (splitOn ',' s) of
  [Just x, Just y] -> Just (x, y)
  _                -> Nothing

-- Interpreta el campo TIPOS DE ENEMIGO separado por comas (puede ser vacío).
parsearTiposEnemigo :: String -> Maybe [String]
parsearTiposEnemigo s
  | null (trim s) = Just []
  | otherwise     = let partes = map trim (splitOn ',' s)
                    in if any null partes then Nothing else Just partes

-- Interpreta las líneas de un fichero de nivel (cabecera, '---' y mapa) o devuelve el error de formato.
parsearFichero :: [String] -> Either ErrorNivel NivelData
parsearFichero lineas = do
  let (cabecera, resto) = break ((== "---") . trim) lineas
  if null resto
    then Left (FormatoInvalido "Falta el separador '---'")
    else do
      let mapaLineas = reverse . dropWhile (null . trim) . reverse $ drop 1 resto
      if null mapaLineas
        then Left (FormatoInvalido "Falta el mapa del nivel")
        else do
          nom      <- auxEither "Falta la clave NOMBRE:" (buscarClave "NOMBRE:" cabecera)
          fdsStr   <- auxEither "Falta la clave FONDOS:" (buscarClave "FONDOS:" cabecera)
          let fdsText = map trim (splitOn ',' fdsStr)
          fds      <- auxEither "Los fondos no son numéricos"
                        (if null (trim fdsStr) then Nothing else mapM readMaybe fdsText)
          metaStr  <- auxEither "Falta la clave META OFFSET:" (buscarClave "META OFFSET:" cabecera)
          mOff     <- auxEither "META OFFSET no valido" (parsearMetaOffset metaStr)
          tiposStr <- auxEither "Falta la clave TIPOS DE ENEMIGO:" (buscarClave "TIPOS DE ENEMIGO:" cabecera)
          tipos    <- auxEither "TIPOS DE ENEMIGO no validos" (parsearTiposEnemigo tiposStr)
          enems    <- parsearEnemigosCabecera 1 cabecera
          let mat = gridAMatriz (parsearGrid mapaLineas)
          return (NivelData (trim nom) fds mat mOff enems tipos)

-- Comprueba que el nivel tenga exactamente una meta y que todos sus enemigos estén declarados.
validarNivel :: NivelData -> Either ErrorNivel NivelData
validarNivel nd =
  let mat          = matrizNivel nd
      metas        = posicionesDe (== META) mat
      numMetas     = length metas
      desconocidos = [ eid
                     | (_, InicioEnemigo eid) <- assocs mat
                     , Map.notMember eid (enemigosData nd)
                     ]
  in if numMetas == 0
       then Left NivelSinMeta
       else if numMetas > 1
              then Left (NivelConVariasMetas numMetas)
              else case listToMaybe desconocidos of
                     Just eid -> Left (EnemigoDesconocido eid)
                     Nothing  -> Right nd

-- Interpreta y valida un nivel encadenando parsearFichero y validarNivel.
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData
parsearNivelCompleto lineas = parsearFichero lineas >>= validarNivel

-- Crea una plataforma por cada celda sólida de la matriz.
gridAPlataformas :: Matriz -> [Plataforma]
gridAPlataformas m =
  [ Plataforma (x, y, anchoBaldosa, altoBaldosa)
  | pos <- posicionesDe esSolido m
  , let (x, y) = posicionMundo m pos
  ]

-- Crea una meta desplazada por el offset dado por cada celda META de la matriz.
metasDesdeMatriz :: Vector2D -> Matriz -> [Meta]
metasDesdeMatriz (xo, yo) m =
  [ Meta (x + anchoBaldosa / 2 + xo, y + yo)
  | pos <- posicionesDe (== META) m
  , let (x, y) = posicionMundo m pos
  ]

-- Crea el diccionario de enemigos iniciales numerados desde 0 en orden de aparición en la matriz.
enemigosDesdeMatriz :: Map.Map String DatosEnemigo -> Matriz -> Map.Map Int Enemigo
enemigosDesdeMatriz datos m = Map.fromList (zip [0 ..] enemigos)
  where
    enemigos =
      [ crearEnemigo pos d
      | (pos, InicioEnemigo eid) <- assocs m
      , Just d <- [Map.lookup eid datos]
      ]
    crearEnemigo pos d =
      let (x, y) = posicionMundo m pos
          (w, h) = tamEnemigo d
          vel0   = case patronDatos d of
                     (v:_) -> v
                     []    -> (0, 0)
      in Enemigo
           { idEnemigo    = idDatos d
           , posEnemigo   = (x + anchoBaldosa / 2, y + h / 2)
           , velEnemigo   = vel0
           , dimEnemigo   = (w, h)
           , hitOffset    = offsetCaja d
           , patronMov    = patronDatos d
           , periodoMov   = periodoDatos d
           , contador     = 0
           , indicePatron = 0
           , tiempoMuerte = Nothing
           , puedeMorir   = mortal d
           }