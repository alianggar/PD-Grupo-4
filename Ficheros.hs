module Ficheros
  ( ficheroPartida
  , ficheroLeaderboard
  , rutaNivel
  , leerLineas
  , cargarNivel
  , cargarNiveles
  , resumenNivel
  , guardarPartida
  , cargarPartida
  , leerLeaderboard
  , registrarPuntuacion
  ) where

import Control.Exception (IOException, catch)
import Data.Maybe (fromMaybe)
import qualified Data.Map as M
import Tipos
import Matriz
import Nivel
import Ranking
import Partida

-- Ruta por defecto del fichero donde se guarda la partida en curso.
ficheroPartida :: FilePath
ficheroPartida = "partida.txt"

-- Ruta por defecto del fichero donde se almacenan las mejores puntuaciones.
ficheroLeaderboard :: FilePath
ficheroLeaderboard = "leaderboard.txt"

-- Construye la ruta al fichero de definición de un nivel a partir de su número.
rutaNivel :: Int -> FilePath
rutaNivel n = "levels/" ++ show n ++ "/nivel.txt"

-- Lee las líneas de un fichero eliminando retornos de carro y capturando errores de entrada/salida.
leerLineas :: FilePath -> IO (Either String [String])
leerLineas ruta = catch leer manejar
  where
    leer = do
      contenido <- readFile ruta
      let limpio = filter (/= '\r') contenido
      length limpio `seq` return (Right (lines limpio))
    manejar :: IOException -> IO (Either String [String])
    manejar e = return (Left (show e))

-- Carga y valida un fichero de nivel devolviendo su estructura o el error producido.
cargarNivel :: FilePath -> IO (Either ErrorNivel NivelData)
cargarNivel ruta = do
  resultado <- leerLineas ruta
  return $ case resultado of
    Left err     -> Left (ErrorFichero err)
    Right lineas -> parsearNivelCompleto lineas

-- Carga una lista de ficheros de nivel devolviendo todos los niveles o el primer error encontrado.
cargarNiveles :: [FilePath] -> IO (Either ErrorNivel [NivelData])
cargarNiveles rutas = fmap sequence (mapM cargarNivel rutas)

-- Imprime por consola un resumen con las métricas principales de un fichero de nivel.
resumenNivel :: FilePath -> IO ()
resumenNivel ruta = do
  resultado <- cargarNivel ruta
  case resultado of
    Left err -> putStrLn ("Error: " ++ show err)
    Right nd -> do
      let m           = matrizNivel nd
          (filas, col) = dimensiones m
          solidas     = length (posicionesDe esSolido m)
          numEnemigos = M.size (enemigosDesdeMatriz (enemigosData nd) m)
          tipos       = unwords (tiposEnemigo nd)
          alcanzable  = metaAlcanzable m (0, 0)
      putStrLn ("Nivel: " ++ nombreNivel nd)
      putStrLn ("Tamaño: " ++ show filas ++ " filas x " ++ show col ++ " columnas")
      putStrLn ("Celdas sólidas: " ++ show solidas)
      putStrLn ("Enemigos: " ++ show numEnemigos ++ " (tipos: " ++ tipos ++ ")")
      putStrLn ("Meta alcanzable desde (0,0): " ++ show alcanzable)

-- Guarda en disco el estado de una partida serializada.
guardarPartida :: FilePath -> Partida -> IO ()
guardarPartida ruta partida = writeFile ruta (unlines (serializarPartida partida))

-- Carga una partida guardada desde disco devolviendo Nothing si no existe o es inválida.
cargarPartida :: FilePath -> IO (Maybe Partida)
cargarPartida ruta = do
  resultado <- leerLineas ruta
  return $ case resultado of
    Left _       -> Nothing
    Right lineas -> parsearPartida lineas


-- Lee la tabla de puntuaciones desde disco devolviendo una lista vacía si falla o es inválida.
leerLeaderboard :: FilePath -> IO [Entrada]
leerLeaderboard ruta = do
  resultado <- leerLineas ruta
  return $ case resultado of
    Left _       -> []
    Right lineas -> fromMaybe [] (parsearLeaderboard lineas)

-- Añade una puntuación al ranking del fichero, conserva las 10 mejores y devuelve la tabla actualizada.
registrarPuntuacion :: FilePath -> Entrada -> IO [Entrada]
registrarPuntuacion ruta entrada = do
  entradas <- leerLeaderboard ruta
  let tabla = ranking 10 (mejorPorJugador (entrada : entradas))
  writeFile ruta (unlines (map serializarEntrada tabla))
  return tabla