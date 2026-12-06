module Main (main) where

import Graphics.Gloss (Color, Display(..), makeColorI)
import Graphics.Gloss.Interface.IO.Game (playIO)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

import Ficheros
  ( cargarPartida, ficheroLeaderboard, ficheroPartida
  , leerLeaderboard, resumenNivel, rutaNivel
  )
import Juego (actualizarFrameIO, cargarFase)
import Mundo (manejarEvento)
import Partida (Entrada(..), Partida(..))
import Ranking (mejorPorJugador, ranking)
import Render (dibujarMundo)

ventana :: Display
ventana = InWindow "Plataformas" (800, 600) (100, 100)

colorCielo :: Color
colorCielo = makeColorI 135 206 235 255

-- Muestra un mensaje por consola sin salto de línea y lee la respuesta del usuario.
pedirLinea :: String -> IO String
pedirLinea mensaje = do
  putStr mensaje
  hFlush stdout
  getLine

-- Carga la fase indicada y abre la ventana interactiva de Gloss a 60 fps.
jugarDesde :: String -> Int -> Int -> Int -> IO ()
jugarDesde nombre niv vid pts = do
  res <- cargarFase niv vid pts
  case res of
    Left err ->
      putStrLn ("No se pudo cargar el nivel: " ++ show err)
    Right mundoInicial ->
      playIO
        ventana
        colorCielo
        60
        mundoInicial
        dibujarIO
        eventoIO
        (actualizarFrameIO nombre)
  where
    dibujarIO m   = return (dibujarMundo m)
    eventoIO ev m = return (manejarEvento ev m)

-- Muestra por consola las 10 mejores puntuaciones registradas.
mostrarRanking :: IO ()
mostrarRanking = do
  entradas <- leerLeaderboard ficheroLeaderboard
  let top = ranking 10 (mejorPorJugador entradas)
  putStrLn "\n--- RANKING (TOP 10) ---"
  if null top
    then putStrLn "Todavia no hay puntuaciones registradas."
    else mapM_ imprimirFila (zip [1 :: Int ..] top)
  where
    imprimirFila (pos, Entrada nom pts) =
      putStrLn (show pos ++ ". " ++ nom ++ " - " ++ show pts ++ " pts")

-- Solicita un número de nivel y muestra su resumen por consola.
mostrarResumen :: IO ()
mostrarResumen = do
  txt <- pedirLinea "Numero de nivel: "
  case readMaybe txt of
    Nothing -> putStrLn "Numero de nivel no valido."
    Just n  -> resumenNivel (rutaNivel n)

-- Bucle del menú principal en consola.
menu :: IO ()
menu = do
  putStrLn "\n=== MENU PRINCIPAL ==="
  putStrLn "1. Nueva partida"
  putStrLn "2. Continuar partida"
  putStrLn "3. Ver ranking"
  putStrLn "4. Resumen de nivel"
  putStrLn "5. Salir"
  opcion <- pedirLinea "Elige una opcion: "
  case opcion of
    "1" -> do
      nombre <- pedirLinea "Nombre del jugador: "
      let nomLimpio = if null nombre then "Jugador" else nombre
      jugarDesde nomLimpio 1 3 0
      menu
    "2" -> do
      mPartida <- cargarPartida ficheroPartida
      case mPartida of
        Nothing ->
          putStrLn "No hay ninguna partida guardada."
        Just (Partida niv vid pts) -> do
          nombre <- pedirLinea "Nombre del jugador: "
          let nomLimpio = if null nombre then "Jugador" else nombre
          jugarDesde nomLimpio niv vid pts
      menu
    "3" -> do
      mostrarRanking
      menu
    "4" -> do
      mostrarResumen
      menu
    "5" ->
      putStrLn "Hasta pronto!"
    _ -> do
      putStrLn "Opcion no valida."
      menu

main :: IO ()
main = menu