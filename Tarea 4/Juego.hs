module Juego
  ( cargarFase
  , actualizarFrameIO
  ) where

import Tipos (EstadoJuego(..))
import Mundo
import Nivel (ErrorNivel(..))
import Jugador (vidas, puntuacion)
import Ficheros
import Sprites (cargarSprites)
import Partida (Partida(..), Entrada(..))

-- Carga un nivel y sus sprites y construye el mundo.
cargarFase :: Int -> Int -> Int -> IO (Either ErrorNivel Mundo)
cargarFase n v p = do
    resultado <- cargarNivel (rutaNivel n)

    case resultado of
        Left err -> return (Left err)

        Right nd -> do
            ss <- cargarSprites n nd
            return (Right (construirMundo n nd v p ss))

-- Actualiza un fotograma y gestiona el progreso de la partida.
actualizarFrameIO :: String -> Float -> Mundo -> IO Mundo
actualizarFrameIO nombre dt m0
    | registradaM m = return m
    | otherwise =
        case estadoM m of
            NivelCompletado -> do
                resultado <- cargarFase siguiente v p

                case resultado of
                    Right nuevoMundo -> do
                        guardarPartida ficheroPartida
                            (Partida siguiente v p)
                        return nuevoMundo

                    Left (ErrorFichero _) -> do
                        putStrLn "¡Has completado todos los niveles!"
                        registrarFinal nombre m

                    Left err -> do
                        putStrLn ("Error: " ++ show err)
                        registrarFinal nombre m

            GameOver -> registrarFinal nombre m

            _ -> return m

    where
        m = actualizarMundo dt m0
        siguiente = nivelNum m + 1
        v = vidas (jugadorM m)
        p = puntuacion (jugadorM m)

-- Registra la puntuación final y marca la partida como registrada.
registrarFinal :: String -> Mundo -> IO Mundo
registrarFinal nombre m = do
    _ <- registrarPuntuacion ficheroLeaderboard
            (Entrada nombre (puntuacion (jugadorM m)))

    return (m { registradaM = True })