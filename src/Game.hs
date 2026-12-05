module Game
  ( Partida (..), Orden (..)
  , nuevaPartida, mover, deshacer, pedirPista, terminada, puntuar
  , generarRonda, leerOrden, leerInt
  ) where

import Data.List (mapAccumL)

import Grid
import Network
import Rng (real01)
import Solver
import Types

-- | Estado de una partida. 'jugadas' guarda la ultima maniobra primero.
data Partida = Partida
  { redInicial   :: Red
  , redJuego     :: Red
  , jugadas      :: [Pos]
  , pistasUsadas :: Int
  , optimo       :: Int     -- ^ minimo de maniobras (del solucionador)
  }

data Orden
  = Maniobra Pos
  | Deshacer
  | Pista
  | Abandonar
  | Ayuda
  | Invalida String

-- | Nueva partida; Nothing si la red no tiene solucion.
nuevaPartida :: Red -> Maybe Partida
nuevaPartida red = fmap (Partida red red [] 0) (minimoManiobras red)

-- | Maniobra del jugador; Nothing si la posicion no es un nodo.
mover :: Partida -> Pos -> Maybe Partida
mover p pos
  | esNodo (redJuego p) pos =
      Just p { redJuego = maniobrar (redJuego p) pos, jugadas = pos : jugadas p }
  | otherwise = Nothing

-- | Deshacer: como maniobrar dos veces el mismo nodo no cambia nada, basta
-- repetir la ultima maniobra.
deshacer :: Partida -> Partida
deshacer p = case jugadas p of
  []         -> p
  (q : resto) -> p { redJuego = maniobrar (redJuego p) q, jugadas = resto }

-- | Pista: una maniobra de un plan minimo desde el estado actual.
pedirPista :: Partida -> (Maybe Pos, Partida)
pedirPista p = case pista (redJuego p) of
  Nothing -> (Nothing, p)
  Just q  -> (Just q, p { pistasUsadas = pistasUsadas p + 1 })

terminada :: Partida -> Bool
terminada = restablecida . redJuego

-- | Puntos: 100 * minimo / max(minimo, maniobras), menos 5 por pista (>= 0).
puntuar :: Partida -> Int
puntuar p = max 0 (base - 5 * pistasUsadas p)
  where
    u    = length (jugadas p)
    o    = optimo p
    base = (100 * o) `div` max 1 (max o u)

-- | Ronda aleatoria resoluble: parte de una red completa y energizada y aplica
-- maniobras al azar (cada nodo con probabilidad 0.3).
generarRonda :: Int -> Int -> Double -> Semilla -> (Red, Semilla)
generarRonda f c pVacia s0 = intentar (20 :: Int) s1
  where
    (base, s1) = redAleatoria f c pVacia 0 s0
    ns         = nodos base
    forzado    = case ns of
      (p : _) -> maniobrar base p
      []      -> base
    intentar n s
      | n <= 0         = (forzado, s)
      | restablecida r = intentar (n - 1) s'
      | otherwise      = (r, s')
      where
        (s', elegidos) = mapAccumL sorteo s ns
        r              = maniobrarTodas base [ q | Just q <- elegidos ]
    sorteo s q =
      let (x, s'') = real01 s
      in (s'', if x < 0.3 then Just q else Nothing)

leerInt :: String -> Maybe Int
leerInt s = case reads s of
  [(n, "")] -> Just n
  _         -> Nothing

-- | Ordenes del juego: "m F C", "u", "h", "?", "q".
leerOrden :: String -> Orden
leerOrden linea = case words linea of
  ["m", a, b] -> case (leerInt a, leerInt b) of
    (Just r, Just c) -> Maniobra (r - 1, c - 1)
    _                -> Invalida linea
  ["u"] -> Deshacer
  ["h"] -> Pista
  ["q"] -> Abandonar
  ["?"] -> Ayuda
  _     -> Invalida linea
