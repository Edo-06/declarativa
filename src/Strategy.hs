module Strategy
  ( sinOperador, aleatoria, voraz, optima, estrategias
  ) where

import Grid (nodos)
import Network
import Rng (elegir)
import Solver (planMinimo)
import Types

-- | No hace nada: la red solo se degrada.
sinOperador :: Estrategia
sinOperador s _ = (Nothing, s)

-- | Maniobra un nodo sin energia elegido al azar.
aleatoria :: Estrategia
aleatoria s red = case sinEnergia red of
  [] -> (Nothing, s)
  ds -> let (p, s') = elegir ds s in (Just p, s')

-- | Elige la maniobra que mas reduce los nodos sin energia (si ninguna reduce, nada).
voraz :: Estrategia
voraz s red = (mejor, s)
  where
    actual      = contarSinEnergia red
    candidatos  = [ (contarSinEnergia (maniobrar red p), p) | p <- nodos red ]
    (_, mejor)  = foldl paso (actual, Nothing) candidatos
    paso (mc, mp) (c, p) = if c < mc then (c, Just p) else (mc, mp)

-- | Sigue el plan minimo del solucionador; si el estado no tiene solucion
-- usa la estrategia voraz.
optima :: Estrategia
optima s red = case planMinimo red of
  Nothing      -> voraz s red
  Just []      -> (Nothing, s)
  Just (p : _) -> (Just p, s)

-- | Las estrategias disponibles, con nombre (se pasan como argumento).
estrategias :: [(String, Estrategia)]
estrategias =
  [ ("sin operador", sinOperador)
  , ("aleatoria", aleatoria)
  , ("voraz", voraz)
  , ("optima", optima)
  ]
