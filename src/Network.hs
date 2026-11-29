module Network
  ( invertir, alternar, maniobrar, maniobrarTodas, aplicarFallas
  , sinEnergia, contarSinEnergia, restablecida, totalNodos
  ) where

import Data.List (foldl', mapAccumL)

import Grid
import Rng (real01)
import Types

invertir :: Estado -> Estado
invertir Energizado = SinEnergia
invertir SinEnergia = Energizado

-- | Cambia el estado de un solo nodo (si la posicion no es un nodo, no hace nada).
alternar :: Red -> Pos -> Red
alternar red p = case leer red p of
  Just (Nodo e) -> escribir red p (Nodo (invertir e))
  _             -> red

-- | Maniobra: alterna el nodo y sus vecinos. Devuelve una red nueva.
maniobrar :: Red -> Pos -> Red
maniobrar red p
  | esNodo red p = foldl' alternar red (p : vecinos red p)
  | otherwise    = red

maniobrarTodas :: Red -> [Pos] -> Red
maniobrarTodas = foldl' maniobrar

-- | Cada nodo energizado falla con probabilidad prob. Devuelve la red nueva,
-- los nodos caidos y la semilla actualizada (recorrido por filas).
aplicarFallas :: Double -> Semilla -> Red -> (Red, [Pos], Semilla)
aplicarFallas prob s0 red = (Red (filas red) (columnas red) (map fst filasN), concatMap snd filasN, s1)
  where
    (s1, filasN) = mapAccumL fila s0 (zip [0 ..] (casillas red))
    fila s (r, cs) = (s', (map fst xs, [ p | (_, Just p) <- xs ]))
      where (s', xs) = mapAccumL (celda r) s (zip [0 ..] cs)
    celda r s (c, Nodo Energizado) =
      let (x, s') = real01 s
      in if x < prob
           then (s', (Nodo SinEnergia, Just (r, c)))
           else (s', (Nodo Energizado, Nothing))
    celda _ s (_, cas) = (s, (cas, Nothing))

sinEnergia :: Red -> [Pos]
sinEnergia red = [ (r, c) | (r, fila) <- zip [0 ..] (casillas red), (c, Nodo SinEnergia) <- zip [0 ..] fila ]

contarSinEnergia :: Red -> Int
contarSinEnergia = length . sinEnergia

restablecida :: Red -> Bool
restablecida = null . sinEnergia

totalNodos :: Red -> Int
totalNodos = length . nodos
