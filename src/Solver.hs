module Solver
  ( sistema, planMinimo, minimoManiobras, resoluble, pista
  , exhaustivo, combinaciones
  ) where

import Data.Bits (bit, setBit, testBit)
import Data.Maybe (isJust)

import Gf2
import Grid
import Network
import Types

-- | Una ecuacion por nodo: x_i + suma de x_j (vecinos) = 1 si el nodo esta sin
-- energia, 0 si esta energizado (x_i = 1 significa "maniobrar el nodo i").
sistema :: Red -> [Fila]
sistema red = map ecuacion ns
  where
    ns        = nodos red
    n         = length ns
    indice    = zip ns [0 :: Int ..]
    muertos   = sinEnergia red
    bitDe q   = maybe 0 id (lookup q indice)
    ecuacion p =
      let base = if p `elem` muertos then bit n else 0
      in foldl setBit base (map bitDe (p : vecinos red p))

-- | Conjunto minimo de maniobras que restablece la red (Nothing si no existe).
planMinimo :: Red -> Maybe [Pos]
planMinimo red = case resolver (length ns) (sistema red) of
  Nothing  -> Nothing
  Just sol -> let m = solucionMinima sol
              in Just [ p | (p, i) <- zip ns [0 :: Int ..], testBit m i ]
  where ns = nodos red

minimoManiobras :: Red -> Maybe Int
minimoManiobras = fmap length . planMinimo

resoluble :: Red -> Bool
resoluble = isJust . planMinimo

-- | Pista: una maniobra de un plan minimo.
pista :: Red -> Maybe Pos
pista red = case planMinimo red of
  Just (p : _) -> Just p
  _            -> Nothing

-- | Busqueda exhaustiva por tamanos crecientes (solo para redes pequenas).
exhaustivo :: Red -> Maybe [Pos]
exhaustivo red = case candidatos of
  []      -> Nothing
  (c : _) -> Just c
  where
    ns = nodos red
    candidatos = [ c | k <- [0 .. length ns], c <- combinaciones k ns
                     , restablecida (maniobrarTodas red c) ]

combinaciones :: Int -> [a] -> [[a]]
combinaciones 0 _        = [[]]
combinaciones _ []       = []
combinaciones k (x : xs) = map (x :) (combinaciones (k - 1) xs) ++ combinaciones k xs
