module Rng (siguiente, entre, real01, elegir) where

import Types (Semilla)

-- | Generador congruencial lineal (31 bits). El estado se pasa explicitamente.
siguiente :: Semilla -> Semilla
siguiente s = ((s `mod` 2147483648) * 1103515245 + 12345) `mod` 2147483648

-- | Entero en [lo, hi].
entre :: Int -> Int -> Semilla -> (Int, Semilla)
entre lo hi s = (lo + (s' `div` 65536) `mod` (hi - lo + 1), s')
  where s' = siguiente s

-- | Real en [0, 1).
real01 :: Semilla -> (Double, Semilla)
real01 s = (fromIntegral (s' `div` 65536) / 32768, s')
  where s' = siguiente s

-- | Elemento al azar de una lista no vacia.
elegir :: [a] -> Semilla -> (a, Semilla)
elegir xs s = (xs !! i, s')
  where (i, s') = entre 0 (length xs - 1) s
