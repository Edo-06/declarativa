module Gf2 (Fila, Solucion (..), reducir, resolver, menorPeso, solucionMinima) where

import Data.Bits (bit, popCount, setBit, testBit, xor)

-- | Una ecuacion sobre GF(2): el bit k es el coeficiente de la incognita k y
-- el bit n (n = numero de incognitas) es el termino independiente.
type Fila = Integer

-- | Conjunto de soluciones: particular + combinaciones del nucleo.
data Solucion = Solucion
  { particular :: Fila
  , nucleo     :: [Fila]
  } deriving (Show)

-- | Gauss-Jordan recursivo. Recorre las columnas; para cada una busca una fila
reducir :: Int -> Int -> [(Int, Fila)] -> [Fila] -> ([(Int, Fila)], [Fila])
reducir n col pivotes resto
  | col >= n  = (pivotes, resto)
  | otherwise = case break (`testBit` col) resto of
      (_, [])                   -> reducir n (col + 1) pivotes resto
      (antes, pivote : despues) ->
        let limpiar f = if testBit f col then f `xor` pivote else f
            pivotes'  = [ (k, limpiar f) | (k, f) <- pivotes ] ++ [(col, pivote)]
        in reducir n (col + 1) pivotes' (map limpiar (antes ++ despues))

-- | Resuelve el sistema de n incognitas; Nothing si es incompatible.
resolver :: Int -> [Fila] -> Maybe Solucion
resolver n filasSis
  | any (/= 0) resto = Nothing
  | otherwise        = Just (Solucion parte base)
  where
    (pivotes, resto) = reducir n 0 [] filasSis
    columnas         = map fst pivotes
    parte            = foldl setBit 0 [ k | (k, f) <- pivotes, testBit f n ]
    base             = [ foldl setBit (bit libre) [ k | (k, f) <- pivotes, testBit f libre ]
                       | libre <- [0 .. n - 1], libre `notElem` columnas ]

-- | Vector de menor peso en x + <vs>: recursion sobre los vectores del nucleo
-- (se prueba sin y con cada uno; empate: se queda el primero).
menorPeso :: Fila -> [Fila] -> Fila
menorPeso x []       = x
menorPeso x (v : vs) = elegirMenor (menorPeso x vs) (menorPeso (x `xor` v) vs)
  where elegirMenor a b = if popCount b < popCount a then b else a

solucionMinima :: Solucion -> Fila
solucionMinima (Solucion p ns) = menorPeso p ns
