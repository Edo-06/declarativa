module Grid
  ( tamanoValido, redCompleta, redDeTexto, redAleatoria, restaurar
  , leer, escribir, esNodo, nodos, vecinos
  ) where

import Data.List (mapAccumL)

import Rng (real01)
import Types

-- | Tamanos admitidos: de 1x5 hasta 8x8.
tamanoValido :: Int -> Int -> Bool
tamanoValido f c = f >= 1 && c >= 1 && f <= 8 && c <= 8 && f * c >= 5

redCompleta :: Int -> Int -> Estado -> Red
redCompleta f c e = Red f c (replicate f (replicate c (Nodo e)))

-- | Red a partir de texto: '#' energizado, 'x' sin energia, '.' sin nodo.
redDeTexto :: [String] -> Either String Red
redDeTexto [] = Left "la red esta vacia"
redDeTexto ls@(l0 : _)
  | any ((/= c) . length) ls  = Left "todas las filas deben tener la misma longitud"
  | not (tamanoValido f c)    = Left "tamano fuera del rango 1x5 .. 8x8"
  | not (null malos)          = Left ("caracter no valido: " ++ take 1 malos)
  | null (nodos red)          = Left "la red no tiene ningun nodo"
  | otherwise                 = Right red
  where
    f     = length ls
    c     = length l0
    malos = [ ch | l <- ls, ch <- l, ch `notElem` "#x." ]
    red   = Red f c (map (map deSimbolo) ls)
    deSimbolo '#' = Nodo Energizado
    deSimbolo 'x' = Nodo SinEnergia
    deSimbolo _   = Vacia

-- | Red aleatoria: cada celda queda vacia con probabilidad pVacia; cada nodo
-- nace sin energia con probabilidad pApag. Siempre hay al menos un nodo.
redAleatoria :: Int -> Int -> Double -> Double -> Semilla -> (Red, Semilla)
redAleatoria f c pVacia pApag s0 = (asegurar (Red f c filasN), s1)
  where
    (s1, filasN) = mapAccumL fila s0 (replicate f ())
    fila s () = mapAccumL celda s (replicate c ())
    celda s () =
      let (a, s') = real01 s
      in if a < pVacia
           then (s', Vacia)
           else let (b, s'') = real01 s'
                in (s'', Nodo (if b < pApag then SinEnergia else Energizado))
    asegurar red
      | null (nodos red) = escribir red (0, 0) (Nodo Energizado)
      | otherwise        = red

-- | La misma red con todos los nodos energizados.
restaurar :: Red -> Red
restaurar (Red f c cs) = Red f c (map (map volver) cs)
  where
    volver (Nodo _) = Nodo Energizado
    volver x        = x

leer :: Red -> Pos -> Maybe Casilla
leer (Red f c cs) (r, k)
  | r < 0 || k < 0 || r >= f || k >= c = Nothing
  | otherwise                          = Just ((cs !! r) !! k)

esNodo :: Red -> Pos -> Bool
esNodo red p = case leer red p of
  Just (Nodo _) -> True
  _             -> False

escribir :: Red -> Pos -> Casilla -> Red
escribir (Red f c cs) (r, k) x =
  Red f c [ [ if (i, j) == (r, k) then x else y | (j, y) <- zip [0 ..] fila ]
          | (i, fila) <- zip [0 ..] cs ]

-- | Posiciones de los nodos, por filas.
nodos :: Red -> [Pos]
nodos (Red _ _ cs) = [ (r, c) | (r, fila) <- zip [0 ..] cs, (c, Nodo _) <- zip [0 ..] fila ]

-- | Vecinos que son nodos, en el orden arriba, derecha, abajo, izquierda.
vecinos :: Red -> Pos -> [Pos]
vecinos red (r, c) =
  [ q | q <- [(r - 1, c), (r, c + 1), (r + 1, c), (r, c - 1)], esNodo red q ]
