module Simulation
  ( pasoInicial, operar, siguientePaso, simulacion, ejecutarPasos, resumir
  ) where

import Network
import Types

pasoInicial :: Red -> Semilla -> Paso
pasoInicial red s = Paso
  { numPaso = 0, redActual = red, fallos = [], maniobras = []
  , acumuladas = 0, semillaActual = s
  , muertosTrasFallas = contarSinEnergia red }

-- | El operador aplica la estrategia hasta 'limite' veces o hasta que la red
-- este restablecida o la estrategia no proponga nada.
operar :: Int -> Estrategia -> Semilla -> Red -> (Red, [Pos], Semilla)
operar limite estrategia = go limite []
  where
    go n acc s red
      | n <= 0 || restablecida red = (red, reverse acc, s)
      | otherwise = case estrategia s red of
          (Nothing, s') -> (red, reverse acc, s')
          (Just p, s')  -> go (n - 1) (p : acc) s' (maniobrar red p)

-- | Un paso: primero fallan nodos al azar, despues opera el operador.
siguientePaso :: Params -> Estrategia -> Paso -> Paso
siguientePaso params estrategia paso = Paso
  { numPaso           = numPaso paso + 1
  , redActual         = r2
  , fallos            = caidos
  , maniobras         = ms
  , acumuladas        = acumuladas paso + length ms
  , semillaActual     = s2
  , muertosTrasFallas = contarSinEnergia r1
  }
  where
    (r1, caidos, s1) = aplicarFallas (probFalla params) (semillaActual paso) (redActual paso)
    (r2, ms, s2)     = operar (maniobrasMax params) estrategia s1 r1

-- | Secuencia infinita (perezosa) de pasos: misma red y misma semilla, misma historia.
simulacion :: Params -> Estrategia -> Red -> Semilla -> [Paso]
simulacion params estrategia red s = iterate (siguientePaso params estrategia) (pasoInicial red s)

-- | Los primeros n pasos (mas el instante inicial).
ejecutarPasos :: Int -> Params -> Estrategia -> Red -> Semilla -> [Paso]
ejecutarPasos n params estrategia red s = take (n + 1) (simulacion params estrategia red s)

-- | Metricas de una lista de pasos (se ignora el instante inicial).
resumir :: [Paso] -> Metricas
resumir ps = Metricas
  { mediaSinEnergia   = fromIntegral (sum residuales) / fromIntegral (max 1 n)
  , maxSinEnergia     = maximum (0 : residuales)
  , totalManiobras    = if null pasos then 0 else acumuladas (last pasos)
  , totalFallos       = sum (map (length . fallos) pasos)
  , pasosRestablecida = length (filter (== 0) residuales)
  , pasosTotales      = n
  }
  where
    pasos      = drop 1 ps
    n          = length pasos
    residuales = map (contarSinEnergia . redActual) pasos
