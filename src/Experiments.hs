module Experiments
  ( redExperimento, ensayo, promediar, comparar
  , barridoFalla, barridoTamano, verificar
  ) where

import Grid
import Rng (siguiente)
import Simulation
import Solver
import Strategy (estrategias)
import Types

-- | Red de partida de los experimentos: rejilla completa y energizada.
redExperimento :: Int -> Int -> Red
redExperimento f c = redCompleta f c Energizado

-- | Una corrida: n pasos con una estrategia y una semilla.
ensayo :: Params -> Estrategia -> Red -> Int -> Semilla -> Metricas
ensayo params estrategia red n s = resumir (ejecutarPasos n params estrategia red s)

promediar :: [Metricas] -> Promedio
promediar ms = Promedio
  { pMedia     = media (map mediaSinEnergia ms)
  , pMax       = media (map (fromIntegral . maxSinEnergia) ms)
  , pManiobras = media (map (fromIntegral . totalManiobras) ms)
  , pFallos    = media (map (fromIntegral . totalFallos) ms)
  , pRestab    = media (map (fromIntegral . pasosRestablecida) ms)
  }
  where
    media xs = sum xs / fromIntegral (max 1 (length xs))

-- | Todas las estrategias sobre la misma red, con varias semillas.
comparar :: Params -> Red -> Int -> [Semilla] -> [(String, Promedio)]
comparar params red n semillas =
  [ (nombre, promediar [ ensayo params est red n s | s <- semillas ])
  | (nombre, est) <- estrategias ]

-- | Una estrategia con varias probabilidades de falla.
barridoFalla :: Estrategia -> Int -> Red -> Int -> [Semilla] -> [Double] -> [(Double, Promedio)]
barridoFalla est limite red n semillas probs =
  [ (p, promediar [ ensayo (Params p limite) est red n s | s <- semillas ]) | p <- probs ]

-- | Una estrategia con varios tamanos de rejilla (se ignoran los no validos).
barridoTamano :: Params -> Estrategia -> Int -> [Semilla] -> [(Int, Int)] -> [((Int, Int), Promedio)]
barridoTamano params est n semillas tamanos =
  [ (t, promediar [ ensayo params est (redExperimento f c) n s | s <- semillas ])
  | t@(f, c) <- tamanos, tamanoValido f c ]

-- | Compara el solucionador con la busqueda exhaustiva en 'casos' redes
-- aleatorias (con nodos sin energia) de tamano f x c.
verificar :: Int -> Int -> Int -> Semilla -> Verificacion
verificar f c casos s0 = Verificacion
  { vFilas = f, vColumnas = c, vCasos = casos
  , vResolubles = length [ () | (_, Just _) <- resultados ]
  , vCoinciden  = length (filter coincide resultados)
  }
  where
    semillas   = take casos (iterate siguiente s0)
    redes      = [ fst (redAleatoria f c 0.15 0.4 s) | s <- semillas ]
    resultados = [ (planMinimo r, exhaustivo r) | r <- redes ]
    coincide (Nothing, Nothing)   = True
    coincide (Just a, Just b)     = length a == length b
    coincide _                    = False
