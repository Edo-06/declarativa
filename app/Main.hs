module Main (main) where

import Random (Semilla)
import Grid (buildGrid)
import Simulation (evolution, numeroPaso, redActual)
import View (showGrid)

main :: IO ()
main = mapM_ showStep estados
  where
    estados = take 10 (evolution (buildGrid 5 5) (12345 :: Semilla) 0.08)
    showStep estado = do
      putStrLn ("Paso " ++ show (numeroPaso estado))
      showGrid (redActual estado)
      putStrLn ""
