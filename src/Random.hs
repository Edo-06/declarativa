module Random
  ( Semilla
  , nextRandom
  , randomFraction
  ) where

type Semilla = Int

nextRandom :: Semilla -> (Int, Semilla)
nextRandom semilla =
  let nuevaSemilla = (1103515245 * semilla + 12345) `mod` 2147483648
  in (nuevaSemilla, nuevaSemilla)

randomFraction :: Semilla -> (Double, Semilla)
randomFraction semilla =
  let (valor, nuevaSemilla) = nextRandom semilla
  in (fromIntegral valor / 2147483648.0, nuevaSemilla)
