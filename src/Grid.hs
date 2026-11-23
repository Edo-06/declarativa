module Grid
  ( Posicion
  , EstadoNodo(..)
  , Red(..)
  , buildGrid
  , buildGridWithHoles
  , neighbors
  , stateAt
  , toggleState
  ) where

import qualified Data.Map.Strict as Map

type Posicion = (Int, Int)

data EstadoNodo
  = Energizado
  | Apagado
  deriving (Eq, Ord, Show)

data Red = Red
  { filas :: Int
  , columnas :: Int
  , casillas :: Map.Map Posicion (Maybe EstadoNodo)
  , listaVecinos :: Map.Map Posicion [Posicion]
  } deriving (Eq, Show)

buildGrid :: Int -> Int -> Red
buildGrid ancho alto = buildGridWithHoles ancho alto (const True)

buildGridWithHoles :: Int -> Int -> (Posicion -> Bool) -> Red
buildGridWithHoles ancho alto existe
  | ancho < 1 || alto < 1 = Red 0 0 Map.empty Map.empty
  | otherwise = Red alto ancho casillasConVecinos listaVecinosConocida
  where
    posiciones = [(fila, columna) | fila <- [0 .. alto - 1], columna <- [0 .. ancho - 1]]
    casillasConVecinos = Map.fromList
      [(posicion, if existe posicion then Just Energizado else Nothing) | posicion <- posiciones]
    listaVecinosConocida = Map.fromList
      [(posicion, neighborsOf casillasConVecinos posicion) | posicion <- posiciones]

neighborsOf :: Map.Map Posicion (Maybe EstadoNodo) -> Posicion -> [Posicion]
neighborsOf casillasConocidas (fila, columna) =
  [ posicion
  | posicion <- [(fila - 1, columna), (fila + 1, columna),
                 (fila, columna - 1), (fila, columna + 1)]
  , case Map.lookup posicion casillasConocidas of
      Just (Just _) -> True
      _ -> False
  ]

neighbors :: Red -> Posicion -> [Posicion]
neighbors red posicion = Map.findWithDefault [] posicion (listaVecinos red)

stateAt :: Red -> Posicion -> Maybe EstadoNodo
stateAt red posicion = Map.lookup posicion (casillas red) >>= id

toggleState :: Red -> Posicion -> Red
toggleState red posicion = red
  { casillas = Map.update cambiar posicion (casillas red) }
  where
    cambiar (Just Energizado) = Just (Just Apagado)
    cambiar (Just Apagado) = Just (Just Energizado)
    cambiar Nothing = Nothing
