module Strategies
  ( Estrategia
  , firstBlackout
  ) where

import qualified Data.Map.Strict as Map
import Grid (EstadoNodo(..), Posicion, Red(..))

import Simulation (EstadoSimulacion(..))

type Estrategia = EstadoSimulacion -> Posicion

firstBlackout :: Estrategia
firstBlackout estado =
  case [posicion | (posicion, Just Apagado) <- Map.toList (casillas (redActual estado))] of
    posicion : _ -> posicion
    [] -> (0, 0)
