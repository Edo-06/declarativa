module Game
  ( playStep
  ) where

import Grid (Posicion)
import Simulation (EstadoSimulacion(..), maneuver, nextState, Probabilidad)

playStep :: Probabilidad -> Posicion -> EstadoSimulacion -> EstadoSimulacion
playStep probabilidad posicion estado =
  nextState probabilidad
    estado { redActual = maneuver (redActual estado) posicion }
