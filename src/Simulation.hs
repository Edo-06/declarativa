module Simulation
  ( Probabilidad
  , EstadoSimulacion(..)
  , nextState
  , evolution
  , maneuver
  , applyFailures
  ) where

import qualified Data.Map.Strict as Map

import Random (Semilla, randomFraction)
import Grid

type Probabilidad = Double

data EstadoSimulacion = EstadoSimulacion
  { redActual :: Red
  , semillaActual :: Semilla
  , numeroPaso :: Int
  } deriving (Eq, Show)

maneuver :: Red -> Posicion -> Red
maneuver red posicion
  | stateAt red posicion == Nothing = red
  | otherwise = foldr toggleState red (posicion : neighbors red posicion)

applyFailures :: Probabilidad -> Red -> Semilla -> (Red, Semilla)
applyFailures probabilidad red semillaInicial =
  foldr processFailure (red, semillaInicial) posicionesExistentes
  where
    posicionesExistentes =
      [ posicion
      | (posicion, Just _) <- Map.toList (casillas red)
      ]

    processFailure posicion (redConFallos, semilla) =
      let (valor, nuevaSemilla) = randomFraction semilla
      in (if valor < probabilidad
            then redConFallos
              { casillas = Map.update turnOff posicion (casillas redConFallos) }
            else redConFallos, nuevaSemilla)

    turnOff (Just _) = Just (Just Apagado)
    turnOff Nothing = Nothing

nextState :: Probabilidad -> EstadoSimulacion -> EstadoSimulacion
nextState probabilidad estado = EstadoSimulacion
  { redActual = redConFallos
  , semillaActual = nuevaSemilla
  , numeroPaso = numeroPaso estado + 1
  }
  where
    (redConFallos, nuevaSemilla) =
      applyFailures probabilidad (redActual estado) (semillaActual estado)

evolution :: Red -> Semilla -> Probabilidad -> [EstadoSimulacion]
evolution redInicial semillaInicial probabilidad =
  iterate (nextState probabilidad)
    (EstadoSimulacion redInicial semillaInicial 0)
