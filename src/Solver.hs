module Solver
  ( minimumManeuvers
  ) where

import qualified Data.Map.Strict as Map

import Grid (EstadoNodo(..), Posicion, Red(..), neighbors, stateAt)

type FilaGF2 = ([Bool], Bool)

minimumManeuvers :: Red -> Maybe [Posicion]
minimumManeuvers red =
  if tieneFilaInconsistente filasReducidas
    then Nothing
    else fmap (posicionesDeLasManiobras variables)
      (mejorSolucion (enumerateSolutions filasReducidas (length variables)))
  where
    (variables, filas) = buildSystem red
    filasReducidas = gaussianElimination filas (length variables)

buildSystem :: Red -> ([Posicion], [FilaGF2])
buildSystem red = (variables, filas)
  where
    variables =
      [ posicion
      | (posicion, Just _) <- Map.toList (casillas red)
      ]

    filas =
      [ ( coeficientes posicion, objetivo posicion )
      | posicion <- variables
      ]

    coeficientes posicion =
      [ posicionVariable == posicion
        || posicionVariable `elem` neighbors red posicion
      | posicionVariable <- variables
      ]

    objetivo posicion =
      case stateAt red posicion of
        Just Apagado -> True
        _ -> False

gaussianElimination :: [FilaGF2] -> Int -> [FilaGF2]
gaussianElimination filas cantidadVariables = eliminarColumna 0 0 filas
  where
    eliminarColumna columna filaPivote filasActuales
      | columna >= cantidadVariables = filasActuales
      | otherwise =
          case buscarPivote columna filaPivote filasActuales of
            Nothing -> eliminarColumna (columna + 1) filaPivote filasActuales
            Just indicePivote ->
              let filasIntercambiadas = intercambiarFilas filaPivote indicePivote filasActuales
                  filaPivoteActual = filasIntercambiadas !! filaPivote
                  filasLimpiadas = limpiarFilas filaPivote columna filaPivoteActual filasIntercambiadas
              in eliminarColumna (columna + 1) (filaPivote + 1) filasLimpiadas

limpiarFilas :: Int -> Int -> FilaGF2 -> [FilaGF2] -> [FilaGF2]
limpiarFilas filaPivote columnaPivote filaPivoteActual filas = limpiar 0 filas
  where
    limpiar indice filasActuales
      | indice >= length filasActuales = filasActuales
      | indice == filaPivote = limpiar (indice + 1) filasActuales
      | coeficienteEn columnaPivote (filasActuales !! indice) =
          let filasActualizadas = reemplazarEn indice
                (xorFilas filaPivoteActual (filasActuales !! indice))
                filasActuales
          in limpiar (indice + 1) filasActualizadas
      | otherwise = limpiar (indice + 1) filasActuales

coeficienteEn :: Int -> FilaGF2 -> Bool
coeficienteEn columna (coeficientes, _) = coeficientes !! columna

buscarPivote :: Int -> Int -> [FilaGF2] -> Maybe Int
buscarPivote columna filaInicio filas = buscar filaInicio filas
  where
    buscar indice filasRestantes
      | indice >= length filasRestantes = Nothing
      | coeficienteEn columna (filasRestantes !! indice) = Just indice
      | otherwise = buscar (indice + 1) filasRestantes

intercambiarFilas :: Int -> Int -> [FilaGF2] -> [FilaGF2]
intercambiarFilas indiceA indiceB filas =
  [ if indice == indiceA
      then filas !! indiceB
      else if indice == indiceB
        then filas !! indiceA
        else filas !! indice
  | indice <- [0 .. length filas - 1]
  ]

reemplazarEn :: Int -> FilaGF2 -> [FilaGF2] -> [FilaGF2]
reemplazarEn indice nuevaFila filas =
  [ if posicion == indice then nuevaFila else filas !! posicion
  | posicion <- [0 .. length filas - 1]
  ]

xorBool :: Bool -> Bool -> Bool
xorBool a b = (a && not b) || (b && not a)

xorFilas :: FilaGF2 -> FilaGF2 -> FilaGF2
xorFilas (coeficientesPivote, objetivoPivote) (coeficientes, objetivo) =
  ( zipWith xorBool coeficientesPivote coeficientes
  , xorBool objetivoPivote objetivo
  )

tieneFilaInconsistente :: [FilaGF2] -> Bool
tieneFilaInconsistente = any filaEsInconsistente
  where
    filaEsInconsistente (coeficientes, objetivo) =
      not (or coeficientes) && objetivo

enumerateSolutions :: [FilaGF2] -> Int -> [[Bool]]
enumerateSolutions filas cantidadVariables =
  map completarPivotes asignacionesLibres
  where
    columnasPivote =
      [ columna
      | fila <- filas
      , Just columna <- [primeraColumnaPivote fila]
      ]

    columnasLibres =
      [ columna
      | columna <- [0 .. cantidadVariables - 1]
      , columna `notElem` columnasPivote
      ]

    asignacionInicial = replicate cantidadVariables False

    asignacionesLibres = asignarLibres columnasLibres asignacionInicial

    completarPivotes asignacion = foldl completar asignacion filas
      where
        completar valores fila =
          case primeraColumnaPivote fila of
            Nothing -> valores
            Just columnaPivote ->
              let (coeficientes, objetivo) = fila
                  valorPivote = foldl xorValor objetivo
                    [ (coeficiente, valores !! columna)
                    | (columna, coeficiente) <- zip [0 ..] coeficientes
                    , columna /= columnaPivote
                    ]
              in reemplazarBool columnaPivote valorPivote valores

xorValor :: Bool -> (Bool, Bool) -> Bool
xorValor objetivo (coeficiente, valor) =
  xorBool objetivo (coeficiente && valor)

asignarLibres :: [Int] -> [Bool] -> [[Bool]]
asignarLibres [] asignacion = [asignacion]
asignarLibres (columna : restantes) asignacion =
  asignarLibres restantes (reemplazarBool columna False asignacion)
    ++ asignarLibres restantes (reemplazarBool columna True asignacion)

primeraColumnaPivote :: FilaGF2 -> Maybe Int
primeraColumnaPivote (coeficientes, _) = primera 0 coeficientes
  where
    primera _ [] = Nothing
    primera indice (coeficiente : restantes)
      | coeficiente = Just indice
      | otherwise = primera (indice + 1) restantes

reemplazarBool :: Int -> Bool -> [Bool] -> [Bool]
reemplazarBool indice nuevoValor valores =
  [ if posicion == indice then nuevoValor else valores !! posicion
  | posicion <- [0 .. length valores - 1]
  ]

mejorSolucion :: [[Bool]] -> Maybe [Bool]
mejorSolucion [] = Nothing
mejorSolucion (solucion : restantes) = Just (buscar solucion restantes)
  where
    buscar mejor [] = mejor
    buscar mejor (actual : otras)
      | contarManiobras actual < contarManiobras mejor = buscar actual otras
      | otherwise = buscar mejor otras

contarManiobras :: [Bool] -> Int
contarManiobras = length . filter id

posicionesDeLasManiobras :: [Posicion] -> [Bool] -> [Posicion]
posicionesDeLasManiobras variables solucion =
  [ posicion
  | (posicion, True) <- zip variables solucion
  ]