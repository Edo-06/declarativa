module Display
  ( rellenarIzq, rellenarDer, decimales, posTexto, listaPos
  , dibujar, mostrarPaso, tablaSimulacion, tablaPromedios, textoVerificacion
  ) where

import Data.List (intercalate, intersperse)

import Network (contarSinEnergia, sinEnergia)
import Types

rellenarIzq :: Int -> String -> String
rellenarIzq n s = replicate (n - length s) ' ' ++ s

rellenarDer :: Int -> String -> String
rellenarDer n s = s ++ replicate (n - length s) ' '

-- | Numero con d decimales (solo ASCII).
decimales :: Int -> Double -> String
decimales d x = signo ++ show entera ++ (if d > 0 then "." ++ ceros (show frac) else "")
  where
    m :: Integer
    m      = 10 ^ d
    n      = round (x * fromIntegral m) :: Integer
    signo  = if n < 0 then "-" else ""
    (entera, frac) = abs n `divMod` m
    ceros t = replicate (d - length t) '0' ++ t

-- | Posicion en texto, 1-indexada: (fila,columna).
posTexto :: Pos -> String
posTexto (r, c) = "(" ++ show (r + 1) ++ "," ++ show (c + 1) ++ ")"

listaPos :: [Pos] -> String
listaPos [] = "-"
listaPos ps = unwords (map posTexto ps)

-- | Dibuja la red con numeros de fila y columna.
dibujar :: Red -> String
dibujar red = unlines (cabecera : zipWith fila [1 :: Int ..] (casillas red))
  where
    cabecera = "    " ++ unwords (map show [1 .. columnas red])
    fila n cs = rellenarIzq 3 (show n) ++ " " ++ intersperse ' ' (map simbolo cs)

-- | Un paso con su red dibujada.
mostrarPaso :: Paso -> String
mostrarPaso p = unlines
  [ "Paso " ++ show (numPaso p) ++ "  fallos: " ++ listaPos (fallos p)
      ++ "  maniobras: " ++ listaPos (maniobras p)
  , dibujar (redActual p)
  ]

cabeceraTabla :: String
cabeceraTabla = intercalate " | "
  [ rellenarIzq 4 "paso", rellenarIzq 6 "caidos", rellenarIzq 5 "antes"
  , rellenarIzq 7 "despues", rellenarIzq 5 "acum", rellenarDer 24 "maniobras"
  , "sin energia" ]

filaTabla :: Paso -> String
filaTabla p = intercalate " | "
  [ rellenarIzq 4 (show (numPaso p))
  , rellenarIzq 6 (show (length (fallos p)))
  , rellenarIzq 5 (show (muertosTrasFallas p))
  , rellenarIzq 7 (show (contarSinEnergia (redActual p)))
  , rellenarIzq 5 (show (acumuladas p))
  , rellenarDer 24 (listaPos (maniobras p))
  , listaPos (sinEnergia (redActual p)) ]

-- | Tabla de la simulacion: nodos sin energia y maniobras acumuladas por paso.
tablaSimulacion :: [Paso] -> String
tablaSimulacion ps = unlines (cabeceraTabla : map filaTabla ps)

-- | Tabla de promedios (comparaciones y barridos).
tablaPromedios :: String -> [(String, Promedio)] -> String
tablaPromedios titulo filasP = unlines (cab : map fila filasP)
  where
    cab = intercalate " | "
      [ rellenarDer 14 titulo, rellenarIzq 8 "media", rellenarIzq 6 "max"
      , rellenarIzq 10 "maniobras", rellenarIzq 8 "fallos", rellenarIzq 8 "restab" ]
    fila (nombre, p) = intercalate " | "
      [ rellenarDer 14 nombre
      , rellenarIzq 8 (decimales 2 (pMedia p))
      , rellenarIzq 6 (decimales 1 (pMax p))
      , rellenarIzq 10 (decimales 1 (pManiobras p))
      , rellenarIzq 8 (decimales 1 (pFallos p))
      , rellenarIzq 8 (decimales 1 (pRestab p)) ]

textoVerificacion :: Verificacion -> String
textoVerificacion v =
  "Verificacion " ++ show (vFilas v) ++ "x" ++ show (vColumnas v)
    ++ ": casos=" ++ show (vCasos v)
    ++ " resolubles=" ++ show (vResolubles v)
    ++ " irresolubles=" ++ show (vCasos v - vResolubles v)
    ++ " coinciden=" ++ show (vCoinciden v) ++ "/" ++ show (vCasos v)
