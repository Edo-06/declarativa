module Main (main) where

import Control.Monad (unless)
import Data.Bits (clearBit)
import Data.Maybe (isJust, isNothing)
import System.Exit (exitFailure)

import Display
import Experiments
import Game
import Grid
import Gf2
import Network
import Rng
import Simulation
import Solver
import Strategy
import Types

type Prueba = (String, Bool)

-- Redes de apoyo ------------------------------------------------------

red :: [String] -> Red
red ls = either error id (redDeTexto ls)

completa :: Int -> Int -> Red
completa f c = redCompleta f c Energizado

-- 3x5 con dos huecos, todos los nodos sin energia (solucion de 3 maniobras)
demoRed :: Red
demoRed = red ["xx.x#", "xxxxx", "xx.x#"]

-- 4x4 con un nodo sin energia: sin solucion
sinSolucion :: Red
sinSolucion = escribir (completa 4 4) (0, 0) (Nodo SinEnergia)

-- 3x3 con el nodo central sin energia
centroApagado :: Red
centroApagado = escribir (completa 3 3) (1, 1) (Nodo SinEnergia)

dimNucleo :: Red -> Maybe Int
dimNucleo r = fmap (length . nucleo) (resolver n [ clearBit f n | f <- sistema r ])
  where n = totalNodos r

paramsSim :: Params
paramsSim = Params 0.08 10

simDemo :: [Paso]
simDemo = ejecutarPasos 8 paramsSim optima (completa 4 4) 7

jugar :: Partida -> [Pos] -> Partida
jugar p ms = foldl (\q m -> maybe q id (mover q m)) p ms

partidaDemo :: Partida
partidaDemo = maybe (error "sin solucion") id (nuevaPartida demoRed)

planDemo :: [Pos]
planDemo = maybe [] id (planMinimo demoRed)

nombreOrden :: Orden -> String
nombreOrden (Maniobra (r, c)) = "m " ++ show r ++ " " ++ show c
nombreOrden Deshacer          = "u"
nombreOrden Pista             = "h"
nombreOrden Abandonar         = "q"
nombreOrden Ayuda             = "?"
nombreOrden (Invalida _)      = "invalida"

-- Pruebas -------------------------------------------------------------

pruebas :: [Prueba]
pruebas =
  -- Rng
  [ ("rng: siguiente 1", siguiente 1 == 1103527590)
  , ("rng: siguiente 42", siguiente 42 == 1250496027)
  , ("rng: entre 1 6 42", entre 1 6 42 == (2, 1250496027))
  , ("rng: real01 42", real01 42 == (0.582305908203125, 1250496027))
  , ("rng: entre siempre en rango",
       all (\s -> let (x, _) = entre 3 9 s in x >= 3 && x <= 9) (take 200 (iterate siguiente 7)))
  , ("rng: real01 en [0,1)",
       all (\s -> let (x, _) = real01 s in x >= 0 && x < 1) (take 200 (iterate siguiente 7)))
  -- Grid
  , ("grid: tamano 1x5 valido", tamanoValido 1 5)
  , ("grid: tamano 1x4 no valido", not (tamanoValido 1 4))
  , ("grid: tamano 8x8 valido", tamanoValido 8 8)
  , ("grid: tamano 9x1 no valido", not (tamanoValido 9 1))
  , ("grid: texto demasiado pequeno", either (const True) (const False) (redDeTexto ["#x"]))
  , ("grid: filas desiguales", either (const True) (const False) (redDeTexto ["#####", "####"]))
  , ("grid: caracter invalido", either (const True) (const False) (redDeTexto ["#####", "#####", "##a##"]))
  , ("grid: la demo tiene 13 nodos", length (nodos demoRed) == 13)
  , ("grid: vecinos del centro", vecinos (completa 3 3) (1, 1) == [(0, 1), (1, 2), (2, 1), (1, 0)])
  , ("grid: vecinos de la esquina", vecinos (completa 3 3) (0, 0) == [(0, 1), (1, 0)])
  , ("grid: un hueco no es vecino", vecinos demoRed (0, 1) == [(1, 1), (0, 0)])
  , ("grid: leer fuera de rango", isNothing (leer (completa 3 3) (3, 0)))
  , ("grid: red aleatoria con semilla",
       let (r, s) = redAleatoria 3 4 0.2 0.4 5
       in show r == "x###\n####\nx###\n" && s == 1521040685)
  -- Network
  , ("red: maniobra en el centro",
       show (maniobrar (completa 3 3) (1, 1)) == "#x#\nxxx\n#x#\n")
  , ("red: maniobra en la esquina",
       show (maniobrar (completa 3 3) (0, 0)) == "xx#\nx##\n###\n")
  , ("red: maniobrar dos veces no cambia nada",
       maniobrar (maniobrar demoRed (1, 2)) (1, 2) == demoRed)
  , ("red: las maniobras conmutan",
       maniobrar (maniobrar demoRed (0, 1)) (2, 3) == maniobrar (maniobrar demoRed (2, 3)) (0, 1))
  , ("red: maniobrar un hueco no hace nada", maniobrar demoRed (0, 2) == demoRed)
  , ("red: falla con prob 0",
       let (r, fs, _) = aplicarFallas 0 5 (completa 3 3) in r == completa 3 3 && null fs)
  , ("red: falla con prob 1",
       let (r, fs, _) = aplicarFallas 1 5 (completa 3 3) in contarSinEnergia r == 9 && length fs == 9)
  , ("red: falla con semilla 9, prob 0.3",
       let (r, fs, s) = aplicarFallas 0.3 9 (completa 3 3)
       in fs == [(2, 1)] && s == 1059402982 && sinEnergia r == [(2, 1)])
  , ("red: misma semilla, mismas fallas",
       aplicarFallas 0.3 9 (completa 5 5) == aplicarFallas 0.3 9 (completa 5 5))
  -- Gf2
  , ("gf2: x0 = 1",
       fmap (\s -> (particular s, nucleo s)) (resolver 1 [3]) == Just (1, []))
  , ("gf2: 0 = 1 es incompatible", isNothing (resolver 1 [2]))
  , ("gf2: x0 + x1 = 0 tiene nucleo",
       fmap (\s -> (particular s, nucleo s)) (resolver 2 [3]) == Just (0, [3]))
  , ("gf2: sistema 2x2",
       fmap (\s -> (particular s, nucleo s)) (resolver 2 [5, 3]) == Just (3, []))
  , ("gf2: menorPeso", menorPeso 3 [1] == 2)
  -- Solver
  , ("solver: una ecuacion por nodo", length (sistema demoRed) == totalNodos demoRed)
  , ("solver: minimo de la demo", minimoManiobras demoRed == Just 3)
  , ("solver: el plan restablece la red", restablecida (maniobrarTodas demoRed planDemo))
  , ("solver: 3x3 centro apagado",
       planMinimo centroApagado == Just [(0, 1), (1, 0), (1, 1), (1, 2), (2, 1)])
  , ("solver: nucleo 3x3", dimNucleo (completa 3 3) == Just 0)
  , ("solver: nucleo 4x4", dimNucleo (completa 4 4) == Just 4)
  , ("solver: nucleo 5x5", dimNucleo (completa 5 5) == Just 2)
  , ("solver: 4x4 con un nodo apagado no tiene solucion", not (resoluble sinSolucion))
  , ("solver: la irresolubilidad no cambia al maniobrar",
       not (resoluble (maniobrar sinSolucion (2, 2))))
  , ("solver: la resolubilidad no cambia al maniobrar", resoluble (maniobrar demoRed (1, 1)))
  , ("solver: tras la pista el minimo baja en uno",
       minimoManiobras (maniobrar demoRed (0, 1)) == Just 2)
  , ("solver: pista de la demo", pista demoRed == Just (0, 1))
  , ("solver: exhaustivo coincide en 3x3",
       fmap length (exhaustivo centroApagado) == fmap length (planMinimo centroApagado))
  , ("solver: exhaustivo coincide en la demo",
       fmap length (exhaustivo demoRed) == Just 3)
  , ("solver: combinaciones",
       combinaciones 2 [1, 2, 3, 4 :: Int] == [[1, 2], [1, 3], [1, 4], [2, 3], [2, 4], [3, 4]])
  , ("solver: verificacion 3x3 con 100 redes",
       let v = verificar 3 3 100 1 in vCoinciden v == 100 && vResolubles v == 88)
  -- Strategy
  , ("estrategia: hay cuatro", length estrategias == 4)
  , ("estrategia: sin operador", sinOperador 5 demoRed == (Nothing, 5))
  , ("estrategia: voraz", voraz 0 demoRed == (Just (1, 1), 0))
  , ("estrategia: optima", optima 0 demoRed == (Just (0, 1), 0))
  , ("estrategia: optima en red restablecida", fst (optima 0 (completa 3 3)) == Nothing)
  , ("estrategia: aleatoria en red restablecida", fst (aleatoria 0 (completa 3 3)) == Nothing)
  , ("estrategia: aleatoria elige un nodo sin energia",
       maybe False (`elem` sinEnergia demoRed) (fst (aleatoria 3 demoRed)))
  , ("estrategia: optima sin solucion cae en voraz",
       fst (optima 0 sinSolucion) == fst (voraz 0 sinSolucion))
  -- Simulation
  , ("sim: fallos por paso", map (length . fallos) simDemo == [0, 2, 1, 1, 0, 1, 2, 2, 0])
  , ("sim: maniobras acumuladas", acumuladas (last simDemo) == 8)
  , ("sim: semilla final", semillaActual (last simDemo) == 683416215)
  , ("sim: n pasos son n+1 elementos", length (ejecutarPasos 5 paramsSim optima (completa 4 4) 7) == 6)
  , ("sim: secuencia infinita y perezosa",
       numPaso (simulacion paramsSim sinOperador (completa 4 4) 1 !! 200) == 200)
  , ("sim: determinismo",
       map (show . redActual) (ejecutarPasos 20 paramsSim voraz (completa 4 4) 3)
         == map (show . redActual) (ejecutarPasos 20 paramsSim voraz (completa 4 4) 3))
  , ("sim: sin fallas no hay nada que hacer",
       acumuladas (last (ejecutarPasos 10 (Params 0 10) optima (completa 4 4) 1)) == 0)
  , ("sim: resumen",
       let m = resumir simDemo
       in mediaSinEnergia m == 2.0 && maxSinEnergia m == 4 && totalManiobras m == 8
            && totalFallos m == 9 && pasosRestablecida m == 2 && pasosTotales m == 8)
  , ("sim: ensayo 5x5 optima semilla 42",
       let m = ensayo (Params 0.05 10) optima (completa 5 5) 30 42
       in mediaSinEnergia m == 2.5 && maxSinEnergia m == 8 && totalManiobras m == 53
            && totalFallos m == 29 && pasosRestablecida m == 8)
  -- Experiments
  , ("exp: media de la estrategia optima",
       fmap (decimales 2 . pMedia)
            (lookup "optima" (comparar (Params 0.05 10) (completa 5 5) 30 (take 10 (iterate siguiente 1))))
         == Just "2.58")
  , ("exp: barrido ignora tamanos no validos",
       length (barridoTamano paramsSim sinOperador 3 [1] [(1, 2), (3, 3)]) == 1)
  -- Game
  , ("juego: minimo de la partida demo", optimo partidaDemo == 3)
  , ("juego: sin solucion", isNothing (nuevaPartida sinSolucion))
  , ("juego: terminar con el plan minimo da 100",
       let p = jugar partidaDemo planDemo in terminada p && puntuar p == 100)
  , ("juego: una pista cuesta 5 puntos",
       let (_, p1) = pedirPista partidaDemo
           p2 = jugar p1 planDemo
       in pistasUsadas p1 == 1 && puntuar p2 == 95)
  , ("juego: maniobras de mas bajan la nota",
       let p = jugar partidaDemo (planDemo ++ [(0, 0), (0, 0)]) in terminada p && puntuar p == 60)
  , ("juego: deshacer vuelve al estado anterior",
       redJuego (deshacer (jugar partidaDemo [(1, 1)])) == demoRed)
  , ("juego: deshacer sin jugadas no hace nada", redJuego (deshacer partidaDemo) == demoRed)
  , ("juego: no se puede maniobrar un hueco", isNothing (mover partidaDemo (0, 2)))
  , ("juego: la pista es del plan minimo", fst (pedirPista partidaDemo) == Just (0, 1))
  , ("juego: ronda con semilla 3",
       let (r, s) = generarRonda 4 4 0.1 3
       in show r == "xx#x\nxx##\n###x\n..##\n" && s == 1525238583 && minimoManiobras r == Just 5)
  , ("juego: las rondas siempre tienen solucion",
       and [ let (r, _) = generarRonda 4 4 0.1 s in resoluble r && not (restablecida r) | s <- [1 .. 30] ])
  , ("juego: leer ordenes",
       map (nombreOrden . leerOrden) ["m 2 3", "u", "h", "q", "?", "m x 1", "otra"]
         == ["m 1 2", "u", "h", "q", "?", "invalida", "invalida"])
  , ("juego: nueva partida valida", isJust (nuevaPartida demoRed))
  -- Display
  , ("texto: decimales", map (uncurry decimales) [(2, 3.14159), (1, 2.25), (0, 2.5), (2, 0.05)]
                          == ["3.14", "2.2", "2", "0.05"])
  , ("texto: rellenar", rellenarIzq 4 "7" == "   7" && rellenarDer 4 "7" == "7   ")
  , ("texto: posiciones", posTexto (0, 1) == "(1,2)" && listaPos [] == "-")
  , ("texto: dibujar",
       dibujar (completa 3 3) == "    1 2 3\n  1 # # #\n  2 # # #\n  3 # # #\n")
  ]

main :: IO ()
main = do
  mapM_ (\(nombre, ok) -> putStrLn ((if ok then "[ok]    " else "[FALLA] ") ++ nombre)) pruebas
  let fallidas = [ n | (n, False) <- pruebas ]
  putStrLn (show (length pruebas - length fallidas) ++ " de " ++ show (length pruebas)
              ++ " pruebas correctas")
  unless (null fallidas) exitFailure
