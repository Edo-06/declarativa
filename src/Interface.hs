module Interface (menu, demo) where

import System.Exit (exitSuccess)
import System.IO (hFlush, isEOF, stdout)

import Display
import qualified Experiments as E
import Game
import Grid
import Network
import Rng (siguiente)
import Simulation (ejecutarPasos)
import Solver
import Strategy (estrategias)
import Types

-- | Configuracion de la sesion: red actual, semilla y parametros.
data Config = Config
  { cfgRed     :: Red
  , cfgSemilla :: Semilla
  , cfgParams  :: Params
  }

configInicial :: Config
configInicial = Config (E.redExperimento 5 5) 42 (Params 0.05 10)

------------------------------------------------------------------------
-- Entrada

preguntar :: String -> IO String
preguntar txt = do
  putStr txt
  hFlush stdout
  fin <- isEOF
  if fin then exitSuccess else getLine

-- | Pregunta un valor; si se deja vacio (o es invalido) se usa el defecto.
preguntarCon :: String -> a -> (String -> Maybe a) -> IO a
preguntarCon txt defecto lector = do
  t <- preguntar txt
  case words t of
    [] -> return defecto
    ws -> case lector (unwords ws) of
      Just v  -> return v
      Nothing -> do
        putStrLn "Valor no valido, se usa el valor por defecto."
        return defecto

leerDouble :: String -> Maybe Double
leerDouble s = case reads s of
  [(x, "")] -> Just x
  _         -> Nothing

elegirEstrategia :: IO (String, Estrategia)
elegirEstrategia = do
  putStr (unlines [ "  " ++ show i ++ ") " ++ n | (i, (n, _)) <- zip [1 :: Int ..] estrategias ])
  i <- preguntarCon "Estrategia [4]: " 4 leerInt
  return (if i >= 1 && i <= length estrategias then estrategias !! (i - 1) else last estrategias)

------------------------------------------------------------------------
-- Menu principal

textoMenu :: String
textoMenu = unlines
  [ ""
  , "=== Simulador de red electrica ==="
  , " 1) Crear o cargar una red"
  , " 2) Cambiar parametros (probabilidad de falla, maniobras por paso, semilla)"
  , " 3) Simular N pasos"
  , " 4) Jugar"
  , " 5) Comparar estrategias"
  , " 6) Barrido (probabilidad de falla o tamano)"
  , " 7) Verificar el solucionador contra busqueda exhaustiva"
  , " 8) Ver la red actual y su plan minimo"
  , " 9) Ayuda"
  , " 0) Salir"
  ]

menu :: IO ()
menu = bucle configInicial

bucle :: Config -> IO ()
bucle cfg = do
  putStr textoMenu
  op <- preguntar "Opcion: "
  case words op of
    ["1"] -> menuCrear cfg >>= bucle
    ["2"] -> menuParametros cfg >>= bucle
    ["3"] -> menuSimular cfg >> bucle cfg
    ["4"] -> menuJugar cfg >>= bucle
    ["5"] -> menuComparar cfg >> bucle cfg
    ["6"] -> menuBarrido cfg >> bucle cfg
    ["7"] -> menuVerificar cfg >> bucle cfg
    ["8"] -> menuVer cfg >> bucle cfg
    ["9"] -> putStrLn ayuda >> bucle cfg
    ["0"] -> putStrLn "Hasta luego."
    _     -> putStrLn "Opcion no valida." >> bucle cfg

ayuda :: String
ayuda = unlines
  [ "La red es una rejilla de nodos (de 1x5 hasta 8x8). Simbolos:"
  , "  #  nodo con energia     x  nodo sin energia     .  celda sin nodo"
  , "Maniobrar un nodo cambia su estado y el de sus vecinos (arriba, abajo,"
  , "izquierda, derecha). En cada paso fallan nodos al azar y el operador"
  , "(una estrategia) maniobra para restablecer el servicio."
  , "Ordenes del modo juego:  m F C (maniobrar fila F columna C),"
  , "  u (deshacer), h (pista), ? (ayuda), q (abandonar)."
  , "Puntos = 100 * minimo / max(minimo, tus maniobras) - 5 por pista."
  ]

------------------------------------------------------------------------
-- 1) Crear red

menuCrear :: Config -> IO Config
menuCrear cfg = do
  putStrLn "  1) Escribir la red a mano   2) Aleatoria   3) Completa y energizada"
  o <- preguntarCon "Modo [3]: " (3 :: Int) leerInt
  case o of
    1 -> do
      putStrLn "Escribe las filas con # (energizado), x (sin energia) y . (sin nodo)."
      putStrLn "Termina con una linea vacia."
      ls <- leerFilas
      case redDeTexto ls of
        Left err -> putStrLn ("Error: " ++ err) >> return cfg
        Right r  -> putStr (dibujar r) >> return cfg { cfgRed = r }
    2 -> do
      (f, c) <- pedirTamano
      pv <- preguntarCon "Probabilidad de celda vacia [0.1]: " 0.1 leerDouble
      pa <- preguntarCon "Probabilidad de nodo sin energia [0.3]: " 0.3 leerDouble
      let (r, s') = redAleatoria f c pv pa (cfgSemilla cfg)
      putStr (dibujar r)
      return cfg { cfgRed = r, cfgSemilla = s' }
    _ -> do
      (f, c) <- pedirTamano
      let r = E.redExperimento f c
      putStr (dibujar r)
      return cfg { cfgRed = r }

leerFilas :: IO [String]
leerFilas = do
  l <- preguntar "> "
  if null (words l)
    then return []
    else do
      resto <- leerFilas
      return (filter (/= ' ') l : resto)

-- | Pide un tamano valido (si no lo es, usa 5x5).
pedirTamano :: IO (Int, Int)
pedirTamano = do
  f <- preguntarCon "Filas [5]: " 5 leerInt
  c <- preguntarCon "Columnas [5]: " 5 leerInt
  if tamanoValido f c
    then return (f, c)
    else do
      putStrLn "Tamano fuera del rango 1x5 .. 8x8; se usa 5x5."
      return (5, 5)

------------------------------------------------------------------------
-- 2) Parametros

menuParametros :: Config -> IO Config
menuParametros cfg = do
  let Params pf mm = cfgParams cfg
  pf' <- preguntarCon ("Probabilidad de falla [" ++ show pf ++ "]: ") pf leerDouble
  mm' <- preguntarCon ("Maniobras maximas por paso [" ++ show mm ++ "]: ") mm leerInt
  s'  <- preguntarCon ("Semilla [" ++ show (cfgSemilla cfg) ++ "]: ") (cfgSemilla cfg) leerInt
  return cfg { cfgParams = Params (max 0 (min 1 pf')) (max 0 mm'), cfgSemilla = s' }

------------------------------------------------------------------------
-- 3) Simular

menuSimular :: Config -> IO ()
menuSimular cfg = do
  n <- preguntarCon "Pasos [10]: " 10 leerInt
  (nombre, est) <- elegirEstrategia
  let ps = ejecutarPasos (max 0 n) (cfgParams cfg) est (cfgRed cfg) (cfgSemilla cfg)
  putStrLn ("Estrategia: " ++ nombre)
  if length ps <= 13 then putStr (concatMap mostrarPaso ps) else return ()
  putStr (tablaSimulacion ps)

------------------------------------------------------------------------
-- 4) Jugar

menuJugar :: Config -> IO Config
menuJugar cfg = do
  putStrLn "  1) Ronda aleatoria   2) Usar la red actual"
  o <- preguntarCon "Modo [1]: " (1 :: Int) leerInt
  (red, s') <-
    if o == 2
      then return (cfgRed cfg, cfgSemilla cfg)
      else do
        (f, c) <- pedirTamano
        return (generarRonda f c 0.1 (cfgSemilla cfg))
  case nuevaPartida red of
    Nothing -> putStrLn "Esa red no tiene solucion: ninguna combinacion de maniobras la restablece."
    Just p
      | terminada p -> putStrLn "La red ya esta energizada; no hay nada que jugar."
      | otherwise   -> putStrLn "Restablece la red. Escribe ? para ver las ordenes." >> bucleJuego p
  return cfg { cfgSemilla = s' }

bucleJuego :: Partida -> IO ()
bucleJuego p = do
  putStr (dibujar (redJuego p))
  putStrLn ("Sin energia: " ++ listaPos (sinEnergia (redJuego p))
            ++ "   maniobras: " ++ show (length (jugadas p)))
  if terminada p
    then putStrLn (resultado p)
    else do
      l <- preguntar "juego> "
      case leerOrden l of
        Maniobra pos -> case mover p pos of
          Nothing -> putStrLn "Esa posicion no es un nodo." >> bucleJuego p
          Just p' -> bucleJuego p'
        Deshacer  -> bucleJuego (deshacer p)
        Pista     -> do
          let (h, p') = pedirPista p
          putStrLn (maybe "No hay pista disponible." (\q -> "Pista: maniobra " ++ posTexto q) h)
          bucleJuego p'
        Abandonar -> putStrLn ("Abandonas. El minimo era " ++ show (optimo p) ++ " maniobras.")
        Ayuda     -> putStrLn ayuda >> bucleJuego p
        Invalida t -> putStrLn ("Orden no reconocida: " ++ t) >> bucleJuego p

resultado :: Partida -> String
resultado p =
  "Red restablecida en " ++ show (length (jugadas p)) ++ " maniobras (minimo "
    ++ show (optimo p) ++ "), pistas: " ++ show (pistasUsadas p)
    ++ ". Puntos: " ++ show (puntuar p) ++ "/100"

------------------------------------------------------------------------
-- 5) y 6) Experimentos

semillasDesde :: Int -> Semilla -> [Semilla]
semillasDesde k s = take k (iterate siguiente s)

menuComparar :: Config -> IO ()
menuComparar cfg = do
  n <- preguntarCon "Pasos por corrida [30]: " 30 leerInt
  k <- preguntarCon "Numero de semillas [10]: " 10 leerInt
  putStr (tablaPromedios "estrategia"
            (E.comparar (cfgParams cfg) (cfgRed cfg) n (semillasDesde k (cfgSemilla cfg))))

menuBarrido :: Config -> IO ()
menuBarrido cfg = do
  putStrLn "  1) Probabilidad de falla   2) Tamano de la red"
  o <- preguntarCon "Barrido [1]: " (1 :: Int) leerInt
  (_, est) <- elegirEstrategia
  n <- preguntarCon "Pasos por corrida [30]: " 30 leerInt
  k <- preguntarCon "Numero de semillas [10]: " 10 leerInt
  let semillas = semillasDesde k (cfgSemilla cfg)
      params   = cfgParams cfg
  if o == 2
    then putStr (tablaPromedios "tamano"
           [ (show f ++ "x" ++ show c, p)
           | ((f, c), p) <- E.barridoTamano params est n semillas
                              [(1, 5), (3, 3), (4, 4), (5, 5), (6, 6), (8, 8)] ])
    else putStr (tablaPromedios "prob. falla"
           [ (decimales 2 q, p)
           | (q, p) <- E.barridoFalla est (maniobrasMax params) (cfgRed cfg) n semillas
                         [0.01, 0.02, 0.05, 0.1, 0.2] ])

menuVerificar :: Config -> IO ()
menuVerificar cfg = do
  f <- preguntarCon "Filas [3]: " 3 leerInt
  c <- preguntarCon "Columnas [3]: " 3 leerInt
  k <- preguntarCon "Casos [100]: " 100 leerInt
  if tamanoValido f c && f * c <= 12
    then putStrLn (textoVerificacion (E.verificar f c k (cfgSemilla cfg)))
    else putStrLn "Para la busqueda exhaustiva usa tamanos validos de hasta 12 celdas."

------------------------------------------------------------------------
-- 8) Ver red y plan

menuVer :: Config -> IO ()
menuVer cfg = do
  let red = cfgRed cfg
  putStr (dibujar red)
  putStrLn ("Nodos: " ++ show (totalNodos red) ++ "  sin energia: " ++ listaPos (sinEnergia red))
  putStrLn (case planMinimo red of
    Nothing -> "Sin solucion: ninguna combinacion de maniobras restablece la red."
    Just pl -> "Plan minimo (" ++ show (length pl) ++ " maniobras): " ++ listaPos pl)

------------------------------------------------------------------------
-- Demostracion no interactiva (--demo)

demo :: IO ()
demo = do
  putStrLn "== 1. Una red con nodos sin energia y su plan minimo =="
  case redDeTexto demoRed of
    Left err -> putStrLn ("Error: " ++ err)
    Right r  -> do
      putStr (dibujar r)
      case planMinimo r of
        Nothing -> putStrLn "Sin solucion."
        Just pl -> do
          putStrLn ("Plan minimo (" ++ show (length pl) ++ " maniobras): " ++ listaPos pl)
          putStrLn "Red tras aplicar el plan:"
          putStr (dibujar (maniobrarTodas r pl))
  putStrLn ""
  putStrLn "== 2. Simulacion 4x4, 8 pasos, p=0.08, estrategia optima, semilla 7 =="
  let ps = ejecutarPasos 8 (Params 0.08 10) (snd (estrategias !! 3)) (E.redExperimento 4 4) 7
  putStr (tablaSimulacion ps)
  putStrLn ""
  putStrLn "== 3. Comparacion de estrategias: 5x5, p=0.05, 30 pasos, 10 semillas =="
  putStr (tablaPromedios "estrategia"
            (E.comparar (Params 0.05 10) (E.redExperimento 5 5) 30 (semillasDesde 10 1)))
  putStrLn ""
  putStrLn "== 4. Verificacion del solucionador (3x3, 100 casos) =="
  putStrLn (textoVerificacion (E.verificar 3 3 100 1))

demoRed :: [String]
demoRed = ["xx.x#", "xxxxx", "xx.x#"]
