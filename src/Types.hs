module Types
  ( Semilla, Pos, Estado (..), Casilla (..), Red (..), simbolo
  , Params (..), Estrategia, Paso (..)
  , Metricas (..), Promedio (..), Verificacion (..)
  ) where

-- | Estado del generador pseudoaleatorio (se pasa de funcion en funcion).
type Semilla = Int

-- | Posicion (fila, columna), 0-indexada.
type Pos = (Int, Int)

data Estado = Energizado | SinEnergia
  deriving (Eq, Show)

-- | Una celda de la rejilla: vacia o con un nodo.
data Casilla = Vacia | Nodo Estado
  deriving (Eq, Show)

-- | La red: una rejilla de filas x columnas. Los nodos conectan con sus
-- vecinos existentes (arriba, derecha, abajo, izquierda).
data Red = Red
  { filas    :: !Int
  , columnas :: !Int
  , casillas :: [[Casilla]]
  } deriving (Eq)

simbolo :: Casilla -> Char
simbolo Vacia              = '.'
simbolo (Nodo Energizado)  = '#'
simbolo (Nodo SinEnergia)  = 'x'

instance Show Red where
  show = unlines . map (map simbolo) . casillas

-- | Parametros de la simulacion.
data Params = Params
  { probFalla    :: Double  -- ^ probabilidad de falla por nodo y paso
  , maniobrasMax :: Int     -- ^ maniobras maximas del operador por paso
  } deriving (Show)

-- | Una estrategia decide una maniobra (o ninguna) y devuelve la nueva semilla.
type Estrategia = Semilla -> Red -> (Maybe Pos, Semilla)

-- | Un instante de la simulacion.
data Paso = Paso
  { numPaso           :: Int
  , redActual         :: Red
  , fallos            :: [Pos]   -- ^ nodos que fallaron en este paso
  , maniobras         :: [Pos]   -- ^ maniobras del operador en este paso
  , acumuladas        :: Int     -- ^ maniobras acumuladas hasta este paso
  , semillaActual     :: Semilla
  , muertosTrasFallas :: Int     -- ^ nodos sin energia antes de maniobrar
  }

data Metricas = Metricas
  { mediaSinEnergia   :: Double
  , maxSinEnergia     :: Int
  , totalManiobras    :: Int
  , totalFallos       :: Int
  , pasosRestablecida :: Int
  , pasosTotales      :: Int
  } deriving (Show)

data Promedio = Promedio
  { pMedia     :: Double
  , pMax       :: Double
  , pManiobras :: Double
  , pFallos    :: Double
  , pRestab    :: Double
  } deriving (Show)

data Verificacion = Verificacion
  { vFilas       :: Int
  , vColumnas    :: Int
  , vCasos       :: Int
  , vResolubles  :: Int
  , vCoinciden   :: Int
  } deriving (Show)
