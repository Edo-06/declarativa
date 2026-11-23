module View
  ( showGrid
  , gridToText
  ) where

import qualified Data.Map.Strict as Map

import Grid

gridToText :: Red -> String
gridToText red = unlines
  [ concat [cell (Map.lookup (fila, columna) (casillas red)) | columna <- [0 .. columnas red - 1]]
  | fila <- [0 .. filas red - 1]
  ]
  where
    cell (Just (Just Energizado)) = "E "
    cell (Just (Just Apagado)) = "X "
    cell _ = "--"

showGrid :: Red -> IO ()
showGrid red = putStr (gridToText red)
