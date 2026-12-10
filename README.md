# apagon-haskell

Simulador de una red eléctrica con fallas y apagones, escrito en Haskell. Incluye un modo jugable: la red se cae y hay que restablecerla con la menor cantidad posible de maniobras.

## Características

- Redes sobre rejillas desde 1×5 hasta 8×8, con celdas sin nodo.
- Fallas aleatorias en cada paso de tiempo, reproducibles mediante semilla.
- Cuatro estrategias de operador automático.
- Cálculo del plan mínimo de maniobras con eliminación de Gauss-Jordan sobre GF(2).
- Modo juego con pistas, deshacer y puntuación.
- Experimentos: comparación de estrategias y barridos por probabilidad de falla o tamaño de red.
- Solo depende de la librería `base`.

## Cómo funciona

Cada nodo está energizado (`#`) o sin energía (`x`), y las celdas sin nodo se muestran como `.`. Cada nodo se conecta con sus vecinos de arriba, derecha, abajo e izquierda.

**Maniobrar un nodo cambia su estado y el de sus vecinos.** En cada paso fallan algunos nodos al azar y un operador (el usuario o una estrategia) maniobra para restablecer el servicio.

```
Antes:                   Después de (1,2) (2,4) (3,1):

    1 2 3 4 5                1 2 3 4 5
  1 x x . x #              1 # # . # #
  2 x x x x x              2 # # # # #
  3 x x . x #              3 # # . # #
```

## Instalación y ejecución

Requisitos: [GHC y cabal](https://www.haskell.org/ghcup/).

Desde la carpeta del proyecto:

```bash
cabal build                          # compila
cabal run apagon-haskell             # menú interactivo
cabal run apagon-haskell -- --demo   # demostración
cabal test                           # 85 pruebas automáticas
```

La salida del programa usa solo ASCII para que se vea bien en la consola de Windows.

## Menú

| Opción | Descripción |
|---|---|
| 1 | Crear o cargar una red (escrita a mano, aleatoria o completa) |
| 2 | Cambiar parámetros: probabilidad de falla, maniobras por paso, semilla |
| 3 | Simular N pasos con una estrategia |
| 4 | Jugar una ronda aleatoria o con la red actual |
| 5 | Comparar estrategias |
| 6 | Barrido de probabilidad de falla o tamaño de red |
| 7 | Verificar el solucionador contra la búsqueda exhaustiva (hasta 12 celdas) |
| 8 | Ver la red actual y su plan mínimo |
| 9 | Ayuda |
| 0 | Salir |

## Modo juego

| Orden | Acción |
|---|---|
| `m F C` | Maniobra el nodo en la fila F, columna C (desde 1) |
| `u` | Deshace la última maniobra |
| `h` | Pide una pista (resta 5 puntos) |
| `?` | Muestra la ayuda |
| `q` | Abandona la partida |

La puntuación es `100 * mínimo / max(mínimo, maniobras)`, menos 5 por cada pista, sin bajar de 0. El mínimo se revela al terminar.

## Algoritmo del plan mínimo

Sea `x_i = 1` si se maniobra el nodo `i`. Como dos maniobras sobre el mismo nodo se cancelan, basta con maniobrar cada uno a lo sumo una vez. Cada nodo debe cumplir:

```
x_i + Σ x_j (vecinos j de i) = d_i   (mod 2)
```

donde `d_i = 1` si el nodo está sin energía. El resultado es un sistema lineal sobre GF(2):

1. Se reduce con Gauss-Jordan recursivo, representando cada ecuación como un `Integer` usado como vector de bits.
2. Si aparece una fila `0 = 1`, la red no se puede restablecer.
3. Si hay solución, se recorren las combinaciones con el núcleo y se elige la de menos maniobras.

La búsqueda exhaustiva (`Solver.exhaustivo`) permite verificar el resultado en redes pequeñas.

## Estrategias

Cada estrategia es una función que se pasa al simulador:

```haskell
type Estrategia = Semilla -> Red -> (Maybe Pos, Semilla)
```

| Estrategia | Comportamiento |
|---|---|
| Sin operador | No hace nada |
| Aleatoria | Maniobra un nodo sin energía elegido al azar |
| Voraz | Elige la maniobra que más reduce los nodos sin energía; si ninguna reduce, no actúa |
| Óptima | Sigue el plan mínimo; si no hay solución, usa la voraz |

## Resultados

Comparación en una red 5×5, con probabilidad de falla 0.05, 30 pasos y 10 semillas:

| Estrategia | Media sin energía | Máximo | Maniobras | Fallos | Pasos restablecidos |
|---|---|---|---|---|---|
| Sin operador | 13.02 | 22.0 | 0.0 | 22.0 | 1.2 |
| Aleatoria | 9.56 | 14.8 | 288.0 | 24.7 | 1.2 |
| Voraz | 4.61 | 7.3 | 17.3 | 30.2 | 1.2 |
| Óptima | 2.58 | 6.6 | 60.2 | 33.7 | 6.8 |

La estrategia óptima deja menos nodos sin energía que las demás. Es óptima en cada paso, no a lo largo de toda la simulación.

## Estructura del proyecto

```
app/Main.hs        punto de entrada
src/               módulos
test/Pruebas.hs    pruebas
```

| Módulo | Responsabilidad |
|---|---|
| `Types` | Tipos del dominio |
| `Rng` | Generador congruencial de números aleatorios |
| `Grid` | Creación de redes y vecindad |
| `Network` | Maniobras y fallas |
| `Gf2` | Eliminación de Gauss-Jordan sobre GF(2) |
| `Solver` | Plan mínimo, pistas y búsqueda exhaustiva |
| `Strategy` | Estrategias del operador |
| `Simulation` | Simulación paso a paso y métricas |
| `Experiments` | Comparaciones, barridos y verificación |
| `Display` | Salida en texto |
| `Game` | Lógica del modo juego |
| `Interface` | Menú y demostración |

## Conceptos de programación declarativa

- Tipos algebraicos y registros.
- Funciones puras: la misma red con la misma semilla produce la misma simulación.
- Estado del generador aleatorio pasado explícitamente.
- Recursión en la eliminación gaussiana y la búsqueda de soluciones.
- Evaluación perezosa: la simulación es una secuencia infinita construida con `iterate`.
- Funciones de orden superior, listas por comprensión y composición.

## Limitaciones

- Las fallas solo apagan nodos; no hay reparaciones espontáneas.
- Con pocas maniobras por paso, algunos nodos pueden quedar apagados un tiempo.
- La búsqueda exhaustiva es exponencial y solo sirve para redes pequeñas.