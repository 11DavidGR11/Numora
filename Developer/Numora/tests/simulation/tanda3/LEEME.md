# Tanda 3 · calibración de N20 (censurados) y N22 (potencia)

`tanda3_sim.R` usa el código de la app (`Numora/R`) en paralelo, con `parallel::makeCluster` y hasta 24 núcleos. Escribe su resultado en `tanda3_sim_out.txt`. Tarda unos 2–3 minutos.

```
Rscript Developer/Numora/tests/simulation/tanda3/tanda3_sim.R
```

## A. Peto-Peto con valores censurados

- **Datos simulados.** Lognormales, con 2 o 3 grupos de 5, 8 o 15 unidades, y un 20 % o un 50 % de censura.
- **Escenarios de límites.** Hay tres:
  - un único LD;
  - dos LD asignados al azar;
  - dos LD distintos según el grupo.
- **Tamaño.** 4000 réplicas por escenario, así que el error de Monte Carlo es 0,0034.

**Error de tipo I (desplazamiento 0).**

- La mayoría de los escenarios dan entre 0,045 y 0,06.
- **Ligeramente liberal** (0,061–0,066) con 3 grupos de 5 u 8 unidades. Es la χ² asintótica de `survdiff` con muestras pequeñas.
- **Conservador** (0,011 y 0,032) con 2 grupos de 5–8 unidades, el 50 % censurado y límites distintos por grupo. En ese caso los censurados de un grupo no se pueden ordenar frente a los del otro.
- Con 15 por grupo todos los escenarios están en 0,045–0,056.

**Potencia (desplazamiento 0,8 en escala log).**

- Es parecida con uno o dos límites.
- Baja con el 50 % de censura y con límites distintos por grupo, como cabe esperar.

## B. Media de Kaplan-Meier y mediana de un grupo

- **Mediana.** Es el resumen fiable. Con el 50 % censurado, la mediana queda a menudo por debajo del menor valor medido, y entonces se informa como «< x», no como número.
- **Media de Kaplan-Meier.** Sesgada al alza cuando el valor más bajo es censurado: ahí es una cota superior y se marca con «≤».
- **Intervalo t de la media.** Cubre poco con n pequeño: 0,83 con n = 8 y 0,88–0,90 con n = 15–30 y un 20 % censurado.

Por eso Numora presenta la mediana como el resumen recomendado y avisa cuando la media es una cota.

## C. `power_plan()` en los diseños simulados

Se planifica con `nsim = 2000` y semilla 1234. El n obtenido se comprueba con 10 000 réplicas nuevas.

- **Primera versión.** Usaba una sola semilla y daba un n algo corto para Welch: 0,784 y 0,788 de potencia con datos nuevos. La semilla 1234 tenía suerte (+2 errores de Monte Carlo), y los números aleatorios comunes llevan esa suerte a todos los n.
- **Corrección.** n se confirma con una segunda tanda independiente (semilla + 1) y se exige que la media de ambas alcance la potencia deseada.
- **Resultado.** Ahora la potencia con datos nuevos está entre 0,797 y 0,822 en los siete diseños, todos compatibles con ≥ 0,80. El n − 1 no llega.
