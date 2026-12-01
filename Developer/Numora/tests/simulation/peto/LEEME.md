# Peto-Peto por permutación con grupos pequeños (Numora 2.0.0)

Simulación con la que se validó el p de permutación de la prueba de
Peto-Peto para valores censurados (pendientes de Numora, límites conocidos de
la 1.1.0; decisión del 05-10-2026). Se ejecuta desde la raíz del
repositorio:

```
Rscript Developer/Numora/tests/simulation/peto/peto_sim.R           # 2000 réplicas, 6 núcleos; ~23 min
Rscript Developer/Numora/tests/simulation/peto/peto_sim.R 500 4     # réplicas y núcleos
```

Salida: `peto_sim_out.txt`. Cada escenario fija su semilla (20261005 +
100000 × fila) y cada réplica la suya (+ réplica). Usa `cens_peto()` y
`cens_peto_perm()` de la app (con B = 1999 en el Monte Carlo para que dure
minutos; la app usa 9999, y el p (1 + b)/(B + 1) es válido con cualquier B).

## El problema

Hasta la 1.2.1 la prueba de Peto-Peto entre grupos usaba la χ² asintótica
de `survival::survdiff(rho = 1)` sobre la escala invertida. Con 5–12
unidades por grupo esa aproximación no está garantizada, y aquí llega a
0,069 con tres grupos de 5.

## Qué se eligió

Cuando el grupo más pequeño tiene **menos de 15 unidades**
(`CENS_PERM_N_MAX`), el p es el de **permutación de las etiquetas** sobre las
mismas puntuaciones de Peto-Peto (`cens_peto_scores()`, que suman cero): el
estadístico es (N − 1) Σ U_g²/n_g / Σ aᵢ², la χ² de las puntuaciones con su
varianza de permutación (k − 1 gl), y el p, la proporción de repartos con un
estadístico al menos igual.

- **Exacto** con dos grupos cuando hay como mucho 200 000 repartos
  (`CENS_PERM_EXACT_MAX`; dos grupos de 8: 12 870; de 9: 48 620; de 10:
  184 756).
- **Monte Carlo** si no (tres grupos o más, o grupos más grandes): 9999
  permutaciones con la semilla del análisis, p = (1 + b)/(B + 1).

Con 15 unidades o más por grupo se sigue usando la χ² asintótica. Las tablas
dicen cómo se obtuvo cada p (columna «Cálculo del p»), y los métodos lo
explican. Los pares (todos o frente al control) usan la misma regla, cada
uno con sus dos grupos.

## Escenarios y resultados (`peto_sim_out.txt`, 2000 réplicas)

Lognormales (σ = 1), 20 % o 50 % censurado con un límite de detección, dos
al azar o dos según el grupo; 2 o 3 grupos de 5, 8 o 12 unidades; sin
diferencia o con un desplazamiento de 0,8 en la escala log de todos los
grupos menos el primero. Error de Monte Carlo cerca de 0,05: 0,005.

Error de tipo I (prueba global), sin diferencia:

| Grupos | Medida | χ² asintótica (1.2.1) | **Permutación (elegida)** |
|---|---|---|---|
| 2 | rango en las 18 combinaciones | 0,013–0,063 | **0,013–0,058** |
| 3 | rango en las 18 combinaciones | 0,044–0,069 | **0,035–0,056** |
| 3, n = 5, 20 % con un LD | P(rechazo) | 0,069 | **0,051** |
| 3, n = 8, 20 % con dos LD al azar | P(rechazo) | 0,066 | **0,056** |
| 3, n = 5, 20 % con dos LD por grupo | P(rechazo) | 0,066 | **0,047** |
| 3 | pares con Holm: P(algún par significativo) | 0,015–0,057 | **0,011–0,046** |

Potencia (desplazamiento 0,8), ejemplos:

| Grupos y n | Censura | χ² asintótica | **Permutación** |
|---|---|---|---|
| 2 × 5 | 20 %, un LD | 0,210 | **0,149** |
| 2 × 8 | 20 %, un LD | 0,289 | **0,282** |
| 2 × 12 | 20 %, un LD | 0,451 | **0,430** |
| 3 × 5 | 20 %, un LD | 0,204 | **0,184** |
| 3 × 12 | 20 %, un LD | 0,448 | **0,458** |
| 3 × 8 | 20 %, un LD; pares con Holm | 0,299 | **0,253** |

Lectura:

- **La permutación controla el error** en todos los escenarios (máximo
  0,058, dentro del error de Monte Carlo de 0,05), mientras que la χ²
  llega a 0,069 con tres grupos de 5.
- **La potencia baja poco** salvo con dos grupos de 5 (0,21 → 0,15): ahí el
  p exacto solo puede tomar unos pocos valores (252 repartos) y parte de la
  «potencia» de la χ² venía de su error de tipo I por encima de 0,05.
- **Límite conocido.** Cuando el límite de detección depende del grupo
  (dos LD según el grupo, 50 % censurado) las etiquetas ya no son
  intercambiables y la permutación es conservadora (0,013–0,041; la χ²,
  0,013–0,053): la prueba compara las distribuciones tal como se observan,
  y con LD distintos por grupo la censura ya las hace distintas.

## Pruebas

`Developer/Numora/tests/testthat/test-comparaciones.R`: las puntuaciones
suman cero; el p exacto está en (0, 1]; el Monte Carlo lo estima (±0,02),
con el mismo estadístico, es reproducible y no toca la semilla global;
`cens_peto_test()` usa la permutación por debajo de 15 unidades y la χ² de
`cens_peto()` desde 15; `censored_surv_analysis()` dice en `P_method` cómo
se obtuvo cada p. `test-censura-supervivencia.R` sigue comprobando la χ²
frente a NADA y `survdiff`.
