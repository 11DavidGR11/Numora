# Validación global de Numora 1.0.1 (N23)

Se repite la validación del motor (55 escenarios, `../validate_engine.R`) con la versión actual. En la misma tanda entran las simulaciones de las fases A–D, que llaman a las funciones de la app tal cual.

## Cómo se ejecuta

```
Rscript Developer/Numora/tests/simulation/validacion-1-1/run_validacion.R --scale=1 --cores=24
Rscript Developer/Numora/tests/simulation/validacion-1-1/resumen.R
```

Antes se estimó el tiempo con una corrida al 5 % (`--scale=0.05 --dir=<temporal>`): 1,8 min en total, de lo que salía una estimación de 40–60 min. La corrida completa tardó **49,2 min** con 24 procesos PSOCK (`parLapplyLB`), el 02-10-2026 de 06:33 a 07:22. En el mismo equipo corrían a la vez otros cuatro agentes.

| Guion | Función de la app | Escenarios | Réplicas | Minutos |
|---|---|---|---|---|
| `validate_engine.R` | `analyse_family()`, `run_analysis()`… | 55 (380 métricas) | 1000 | 17,3 |
| `fase_a/fase_a_app.R` | `reactor_analysis()` | 76 | 500 | 7,7 |
| `fase_b/fase_b_app.R` | `block_analysis()` | 117 | 2000 | 3,9 |
| `fase_c/fase_c_app.R` | `dose_analysis()`, `correlation_analysis()` | 70 | 5000 | 2,3 |
| `fase_d/fase_d_app.R` | `paired_analysis()` | 161 | 5000 | 12,2 |
| `fase_d/fase_d_mixto_app.R` | `curves_analysis()` | 24 | 2000 | 5,8 |

## Ficheros

| Fichero | Contenido |
|---|---|
| `<guion>.csv` | Salidas de cada guion |
| `<guion>_stdout.txt` | Lo que imprimió cada guion |
| `validate_engine.txt` | Salida completa del motor |
| `fase_d_app_out.txt`, `fase_d_mixto_app_out.txt` | Tablas de la fase D |
| `tiempos.csv` | Lo que tardó cada guion |
| `resumen.csv` | Una fila por escenario y métrica (1353 filas): bloque, escenario, descripción, métrica, objetivo, valor, R, ET de Monte Carlo y veredicto |
| `resumen.txt` | Recuento por bloque, lo que queda fuera de la banda y la comparación del motor con la 2.4.0 |

### Cómo se clasifican las métricas

- **Veredicto:** OK si el valor queda dentro de 2 errores de Monte Carlo del objetivo: ≤ 0,05 + 2 ET para el error de tipo I y el error por familia; ≥ 0,95 − 2 ET para la cobertura.
- **Escenarios del motor:** conservan su propio veredicto (OK / conservative / LIBERAL / LOW).
- **Fase D, rangos y media recortada con cambios asimétricos:** se cuentan como potencia y no como error de tipo I. Su estimando (la pseudomediana o la media recortada) no vale 0 aunque la media sí.
- **Fase D, Wilcoxon con n ≤ 5:** el objetivo de cobertura es el nivel alcanzable, 1 − 2/2ⁿ, que es el que declara la app.

## Resultados

| Bloque | Error de tipo I / por familia | Cobertura | Fuera de la banda |
|---|---|---|---|
| Motor (55 esc.) | 0,009–0,124 | 0,876–0,991 (simultánea 0,905–0,994) | 29 de 256 con objetivo, los mismos de la 2.4.0 |
| A reactor | 0,004–0,058; por familia 0,020–0,030 | 0,927–0,996 | 1: cobertura 0,927 con ρ = 0,8 y 12 muestreos, ya en `fase_a/LEEME.md` |
| B bloques (HC3) | 0,000–0,028; por familia 0,002–0,044 | 0,976–1,000 | 0 |
| C dosis y correlación | 0,015–0,081 | 0,918–0,973 | 21: todos con la DE ×5 y 2–3 unidades por dosis (tipo I 0,057–0,081, cobertura ≥ 0,92), más Spearman con n = 5 o 12; documentados en `fase_c/LEEME.md` |
| D pareado | Simétricos 0,000–0,061; asimétricos con la media hasta 0,18 (Holm con 3 condiciones hasta 0,22) | Media 0,82–0,97; recortada 0,92–0,96 | 72: la media con cambios asimétricos, la recortada (0,057–0,061; cobertura 0,92–0,94) y Wilcoxon con 3–5 pares y cambios asimétricos; es el límite documentado en `fase_d/LEEME.md` |
| D curvas (modelo mixto) | Por familia 0,020–0,050 | — | 0 |

### Comparación con la validación anterior

- **Motor frente a la 2.4.0** (`../results/validate_engine_2.4.0_1000reps.csv`): las 380 métricas son **idénticas** (diferencia máxima 0) y ningún veredicto cambia.
  - El guion fija la semilla de cada bloque de réplicas.
  - Desde la 2.4.0 no ha cambiado nada que afecte a p, IC o tasas de rechazo.
  - El cambio de la constante de AKP (0,642 → 0,641940…) solo mueve la d de AKP en el cuarto decimal significativo, y la AKP no entra en ninguna métrica del motor.
- **Lo que queda fuera** se explica en `../results/LEEME.md`, comprobado con 5000 réplicas:
  - S04 y S13 de Welch: cosa del azar;
  - Mann-Whitney y Kruskal-Wallis con dispersiones distintas: conocido, con aviso;
  - recortadas con un grupo de 3–6, permutación con DE distintas, PS y Hodges-Lehmann con grupos de 3 y 6, y d_av simultánea (S39, S40, azar).
- **Fases A–D:** las tasas caen dentro de los rangos de sus `LEEME.md` (`../fase_a/` a `../fase_d/`). Ninguna sale fuera de lo ya documentado.

## Conclusión

Ningún fallo nuevo del motor. Todo lo que sale de la banda de Monte Carlo es una limitación conocida del método, documentada y con aviso en la app. Son tres casos:

- dispersión muy distinta con grupos pequeños;
- cambios pareados muy asimétricos con la media;
- la DE que crece ×5 con la dosis y 2–3 unidades por dosis.
