# NA-8: tratamientos en bloques con HC2 y los grados de libertad de Bell-McCaffrey

Simulación con la que se decidió NA-8
(auditoría del 04-10-2026) el 05-10-2026, para el
cierre de Numora 2.0.0. Se ejecuta desde la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/na8/na8_sim.R          # 2000 réplicas; ~1 min con 6 núcleos
Rscript Developer/Numora/tests/simulation/na8/na8_sim.R 500 4    # réplicas y núcleos
```

Salidas: `na8_sim_out.txt` y `na8_sim.csv`. Semilla de cada escenario:
20261005 + 7919 × escenario.

## El problema

La fase B (`../fase_b/`) eligió el modelo aditivo tratamiento + bloque con
errores HC3 y la t con los gl residuales. Con una unidad por tratamiento y
bloque resultaba muy conservador: error de familia de 0,01–0,02 y la mitad
de la potencia.

## Qué se eligió

HC2 y, para cada contraste, los grados de libertad de Bell y McCaffrey
(2002; Imbens y Kolesár, 2016): `block_fit()` y `block_contrasts()` en
`Numora/R/stats_block.R`, con `lmr_bm_df()` de `stats_lm_robust.R`. Se usa
con cualquier número de unidades por celda.

## Escenarios y resultados

Los de la fase B (3 tratamientos, 2 a 4 bloques, 1 a 3 unidades por celda,
efecto de bloque de 0, 1 y 3 DE, varianzas iguales o el triple en un
tratamiento o en un bloque) más 6 bloques con una unidad por celda; potencia
con una diferencia de 1 DE. Error de familia de los tres pares con Holm (máximo
sobre los escenarios):

| Unidades por celda | t clásica | HC3 (1.2) | HC2, gl residuales | **HC2 + Bell-McCaffrey** |
|---|---|---|---|---|
| 1 | 0,064 | 0,025 | 0,064 | **0,050** |
| 2 | 0,076 | 0,044 | 0,079 | **0,056** |
| 3 | 0,075 | 0,042 | 0,068 | **0,052** |

Potencia de T2 − T1 (1 DE, varianzas iguales, efecto de bloque 1 DE):

| Bloques × unidades | HC3 (1.2) | **HC2 + BM** |
|---|---|---|
| 4 × 1 | 0,036 | **0,088** |
| 6 × 1 | 0,072 | **0,181** |
| 4 × 2 | 0,216 | **0,291** |
| 6 × 3 | 0,663 | **0,723** |
| 6 × 2, el triple en un tratamiento | 0,204 | **0,288** |

La cobertura simultánea de los IC de Bonferroni con HC2 + BM queda en
0,944–0,997 (HC3: 0,956–0,998). Con 2 o 3 unidades por celda el máximo de
0,056 está dentro del error de Monte Carlo (0,005).
