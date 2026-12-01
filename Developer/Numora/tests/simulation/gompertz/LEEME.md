# Gompertz: P, Rm y λ corregidos juntos (Numora 2.0.0)

Simulación con la que se validó la corrección conjunta de los tres
parámetros del Gompertz modificado (pendientes de Numora, límites conocidos
de la 1.1.0; decisión del 05-10-2026). Se ejecuta desde la raíz del
repositorio:

```
Rscript Developer/Numora/tests/simulation/gompertz/gompertz_sim.R          # 1000 réplicas, 6 núcleos; ~4 min
Rscript Developer/Numora/tests/simulation/gompertz/gompertz_sim.R 300 4    # réplicas y núcleos
```

Salida: `gompertz_sim_out.txt`. Semilla por réplica: 20261005 + 100000 ×
escenario + réplica. Usa `gompertz_analysis()` de la app.

## El problema

Hasta la 1.2.1 cada parámetro (P, Rm, λ) era su propia familia: con un par
de condiciones, tres preguntas a α cada una. Sin ninguna diferencia, alguna
de las tres salía significativa en el 10–16 % de los ensayos
(`tanda2a/sim_nonlinear.R` ya lo había medido: 8–14 %).

## Qué se eligió

La familia de hipótesis de una respuesta (principal, secundaria o
exploratoria) contiene ahora **los tres parámetros de todos los pares de
todas sus respuestas**, y su corrección (Holm en las familias
confirmatorias, BH en la exploratoria) los cubre a la vez
(`adjust_by_family()` sobre todos los contrastes). Los intervalos se dan al
nivel que corresponde a esa corrección (`family_ci_level()`: Bonferroni
1 − α/m, o el de lo rechazado con Holm). Con un par y una respuesta, m = 3.

Las botellas que no producen siguen contando en P como 0 y quedan fuera de
Rm y λ (NB-6): la corrección no cambia eso.

## Escenarios y resultados (`gompertz_sim_out.txt`, 1000 réplicas)

Dos condiciones (Control y Co) de k botellas (k = 3, 4, 6), 9 muestreos de 0
a 30 d, P = 300, Rm = 40, λ = 3, variación entre botellas (CV 5 % o 15 %) y
ruido de medida (DE 3 o 10). Error de Monte Carlo cerca de 0,05: 0,007.

| Escenario | Medida | Antes (cada parámetro a α) | **Ahora (Holm sobre los tres)** |
|---|---|---|---|
| H0 (12 combinaciones) | P(alguno de los tres significativo) | 0,100–0,156 | **0,020–0,049** |
| DP (P × 1,25) | potencia de P, k = 3 / 4 / 6 | 0,210 / 0,362 / 0,600 | **0,078 / 0,178 / 0,365** |
| DP | P(Rm o λ significativos) | 0,060–0,092 | **0,019–0,031** |
| DR (Rm × 1,4; λ + 2 d) | potencia de Rm, k = 3 / 4 / 6 | 0,296 / 0,543 / 0,807 | **0,147 / 0,370 / 0,680** |
| DR | potencia de λ, k = 3 / 4 / 6 | 0,850 / 0,992 / 1 | **0,551 / 0,901 / 1** |
| DR | P(P significativo) | 0,027–0,043 | **0,020–0,031** |
| INH (una botella de Co inhibida) | potencia de P | 0–0,003 | **0** |
| INH | P(Rm o λ significativos) | 0,059–0,090 | **0,018–0,029** |

Lectura:

- **El error de familia queda controlado**: de 0,10–0,16 a 0,02–0,05.
- **La potencia baja**, sobre todo con 3 botellas (la de P en DP, de 0,21 a
  0,08): es el precio de hacer tres preguntas con 3–6 botellas. Con 6
  botellas y diferencias grandes (λ en DR) no se pierde nada.
- **INH**: una botella inhibida baja la media de P un 1/k, pero la varianza
  de P (con un 0 entre valores de ~300) es tan grande que Welch no lo
  detecta ni antes ni ahora; la botella inhibida sigue contando como 0 en P
  (NB-6) y se avisa aparte (`n_zero_*`).

## Pruebas

`Developer/Numora/tests/testthat/test-comparaciones.R`: con el ejemplo
`bmp_cinetica.csv`, m = 3 × pares en la familia y P_adj = Holm sobre todos
los p de los tres parámetros. `test-tanda2a.R` comprueba los p sin corregir
(Welch sobre las botellas).
