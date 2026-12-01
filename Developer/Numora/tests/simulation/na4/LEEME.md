# NA-4: pares con rangos cuando Mann-Whitney no puede llegar a α (Numora 2.0.0)

Simulación con la que se eligió la alternativa de NA-4
(auditoría del 04-10-2026; decisión del
05-10-2026). Se ejecuta desde la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/na4/na4_sim.R            # 2000 réplicas, 6 núcleos; ~6 min
Rscript Developer/Numora/tests/simulation/na4/na4_sim.R 500 4      # réplicas y núcleos
```

Salida: `na4_sim_out.txt`. Cada réplica fija su semilla (20261005 + réplica),
así que el resultado no depende del número de núcleos.

## El problema

Con rangos, cada par se probaba con Mann-Whitney exacto y Holm sobre los
choose(k, 2) pares. El p de Mann-Whitney no baja de 2 / choose(n1 + n2, n1):
con tres grupos de 3 el p ajustado más pequeño posible es 3 × 2/20 = 0,30;
con cuatro grupos de 4, 6 × 2/70 = 0,17; con cinco de 5, 10 × 2/252 = 0,079.
Ningún par podía salir significativo, pasara lo que pasara con los datos
(la 1.2.0 ya lo decía en una nota).

## Qué se eligió

La prueba de Dunn (1964): diferencia de los rangos medios de los dos grupos
**sobre los rangos de todas las unidades** (los de Kruskal-Wallis), con su
**p exacto de permutación** (programación dinámica sobre los rangos; Monte
Carlo con 19 999 permutaciones y la semilla si la tabla pasa de 4·10⁶
celdas), y la misma corrección de Holm. Al usar los rangos conjuntos, el p
mínimo de un par es 2·nᵢ!·nⱼ!·(N − nᵢ − nⱼ)!/N!, mucho más pequeño que el
de Mann-Whitney (con tres grupos de 3: 0,0012 frente a 0,10).

**Regla de cambio** (depende solo de los tamaños, nunca de los datos): se
usa Dunn cuando el p ajustado más pequeño que podría dar un par de
Mann-Whitney (m × el menor 2/choose(n1 + n2, n1)) no es menor que α. Donde
Mann-Whitney sí puede llegar a α, se queda: con tres grupos de 5 fue más
potente que Dunn (0,52 de los pares detectados frente a 0,35 en TR) y su
intervalo de Hodges-Lehmann invierte la prueba de cada par. En una familia
de respuestas (NA-3) la regla usa el M de la familia: si ningún par de
Mann-Whitney de la familia puede pasar, todos los pares de las respuestas
con más de dos grupos van a Dunn, con Holm sobre los M pares. El
desplazamiento de Hodges-Lehmann se sigue dando como estimación; su
intervalo al nivel de la corrección tampoco existe en esos casos (el mismo
límite), así que la decisión de Dunn nunca contradice un intervalo.

Se comparó también Dunn con la aproximación normal (`dunn_z`, lo habitual
en los programas): controla el error pero es claramente menos potente que
el p exacto con estos tamaños.

## Escenarios y resultados (`na4_sim_out.txt`, 2000 réplicas)

k grupos de n unidades (k = 3, 4, 5; n = 2 a 5), normales con DE 1. Holm
sobre los choose(k, 2) pares en las tres columnas. Error de Monte Carlo:
0,005 cerca de 0,05 y 0,011 como máximo.

| Escenario | Medida | Mann-Whitney (1.2.1) | Dunn normal | **Dunn exacto (elegido)** |
|---|---|---|---|---|
| H0 | P(algún par significativo), n ≤ 4 | 0 | 0,010–0,031 | **0,025–0,048** |
| H0 | P(algún par significativo), k = 5, n = 5 | 0 | 0,029 | **0,045** |
| P1, P2, D25 | P(algún par nulo significativo) | 0 (n ≤ 4) | 0 | **0–0,002** |
| D25 | potencia último − primero, k = 3, n = 3 | 0 | 0,060 | **0,137** |
| D25 | ídem, k = 3, n = 4 | 0 | 0,380 | **0,470** |
| D25 | ídem, k = 4, n = 4 | 0 | 0,211 | **0,286** |
| D25 | ídem, k = 5, n = 5 | 0 | 0,307 | **0,398** |
| TR | potencia último − primero, k = 3, n = 3 | 0 | 0,310 | **0,493** |
| TR | ídem, k = 4, n = 4 | 0 | 0,692 | **0,768** |
| TR | pares detectados, k = 3, n = 5 (Mann-Whitney se queda) | **0,519** | 0,349 | 0,349 |

Con dos unidades por grupo y tres grupos ni Dunn puede llegar a α (3 ×
2·2!·2!·2!/6! = 0,067): se dice en una nota y no hay letras.

**Límite conocido.** Con varianzas muy distintas (HV: un grupo con DE 4,
todos con la misma mediana) las permutaciones dejan de ser exactas, porque
los grupos ya no son intercambiables: P(algún par significativo) sube a
0,061–0,087 con Dunn exacto (0,033–0,057 con la aproximación normal; 0,058–
0,061 con Mann-Whitney cuando llega a α). Es el mismo supuesto que el de
Kruskal-Wallis: los rangos comparan distribuciones, no solo posiciones.

## Pruebas

`Developer/Numora/tests/testthat/test-comparaciones.R`: el p exacto de Dunn
frente a la enumeración de todos los repartos, su p mínimo, el Monte Carlo
reproducible y sin tocar la semilla global, la regla de cambio (tres grupos
de 3 → Dunn con nota, fuente y métodos; tres de 6 → Mann-Whitney), y el
guion R, que da los mismos p. `test-auditoria.R` (cuatro grupos de 4: Dunn y
letras; tres grupos de 2: ni Dunn llega, sin letras) y `test-decisiones.R`
(familia de tres respuestas: Dunn con Holm sobre los 18 pares).
