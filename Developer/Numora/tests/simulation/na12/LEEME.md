# NA-12: Wilcoxon de rangos con signo con empates o ceros

Simulación con la que se validó NA-12
(auditoría del 04-10-2026) el 05-10-2026, para el
cierre de Numora 2.0.0. Se ejecuta desde la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/na12/na12_sim.R          # 4000 réplicas; ~16 min con 6 núcleos
Rscript Developer/Numora/tests/simulation/na12/na12_sim.R 500 4    # réplicas y núcleos
```

Salidas: `na12_sim_out.txt` y `na12_sim.csv`. Semilla de cada escenario:
20261005 + 7919 × escenario.

## El problema

Con empates o ceros (lo normal con medidas redondeadas), Numora 1.2 usaba la
aproximación normal de `wilcox.test` (con corrección de continuidad) para el
p y para el intervalo de Hodges-Lehmann, y declaraba el nivel nominal. Con
pocos pares la aproximación rechaza configuraciones cuya probabilidad exacta
bajo H0 es mayor que α (p. ej., cinco diferencias no nulas, todas positivas
e iguales: probabilidad exacta 2/32 = 0,0625), y su intervalo no tiene el
nivel que dice: con 6 pares, la cobertura del intervalo al 98,33 % (el de
Bonferroni con tres pares) bajaba a 0,861.

## Qué se eligió

Por debajo de 50 pares (`PAIRED_RANK_EXACT_MAX`), la distribución exacta de
W+ condicionada a los rangos medios observados (todas las combinaciones de
signos igual de probables; Pratt, 1959; Lehmann, 1975), construida por
convolución; los ceros se descartan, como en `wilcox.test`. El intervalo se
obtiene invirtiendo esa prueba y la tabla declara su nivel real (1 − tamaño
real), que es ≥ el nominal. Código: `signrank_cond_dist()`,
`signrank_cond_test()` y `signrank_cond_ci()` en `Numora/R/stats_paired.R`.

## Resultados

Diferencias redondeadas a la unidad de una normal o una t3 (DE 0,7 o 1,5),
de 6 a 30 pares; todas las réplicas tienen empates o ceros.

| | Antes (aprox. normal) | **Ahora (exacta condicionada)** |
|---|---|---|
| Rechazo bajo H0 (α = 0,05) | 0,004–0,053 | **0,000–0,054** |
| Cobertura del IC al 95 % | 0,935–0,988 | **0,981–1,000** (nivel declarado 0,950–0,992) |
| Cobertura del IC al 98,33 % | 0,861–0,998 | **0,993–1,000** |
| Potencia (desplazamiento 1), mín.–máx. | 0,068–1,000 | **0,056–1,000** |

Potencia por tamaño (normal, DE 0,7, desplazamiento 1): 6 pares 0,382 →
0,194; 8 pares 0,766 → 0,661; 10 pares 0,926 → 0,880; desde 15 pares
iguales. Con DE 1,5 (menos empates) la diferencia es de 0,02–0,04 con 6–10
pares y nula desde 15.

## Lo que queda

- La pérdida de potencia con 6–10 pares muy discretos es el precio de la
  exactitud: la aproximación rechazaba resultados con una probabilidad exacta
  mayor que α. Antes, el tipo I global no superaba 0,05 porque esos
  resultados son raros bajo H0, pero el intervalo sí quedaba por debajo de su
  nivel (0,861 al 98,33 %).
- Con 50 pares o más se sigue usando la aproximación normal con la
  corrección de empates, como R.
