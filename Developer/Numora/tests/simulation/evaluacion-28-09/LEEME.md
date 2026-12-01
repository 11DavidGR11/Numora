# Simulaciones de la evaluación del 28-09-2026

Guiones con los que la evaluación del 28-09 comprobó la estadística de
Numora 2.3.0, con sus salidas (`*_out.txt`). Respaldan
el punto D de Numora de la lista interna de pendientes. Se ejecutan desde
la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/evaluacion-28-09/<guion>.R
```

Los que usan `parallel` reparten las réplicas entre varios núcleos.

| Guion | Qué comprueba | Pendiente |
|---|---|---|
| `verif_twoway_hc3.R` | Falsos positivos con dos factores: tipo II con HC3 frente a la F clásica (sin código de Numora) | D1 |
| `v7_hc3diag.R` | Lo mismo con tipo II y III, HC2 y HC3, en 2×2, 2×3 y 3×3 | D1 |
| `v6_misc.R` | Dos factores como los calcula la app (también con varianzas distintas y celdas desiguales), cobertura de la g de Hedges, Hodges-Lehmann con empates, filas sin ID | D1, D2, D3 |
| `v4_twoway.R` | La tabla de dos factores de la app, recalculada a mano (se corta al final: HC3 no calculable en un caso) | D1 |
| `v2_multiplicity.R`, `v2b.R` | IC frente a p corregidas (Games-Howell; dos grupos con tres respuestas) y el BMP de ejemplo con y sin celulosa | D2, B1 |
| `v5_es.R` | Sesgo y cobertura de d_av y de los demás tamaños del efecto, Fieller y TOST | D2 |
| `v8_quick.R` | Shapiro-Wilk sobre los residuos, ε² y ω² sin efecto, sensibilidad y permutación | D4 |
| `v1_oneway.R`, `v3_hl.R` | Un factor (Welch, Games-Howell, Kruskal-Wallis, Yuen) y Hodges-Lehmann frente a R: están bien | — |

Al arreglar D, las pruebas nuevas van en `tests/testthat/`; estos guiones
sirven para medir el efecto del cambio con los mismos escenarios.

**D1 / N2, hecho en la 2.4.0:** la prueba de dos factores es ahora
Welch-James (F clásica con todas las celdas de 2 o con una celda de 1). La
comparación de candidatas y la medida con la app, con los mismos diseños y
4000 réplicas, están en `../n2/` (`LEEME.md`).
