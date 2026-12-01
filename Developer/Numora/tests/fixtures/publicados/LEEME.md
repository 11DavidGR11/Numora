# Ejemplos publicados (validación externa, N14)

Conjuntos de datos con un resultado publicado o calculado con un paquete independiente de Numora. Los usa `tests/testthat/test-publicados.R`. Esa prueba solo lee los CSV y no necesita los paquetes de referencia.

## Regenerar

```
Rscript Developer/Numora/tests/fixtures/publicados/generar_esperados.R
```

El guion escribe los CSV de datos y `esperados.csv` con todos los decimales. Cuando un número está publicado (en un libro, un artículo o el ejemplo de la ayuda de R), el guion comprueba que el paquete lo reproduce con el redondeo publicado. Si no lo reproduce, se para. Necesita WRS2, PMCMRplus, MBESS y car. Se generaron con R 4.6.1, WRS2 1.1.7, PMCMRplus 1.9.12, MBESS 5.0.1 y car 3.1.5.

`esperados.csv` tiene una fila por magnitud, con estas columnas:

| Columna | Contenido |
|---|---|
| `caso`, `analisis`, `magnitud` | Qué valor es |
| `esperado` | El valor de referencia con 12 cifras |
| `tolerancia` | Tolerancia relativa (absoluta cerca de 0) |
| `origen` | El paquete y su versión que lo calcula |
| `publicado` | El número tal como aparece en la fuente, si aparece |
| `fuente` | La fuente exacta |

## Ficheros y fuentes

| Fichero | Datos | Qué se comprueba | Fuente del número publicado |
|---|---|---|---|
| `sleep.csv` | `datasets::sleep` | t pareado: t = −4,0621, gl = 9, p = 0,002833. t de Welch: t = −1,8608, gl = 17,776, p = 0,07939, con su IC | Ejemplo de `?t.test` en R. Datos de Cushny y Peebles (1905), analizados por Student (1908) |
| `plantgrowth.csv` | `datasets::PlantGrowth` | ANOVA de Welch. F clásica 4,846, p = 0,01591 (solo en el generador). p de Games-Howell (PMCMRplus). IC de ω² (MBESS::ci.pvaf) | Dobson (1983), tabla 7.1. La F clásica es la de `?PlantGrowth` y `anova(lm())` |
| `insectsprays.csv` | `datasets::InsectSprays` | Kruskal-Wallis: H = 54,691, gl = 5, p = 1,511e-10 | Ejemplo de `?kruskal.test`. Datos de Beall (1942) |
| `toothgrowth.csv` | `datasets::ToothGrowth` | F clásica (car tipo II = tipo III, diseño equilibrado): supp 15,572, dose 92,000, supp:dose 4,107 (gl 1, 2, 2 y 54). Estadístico de Welch-James = Q de `WRS2::t2way(tr = 0)` | Crampton (1947). F calculadas con car y comprobadas con el redondeo de 3 decimales |
| `goggles.csv` | `WRS2::goggles` | F clásica: F(1, 42) = 2,03, F(2, 42) = 20,07, F(2, 42) = 11,91. Q de Welch-James (WRS2) | Field, Miles y Field (2012), cap. 12 (efecto de las gafas de cerveza) |
| `viagra.csv` | `WRS2::viagra` | F clásica 5,12. Welch F = 4,32 con gl2 = 7,94. Games-Howell (PMCMRplus). ANOVA de medias recortadas (`WRS2::t1way`). Pares de Yuen con Holm (`WRS2::lincon`) | Field, Miles y Field (2012), cap. 10. Mair y Wilcox (2020) para t1way y lincon |
| `hollander_wolfe_depresion.csv` | Escala de Hamilton, 9 pacientes, 2 visitas | Wilcoxon pareado: V = 40, p unilateral = 0,01953 (bilateral el doble). Estimador de Hodges-Lehmann y su IC (stats) | Hollander y Wolfe (1973), p. 29. Ejemplo de `?wilcox.test` |
| `hollander_wolfe_permeabilidad.csv` | Permeabilidad de la membrana, 10 + 5 | Mann-Whitney: W = 35, p unilateral = 0,1272. Desplazamiento de Hodges-Lehmann y su IC (stats) | Hollander y Wolfe (1973), p. 69. Ejemplo de `?wilcox.test` |
| `spider.csv` | `WRS2::spider` | Yuen (diferencia, t, gl, p) y d de AKP (`WRS2::akp.effect`) | Field, Miles y Field (2012). Mair y Wilcox (2020) |

Los valores sin número publicado (Games-Howell, IC de ω², Q de Welch-James, t1way, lincon, yuen y AKP) se toman del paquete de referencia indicado en `origen`. No hay un libro que los imprima con todos esos decimales.

### Lo que no se incluye

- **Maxwell y Delaney** ni **Wilcox** (*Introduction to Robust Estimation and Hypothesis Testing*): no hay valores de estos libros, porque sin el libro a mano no se pueden comprobar.
- **IC de η² y ω² de effectsize:** no se fijan, porque usan otra conversión (ver abajo).

## Diferencias de convención conocidas (no son errores)

| Magnitud | Numora | Otro paquete |
|---|---|---|
| IC de η² parcial | λ/(λ + gl1 + gl2 + 1) (Steiger, 2004), igual que `MBESS::ci.pvaf` con N = gl1 + gl2 + 1 | effectsize usa λ/(λ + gl_error) y da IC algo más anchos por arriba |
| IC de ω² | λ/(λ + N), igual que `MBESS::ci.pvaf` | effectsize usa (λ − gl)/(λ + gl_e + 1) |
| p de Welch-James (dos factores) | F con gl de Johansen | WRS2::t2way usa la ji-cuadrado con el crítico ajustado, con p en pasos de 0,001. El estadístico coincide (Q = F·c) |
| IC de lincon | Bonferroni | WRS2 usa el módulo máximo studentizado. La diferencia y la p de Holm coinciden |
| IC de la probabilidad de superioridad / biserial de rangos | Newcombe | effectsize usa la z de Fisher |
| ET de la media recortada pareada | Tukey y McLaughlin con h = n − 2g | WRS2::trimse usa el asintótico s_w/((1 − 2γ)√n). La varianza winsorizada es la misma |
| Censurados (< LD) | Mann-Whitney o Kruskal-Wallis con los censurados empatados bajo el LD | NADA::cendiff es la prueba de Peto-Prentice (`survival::survdiff(rho = 1)`). Es otra prueba: mismo sentido y p del mismo orden |

## Referencias (DOI comprobados en Crossref el 02-10-2026)

- Algina, J., Keselman, H. J. y Penfield, R. D. (2005). An alternative to Cohen's standardized mean difference effect size: A robust parameter and confidence interval in the two independent groups case. *Psychological Methods*, 10(3), 317–328. https://doi.org/10.1037/1082-989X.10.3.317
- Beall, G. (1942). The transformation of data from entomological field experiments so that the analysis of variance becomes applicable. *Biometrika*, 32(3–4), 243–262. https://doi.org/10.1093/biomet/32.3-4.243
- Crampton, E. W. (1947). The growth of the odontoblasts of the incisor tooth as a criterion of the vitamin C intake of the guinea pig. *The Journal of Nutrition*, 33(5), 491–504. https://doi.org/10.1093/jn/33.5.491
- Cushny, A. R. y Peebles, A. R. (1905). The action of optical isomers. *The Journal of Physiology*, 32(5–6), 501–510. https://doi.org/10.1113/jphysiol.1905.sp001097
- Mair, P. y Wilcox, R. (2020). Robust statistical methods in R using the WRS2 package. *Behavior Research Methods*, 52(2), 464–488. https://doi.org/10.3758/s13428-019-01246-w
- Student (1908). The probable error of a mean. *Biometrika*, 6(1), 1–25. https://doi.org/10.1093/biomet/6.1.1
- Libros (sin DOI):
  - Dobson, A. J. (1983). *An Introduction to Statistical Modelling*. Chapman and Hall.
  - Field, A., Miles, J. y Field, Z. (2012). *Discovering Statistics Using R*. SAGE.
  - Hollander, M. y Wolfe, D. A. (1973). *Nonparametric Statistical Methods*. Wiley.
