# El IC de la η² parcial: con qué N

Simulación del 23-10-2026 con la que se cambió `partial_eta2_ci()`
(`Numora/R/stats_effectsize.R`), dentro de la 2.0.0. Se ejecuta desde la raíz
del repositorio:

```
Rscript Developer/Numora/tests/simulation/eta2p/eta2p_sim.R          # 4000 réplicas; ~3 min
Rscript Developer/Numora/tests/simulation/eta2p/eta2p_sim.R 1000     # réplicas
```

Salida: `eta2p_sim_out.txt`. Con 4000 réplicas, de 0,943 a 0,957 es
compatible con 0,95.

## El problema

El IC de la η² parcial de un término sale del IC de la no centralidad de su
F, λ, pasado a η² parcial con λ / (λ + N). Numora usaba N = gl1 + gl2 + 1,
que es el N de un solo factor. Con dos factores, los demás términos se llevan
grados de libertad y ese N es menor que el total; MBESS (`ci.pvaf()`) y
Steiger (2004) usan el N total: en un diseño de efectos fijos con celdas
iguales, λ = N f² para cada término, y la η² parcial de la población es
f² / (1 + f²).

## Lo que da

| Diseño | Cobertura con N total | Con gl1 + gl2 + 1 | Anchura (N total / gl) |
|---|---|---|---|
| 2 × 3, n = 4 (A y B con efecto) | 0,949 y 0,951 | 0,947 y 0,949 | 0,43–0,44 / 0,47 |
| 2 × 3, n = 4 (A con efecto; B sin él) | 0,949 y 0,975 | 0,944 y 0,975 | 0,48 y 0,26 / 0,49 y 0,29 |
| 3 × 4, n = 3 | **0,957 y 0,953** | **0,941 y 0,938** | 0,35–0,45 / 0,41–0,48 |
| 2 × 2, n = 3 | 0,946 y 0,951 | 0,950 y 0,955 | 0,61 / 0,64 |
| 3 × 3, n = 5 | 0,953 y 0,944 | 0,950 y 0,943 | 0,27 / 0,29 |

Sin efecto (η² parcial = 0) los dos dan 0,975: el límite inferior no baja de
0, así que el intervalo es de una cola en la práctica.

Con el N total la cobertura está dentro de lo esperable en todos los diseños
y el intervalo es siempre más estrecho. Con gl1 + gl2 + 1 se queda corta en
el diseño con más celdas (3 × 4: 0,941 y 0,938, más de tres errores típicos
por debajo de 0,95), donde ese N está más lejos del total (A: 2 + 24 + 1 = 27
frente a 36).

## Qué se eligió

El N total del modelo, `stats::nobs()`, en las cuatro tablas que dan la η²
parcial: dos factores, tres factores, ANCOVA y regresión múltiple. Con un
factor no cambia nada (N = gl1 + gl2 + 1), y la estimación puntual tampoco.
