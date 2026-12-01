# ANCOVA con grupos desiguales y varianzas distintas (cierre de Numora 2.0.0)

Simulaciones con las que se eligieron, el 05-10-2026, las pruebas robustas
del ANCOVA (`Numora/R/stats_ancova.R`, `Numora/R/stats_lm_robust.R`;
lista interna de pendientes, punto 4, y NA-16 de la
auditoría del 04-10-2026). Se ejecutan desde la
raíz del repositorio y reparten los escenarios entre 6 núcleos:

```
Rscript Developer/Numora/tests/simulation/ancova-hetero/sim_candidatos.R   # 4000 réplicas; ~6 min con 6 núcleos
Rscript Developer/Numora/tests/simulation/ancova-hetero/sim_variantes.R    # 4000 réplicas; ~10 min con 6 núcleos
Rscript Developer/Numora/tests/simulation/ancova-hetero/sim_candidatos.R 500 4   # réplicas y núcleos
```

Salidas: `sim_candidatos_out.txt` y `sim_variantes_out.txt`. Cada trozo de
réplicas fija su semilla (ver la cabecera de cada script). Con 4000 réplicas,
de 0,043 a 0,057 es compatible con 0,05.

## El problema

Hasta Numora 1.2 los términos del ANCOVA se contrastaban con la F clásica de
tipo II y los pares con la t clásica, que suponen varianzas iguales. Con
grupos de tamaño distinto y el pequeño el más variable, su error de tipo I
llegaba a 0,17–0,23 (prueba del grupo) y 0,22 (error de familia de los
pares); la app solo avisaba (`t2b_anc_hetero`).

## Qué se eligió

| Parte | Numora 1.2 | Ahora |
|---|---|---|
| Prueba de cada término | F clásica de tipo II | hipótesis de tipo III (contrastes de suma cero), errores HC2 y T² de Hotelling aproximada (HTZ; Pustejovsky y Tipton, 2018) |
| Medias ajustadas, pendientes y pares | t clásica, gl residuales | HC2 con los gl de Bell-McCaffrey de cada contraste |
| Pendientes paralelas | F clásica | bootstrap salvaje (Rademacher, modelo restringido) del Wald con HC3, B = 1999, semilla fija |
| Sin ajuste robusto (palanca 1) | — | la F y la t clásicas de tipo III, con el aviso de siempre |

La F clásica (tipo III) se conserva al lado (`F_classical`, `P_classical`)
para la η² parcial.

## Resultados (rechazo a α = 0,05)

Prueba del grupo, ronda 1 (`sim_candidatos_out.txt`, B = 399):

| Escenario | F tipo II (1.2) | HC3 | HC4 | bootstrap salvaje | **HTZ** | Welch-James |
|---|---|---|---|---|---|---|
| n = 4 por grupo, iguales | 0,060 | 0,044 | 0,085 | 0,063 | **0,039** | 0,039 |
| n = 4-6-10, DE ×3 en el de 4 | 0,174 | 0,080 | 0,103 | 0,081 | **0,071** | 0,073 |
| n = 3-6-12, DE ×3 en el de 3 | 0,234 | 0,090 | 0,100 | 0,063 | **0,061** | 0,122 |
| n = 5-10-15, DE ×3 en el de 5 | 0,207 | 0,066 | 0,078 | 0,059 | **0,058** | 0,064 |
| n = 6, DE ×3 en un grupo | 0,085 | 0,047 | 0,070 | 0,055 | **0,051** | 0,050 |
| 3×2, n = 8-8-16, DE ×3 en el de 8 | 0,132 | 0,043 | 0,071 | 0,060 | **0,055** | — |
| potencia, n = 6, efecto 1 DE | 0,317 | 0,258 | 0,345 | 0,291 | **0,271** | 0,236 |
| potencia, n = 10, efecto 1 DE | 0,555 | 0,513 | 0,569 | 0,518 | **0,528** | 0,500 |
| potencia, n = 4-6-10, DE ×3, efecto 1,5 | 0,491 | 0,527 | 0,609 | 0,483 | **0,479** | 0,375 |

HC4 es liberal en todos los escenarios (0,055–0,103). La segunda ronda
(`sim_variantes_out.txt`, B = 399) probó variantes del bootstrap salvaje
(residuos escalados, HC2, bootstrap de la HTZ, pesos de Mammen): ninguna
mejora a la HTZ, que queda en 0,037–0,068 (las de Rademacher llegan a
0,074–0,078 y la de Mammen controla α pero pierde mucha potencia: 0,18 frente
a 0,28 con n = 6). Se eligió la HTZ: determinista, sin semilla, y la que
menos se aleja de α en el peor caso.

Pares (Holm; error de familia y cobertura simultánea de Bonferroni):

| Escenario | t clásica (1.2) | HC3 | **HC2 + Bell-McCaffrey** |
|---|---|---|---|
| n = 4-6-10, DE ×3 en el de 4 | 0,162 (cob. 0,838) | 0,070 | **0,064 (cob. 0,936)** |
| n = 3-6-12, DE ×3 en el de 3 | 0,224 (0,776) | 0,080 | **0,052 (0,948)** |
| n = 5-10-15, DE ×3 en el de 5 | 0,201 (0,799) | 0,054 | **0,050 (0,950)** |
| potencia, n = 6, efecto 1 DE | 0,283 | 0,220 | **0,252** |

Pendientes paralelas (lo son): la F clásica llega a 0,317 (n = 3-6-12) y
0,213 (n = 4-6-10); el bootstrap salvaje queda en 0,039–0,067; la HTZ es
demasiado conservadora (0,004–0,041).

## Lo que queda

- Con 4 unidades en el grupo más variable la HTZ da 0,062–0,071: algo por
  encima de 0,05 pero lejos del 0,17 de antes. El aviso
  (`t2b_anc_hetero_robust`) lo dice.
- La región de Johnson-Neyman y las comparaciones a valores de la covariable
  (pendientes no paralelas) siguen con la t clásica del modelo de pendientes
  separadas.
