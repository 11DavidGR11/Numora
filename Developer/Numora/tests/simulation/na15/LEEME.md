# NA-15 / NA-16: qué hipótesis contrastan las pruebas de dos factores

Simulación con la que se validaron NA-15 y NA-16
(auditoría del 04-10-2026) el 05-10-2026, para el
cierre de Numora 2.0.0. Se ejecuta desde la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/na15/na15_sim.R          # 3000 réplicas; ~4 min con 6 núcleos
Rscript Developer/Numora/tests/simulation/na15/na15_sim.R 500 4    # réplicas y núcleos
```

Salida: `na15_sim_out.txt`. Con 3000 réplicas, de 0,042 a 0,058 es
compatible con 0,05.

## El problema

Con celdas de tamaño distinto, cada parte de Numora 1.2 contrastaba una
hipótesis distinta:

- Welch-James y las medias marginales (EMM) hablan de las medias de celda
  **sin ponderar**; la F clásica de respaldo (alguna celda con una unidad),
  la de tres factores y el ANCOVA usaban el **tipo II**, que con interacción
  pondera por el tamaño de las celdas.
- La ATS comparaba los rangos entre las N observaciones, cuyos efectos
  relativos también ponderan cada celda por su tamaño: la respuesta dependía
  de cuántas unidades tenía cada celda.
- La nota de «interacción significativa» miraba el p sin ajustar aunque la
  tabla corrigiera entre respuestas.

## Qué se eligió

- **Tipo III con contrastes de suma cero** en la F clásica de dos y tres
  factores y en el ANCOVA (`stats_twoway.R`, `stats_multifactor.R`,
  `stats_ancova.R`): la misma hipótesis que Welch-James y las EMM. Con un
  solo factor, II y III coinciden.
- **Nota de interacción con el p ajustado** (`note_twoway_interaction_adj`).
- **ATS con pseudo-rangos** (Brunner, Konietschke, Pauly y Puri, 2017,
  doi:10.1111/rssb.12222): efectos relativos sin ponderar, con su matriz de
  covarianzas completa (`ats_anova()` en `stats_friedman.R`; la de Numora 1.2
  queda como `ats_anova_ranks()`). Con celdas iguales coinciden. Si las
  celdas de un efecto no se solapan en absoluto, la varianza estimada en su
  dirección es cero: sin efecto, p = 1; con efecto, se usa la ATS con
  rangos para ese efecto (`attr(, "rank_fallback")`). Con 4 unidades por
  celda bajo H0 pasa en torno a 1 de cada 200 muestras.

## Resultados

F clásica de respaldo, rechazo del efecto de A (sin efecto de A sobre las
medias sin ponderar):

| Escenario | Tipo II (1.2) | **Tipo III** |
|---|---|---|
| 2×2, n 1-3-3-3, H0 | 0,046 | **0,050** |
| 2×2, n 1-4-4-2, con interacción | 0,158 | **0,051** |
| 2×3, n 1-3-3-3-3-1, con interacción | 0,230 | **0,047** |
| 2×2, n 1-5-5-1, B y A×B | 0,045 | **0,045** |
| potencia, efecto de A de 1,5 DE | 0,469 | **0,450** |

Nota de interacción con tres respuestas sin ningún efecto: salía en el 11,1 %
de los análisis con el p sin ajustar; con el ajustado, en el 3,1 %.

ATS, rechazo (rangos de 1.2 → pseudo-rangos):

| Escenario | A | B | A×B |
|---|---|---|---|
| H0, n 4-4-4-4 | 0,046 → **0,048** | 0,047 → **0,045** | 0,043 → **0,042** |
| H0, n 3-6-6-12 | 0,060 → **0,066** | 0,055 → **0,062** | 0,063 → **0,073** |
| H0, n 3-6-6-12, DE ×3 en la de 3 | 0,119 → **0,135** | 0,120 → **0,134** | 0,115 → **0,148** |
| A sin efecto sin ponderar, n 5-5-5-30, celdas a2 en ±3 | **0,938** → **0,000** | — | — |
| lo mismo con celdas iguales (5-5-5-5) | 0,000 → **0,000** | — | — |
| potencia de A (1 DE), n 3-6-6-12 | 0,524 → **0,545** | | |
| potencia de A (1 DE), n 6-6-6-6 | 0,625 → **0,640** | | |

El penúltimo par muestra el problema de los rangos: con las mismas
distribuciones en cada celda, la ATS con rangos «encontraba» un efecto de A
en el 94 % de las muestras solo porque la celda a2b2 tenía seis veces más
unidades; con celdas iguales, en ninguna. Con pseudo-rangos la respuesta no
depende del tamaño de las celdas.

## Lo que queda

- Con celdas muy pequeñas y desiguales (3 a 12) la ATS con pseudo-rangos es
  algo más liberal que con rangos (0,062–0,073 frente a 0,055–0,063), y las
  dos fallan con la celda de 3 tres veces más variable (0,12–0,15). La app
  solo exige 2 unidades por celda (`RANK2_MIN_CELL`); con celdas de 3 o
  menos la ATS debería leerse con cautela (no se ha cambiado aquí).
