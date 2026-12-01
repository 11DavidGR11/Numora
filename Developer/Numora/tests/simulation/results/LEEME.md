# Validación del motor: Numora 2.4.0 (N9)

Salida de `../validate_engine.R` con la versión 2.4.0 (pendiente
N9). La de la 2.0.0 (`validate_engine_1000reps.*`, veinte escenarios) se
conserva para comparar.

```
Rscript Developer/Numora/tests/simulation/validate_engine.R            # ~16 min, 24 núcleos
Rscript Developer/Numora/tests/simulation/validate_engine.R --reps=5000 --scenario=S04,S13
```

Opciones: `--reps` (1000), `--cores` (24 o los que haya), `--chunk` (50),
`--label` (por defecto `APP_VERSION` de `Numora/R/i18n.R`; también la variable
de entorno `NUMORA_SIM_LABEL`), `--scenario`, `--txt`, `--out`.

| Fichero | Qué es |
|---|---|
| `validate_engine_2.4.0_1000reps.txt` | salida completa: 55 escenarios, 1000 réplicas cada uno (16,0 min con 24 procesos) |
| `validate_engine_2.4.0_1000reps.csv` | las 380 filas (métrica, objetivo, valor, R, veredicto) |
| `validate_engine_2.4.0_check_5000reps.txt` | los escenarios que salieron fuera, repetidos con 5000 réplicas (11,3 min) |
| `validate_engine_1000reps.*` | la de la 2.0.0 |

**Cómo se lee.** Todo se calcula con las funciones de la app, sin
reimplementar nada: `analyse_family()` con un factor, `run_analysis()` (la
tubería entera) con dos factores, réplicas y censurados, y `hedges_g_ci()` para
la g (ya no sale en las tablas). Las réplicas se reparten en bloques de 50 con
`parLapplyLB` y cada bloque fija su semilla (20260929 + 7919 · escenario +
bloque): el resultado no depende del número de núcleos. **Veredicto**: «OK» si
el valor queda a menos de dos errores de Monte Carlo del objetivo
(√(t(1 − t)/R): 0,007 para 0,05 y 0,95 con R = 1000; 0,003 con 5000);
«conservadora» si se sale por el lado seguro; «LIBERAL» / «BAJA» si se sale
por el otro. El error por familia (FWER), la FCR y la cobertura simultánea
tienen objetivo de un lado (≤ 0,05, ≥ 0,95). Con 256 resultados con objetivo,
unos 12 saldrían fuera por azar aunque todo fuera exacto; por eso lo que salió
fuera se repitió con 5000 réplicas.

**Resultado.** 256 resultados con objetivo: 192 OK, 35 conservadores y 29
fuera por el lado malo. Ninguno es un fallo del motor: con 5000 réplicas
cinco desaparecen (Welch en S04 y S13, d_av en S39 y S40: eran azar) y los demás son limitaciones de los métodos, ya
conocidas o documentadas, salvo una nueva (Welch y Games-Howell con un grupo de
3 entre grupos mayores, abajo). Todas las comprobaciones exactas (IC y p que
deben coincidir, N = unidades, análisis que no fallan) dan 0 discrepancias.

## S01–S20: los de la 2.0.0

Mismos diseños y numeración. Welch (medias): error de tipo I de 0,034 a 0,065 y
cobertura de 0,935 a 0,966 (2.0.0: 0,031-0,059 y 0,947-0,973). El 0,065 de S04
es azar: con 5000 réplicas, 0,055 y 0,945 (OK). Lo demás, como en la 2.0.0:

| Esc. | Qué | Esperado | 2.0.0 | 2.4.0 (1000) | 5000 rép. | Veredicto |
|---|---|---|---|---|---|---|
| S04 | Mann-Whitney, 8 (DE 3) frente a 24 (DE 1) | 0,05 | 0,096 | 0,124 | 0,124 | LIBERAL: conocida; la app avisa (`rank_spread_risk()`) |
| S04 | Yuen, mismo diseño | 0,05 | 0,048 | 0,062 | 0,057 | LIBERAL por poco |
| S13 | Welch ANOVA, n 6/12/18 con DE 3/2/1 | 0,05 | 0,056 | 0,065 | 0,053 | OK (azar) |
| S13 | medias recortadas / sus pares (FWER) | 0,05 | 0,077 / 0,075 | 0,086 / 0,077 | 0,071 / 0,060 | LIBERAL: ya en 2.0.0 (grupo de 6 recortado) |
| S13 | Kruskal-Wallis / pares (FWER) | 0,05 | 0,101 / 0,087 | 0,116 / 0,095 | 0,100 / 0,086 | LIBERAL: conocida, con aviso |
| S19 | permutación exacta, DE 1/2/3 | 0,05 | 0,074 | 0,070 | — | LIBERAL: con DE distintas la permutación no es exacta (ya en 2.0.0) |
| S05, S06, S16, S19, S20 | rangos con grupos de 3-4 o DE distintas | 0,05 | 0,000-0,023 | 0,009-0,024 | — | conservadora (discreta) |

Frente al control (S16-S20): FWER 0,031-0,041, cobertura simultánea de las
diferencias 0,959-0,975 y del % de cambio 0,962-0,971, TOST con el cambio real
en el margen 0,2-2,9 %, todo OK. La potencia sigue siendo la de siempre (S17:
Welch 0,279, la ANOVA clásica 0,388; al menos una diferencia con el control,
26 %).

## S21–S23: Games-Howell con 4 grupos de tamaños distintos

| Esc. | Diseño | Qué | Esperado | 1000 rép. | 5000 rép. | Veredicto |
|---|---|---|---|---|---|---|
| S21 | n 3/5/8/12, DE 1, nulo | Welch ANOVA | 0,05 | 0,063 | 0,069 | **LIBERAL** |
| S21 | | Games-Howell, FWER / cob. simultánea | ≤ 0,05 / ≥ 0,95 | 0,073 / 0,927 | 0,076 / 0,924 | **LIBERAL / BAJA** |
| S21 | | medias recortadas / pares | 0,05 | 0,077 / 0,066 | 0,073 / 0,058 | LIBERAL |
| S21 | | Kruskal-Wallis / pares | 0,05 | 0,035 / 0,015 | 0,041 / 0,023 | OK-conservadora |
| S22 | n 3/5/8/12, DE 2/1,5/1/1, nulo | Welch ANOVA | 0,05 | 0,071 | 0,076 | **LIBERAL** |
| S22 | | Games-Howell, FWER / cob. simultánea | ≤ 0,05 / ≥ 0,95 | 0,073 / 0,927 | 0,080 / 0,920 | **LIBERAL / BAJA** |
| S22 | | medias recortadas / pares | 0,05 | 0,071 / 0,061 | 0,084 / 0,067 | LIBERAL |
| S22 | | Kruskal-Wallis | 0,05 | 0,070 | 0,082 | LIBERAL: DE y tamaños distintos, con aviso |
| S23 | n 4/6/8/10, desplazamientos 0/0,5/1/1,5 | Games-Howell, cob. simultánea | ≥ 0,95 | 0,934 | 0,939 | BAJA por poco |
| S23 | | Yuen + Holm, cob. simultánea | ≥ 0,95 | 0,965 | 0,963 | OK |

**Hallazgo nuevo (no es un fallo del motor).** Con un grupo de **3** unidades
entre grupos mayores, la prueba de Welch y Games-Howell rechazan de más:
0,069-0,076 la global y 0,076-0,080 el FWER de los pares, también con varianzas
iguales (la ANOVA clásica, 0,053 en S21). No es del código: la global es
`stats::oneway.test(var.equal = FALSE)` tal cual y Games-Howell ya se comprobó
frente a R en la evaluación del 28-09. Es la aproximación de Welch-Satterthwaite
de los grados de libertad, que falla cuando un grupo aporta 2 gl a una varianza
que pesa mucho. Con tres grupos de 3 (S16, S19, S20) no pasa (0,034-0,042),
ni con el grupo más pequeño de 4 (S23 queda en 0,939, cerca). La
evaluación del 28-09 solo lo había visto de lejos (N4, 0,935 con grupos de 4 y
DE distintas, «queda por comprobar»). Ejemplo reproducible:

```
Rscript Developer/Numora/tests/simulation/validate_engine.R --reps=5000 --scenario=S21,S22
```

Queda anotado para decidir (ver «Lo que queda»); no se ha tocado el motor.

## S24–S33: dos factores (Welch-James, `run_analysis()`)

Tasa de rechazo de A / B / A×B. La F clásica de tipo II (la misma tabla,
`P_classical`) va de referencia.

| Esc. | Diseño | Esperado | Welch-James | F clásica | Veredicto |
|---|---|---|---|---|---|
| S24 | 2×2, 3 por celda, DE 1, nulo | 0,05 | 0,025 / 0,041 / 0,032 | 0,042 / 0,063 / 0,046 | OK-conservadora |
| S25 | 2×2, n 2/3/4/6, nulo | 0,05 | 0,040 / 0,038 / 0,045 | 0,050 / 0,040 / 0,055 | OK |
| S26 | 2×2, 3 por celda, una celda DE 3 | 0,05 | 0,065 / 0,064 / 0,052 | 0,087 / 0,093 / 0,074 | LIBERAL en A y B: conocida (N2: 0,06 / 0,06 / 0,05); la clásica, peor |
| S27 | 2×2, 6 por celda, una celda DE 3 | 0,05 | 0,060 / 0,056 / 0,051 | 0,075 / 0,074 / 0,062 | OK |
| S28 | 2×3, 3 por celda, DE 1 | 0,05 | 0,034 / 0,037 / 0,037 | 0,055 / 0,054 / 0,055 | OK-conservadora |
| S29 | 2×3, n 3/4/5/3/4/5, una celda DE 3 | 0,05 | 0,042 / 0,038 / 0,033 | 0,044 / 0,037 / 0,034 | OK |
| S30 | 2×2, 3 por celda, cruce puro ±1 | 0,05 / 0,05 / potencia | 0,047 / 0,036 / **0,811** | 0,074 / 0,056 / 0,872 | OK |
| S31 | 2×3, 4 por celda, efecto de A = 1 | potencia / 0,05 / 0,05 | **0,606** / 0,048 / 0,051 | 0,638 / 0,056 / 0,059 | OK |
| S32 | 2×2, 2 por celda (F clásica) | 0,05 | 0,051 / 0,044 / 0,059 | igual | OK (usada la clásica en 1000/1000) |
| S33 | 2×3, 2 por celda (F clásica) | 0,05 | 0,053 / 0,059 / 0,059 | igual | OK (1000/1000) |

Welch-James se usó en las 1000 réplicas de S24-S31, y la F clásica en todas las
de S32-S33, como dice N2.

## S34–S38: cobertura de los tamaños del efecto, dos grupos

| Esc. | Diseño | d_av | g de Hedges | AKP (bootstrap) | PS | IC de Welch | IC de Hodges-Lehmann |
|---|---|---|---|---|---|---|---|
| S34 | 3 + 3, DE 1, δ = 1 | 0,959 | 0,943 | — (n < 10) | **0,925** (5000: 0,928) | 0,969 | no estimable (p mín. 0,1) |
| S35 | 3 + 3, DE 1, δ = 2 | 0,965 | 0,955 | — | 0,972 | 0,963 | no estimable |
| S36 | 6 + 3, DE 1 y 2, δ = 1 | 0,955 | — | — | 0,945 | 0,948 | **0,905** |
| S37 | 10 + 10, DE 1, δ = 0,8 | 0,950 | 0,950 | 0,955 | 0,960 | 0,952 | 0,970 |
| S38 | 12 + 12, DE 1, δ = 1,5 | 0,955 | 0,954 | 0,967 | 0,964 | 0,949 | 0,953 |

Esperado 0,95 en todo. Sesgo relativo de d_av: de −1 % a +4 %; de g, de 0 a
+3 %; de la AKP, +18 % con 10 + 10 y δ = 0,8 y 0 % con 12 + 12 (la AKP no
lleva corrección de muestra pequeña). El IC de d_av excluye el 0 exactamente
cuando la p de Welch < 0,05 en las 5000 réplicas.

- **PS con 3 + 3 y δ = 1 (0,925)**: conocida. N8 dio 0,940 con 10 000 réplicas
  (el IC de Newcombe con tres unidades, lejos de 0,5); con 20 000 réplicas
  aparte, y con `prob_superiority()` y `analyse_family()` dando el mismo IC en
  todas, 0,938. El 0,925 es esa limitación más algo de azar.
- **Hodges-Lehmann con 6 + 3 y DE 1 y 2 (0,905)**: conocida. Con varianzas
  distintas no hay un desplazamiento puro y la prueba de Mann-Whitney que el IC
  invierte no es válida (lo mismo que S04); la app lo avisa con DE y tamaños
  distintos.

## S39–S41: tamaños del efecto en las tablas de pares

| Esc. | Diseño | Qué | Por par (≥ 0,95) | Simultánea (≥ 0,95) | Veredicto |
|---|---|---|---|---|---|
| S39 | 4 × 4, medias 0/1,5/0,75/0,75 | d_av, nivel de Games-Howell | 0,988 | 0,935 (5000: **0,945**) | OK con 5000 |
| S39 | | PS, Bonferroni (Holm) | 0,994 | 0,965 | OK |
| S40 | 3 × 10, medias 0/1/0,5 | d_av, nivel de Games-Howell | 0,973 | 0,931 (5000: **0,948**) | OK con 5000 |
| S40 | | AKP, Bonferroni (Yuen + Holm) | 0,976 | 0,939 (5000: 0,954) | OK |
| S40 | | PS, Bonferroni (Mann-Whitney + Holm) | 0,979 | 0,944 (5000: 0,965) | OK |
| S41 | n 4/6/8/10, DE 1/1/2/2 | d_av, nivel de Games-Howell | 0,989 | 0,946 | OK |
| S41 | | PS, Bonferroni (Holm) | 0,994 | 0,969 | OK |

El IC de d_av excluye el 0 exactamente cuando Games-Howell declara el par
significativo: 0 discrepancias en 15 000 pares (30 000 y 15 000 con 5000
réplicas). Con Yuen y Mann-Whitney no tiene por qué coincidir (bootstrap y
Newcombe, N4): 276 y 41 de 3000 pares en S40, 74 de 6000 en S41.

## S42–S45: Hodges-Lehmann con empates (datos enteros)

| Esc. | Datos | Mann-Whitney | Cobertura del IC | IC sin IC | IC y p discrepan |
|---|---|---|---|---|---|
| S42 | 0-4, 11 + 11, nulo | 0,048 (OK) | 0,952 (OK) | 0 % | 0 |
| S43 | 0-4, 11 + 11, δ = 1 | potencia 0,346 | 0,958 (OK) | 0 % | 0 |
| S44 | 0-2, 10 + 12, nulo | 0,031 (conservadora) | 0,969 (conservadora) | 0 % | 0 |
| S45 | normal redondeada, 12 + 12, δ = 1 | potencia 0,460 | 0,955 (OK) | 0 % | 0 |

Como en N8: la prueba es exacta condicionada a los empates y el IC que la
invierte cubre al menos el 95 % (los límites abiertos se tienen en cuenta).

## S46–S48: réplicas técnicas promediadas por unidad

`run_analysis()` con columna de identificador y «réplicas técnicas»; las filas
se barajan (las de una unidad no tienen por qué ir juntas).

| Esc. | Diseño | Welch sobre las medias | Cobertura / FWER | N ≠ unidades | Filas como unidades (referencia) |
|---|---|---|---|---|---|
| S46 | 2 × 4 unidades × 3 réplicas, DE 1 / 1, nulo | 0,042 (OK) | IC 0,958 (OK) | 0 | 0,201 |
| S47 | 3 × 4 × 2-4 réplicas, DE 1 / 2, nulo | 0,045 (OK) | FWER 0,051, cob. 0,949 (OK) | 0 | 0,123 |
| S48 | 2 × 5 × 2-4 réplicas, DE 0,5 / 1, δ = 1 | potencia 0,429 | IC 0,965 (conservadora) | 0 | 0,648 |

Promediar las réplicas mantiene el nivel; analizar las filas como si fueran
unidades (la pseudorreplicación que quitó la 2.2.0) rechaza una nula verdadera
del 12 al 20 % de las veces.

## S49–S51: varias respuestas con dos grupos (N5)

| Esc. | Diseño | Qué | Esperado | Resultado | IC sin 0 con p corregida ≥ 0,05 |
|---|---|---|---|---|---|
| S49 | 3 respuestas, 3 + 3, todas nulas, Holm | FWER / cob. simultánea (IC 98,3 %) | ≤ 0,05 / ≥ 0,95 | 0,024 / 0,976 | 0 (y 0 con d_av) |
| S50 | 5 + 5, δ 1,5/1/0, Holm | FWER (la nula) / cob. simultánea | ≤ 0,05 / ≥ 0,95 | 0,015 / 0,968 | 0 (y 0 con d_av) |
| S51 | 10 + 10, δ 1/0,5/0, BH (exploratoria) | FCR de los IC (95-98,3 %) | ≤ 0,05 | 0,031 | 0 (y 0 con d_av) |

En S50, 20 de 3000 respuestas fueron significativas por Holm con el 0 dentro
del IC de Bonferroni: es lo que permite Holm, y la frase lo avisa (N5).

## S52–S55: censurados con un LD común (N8)

`run_analysis()` con la columna marcada para rangos («<0,xxxx» con un límite
común); lognormales, LD en el cuantil q de la distribución sin efecto.

| Esc. | Diseño | Esperado | Como empate (2.4.0) | Declarados ausentes (antes) |
|---|---|---|---|---|
| S52 | 8 + 8, q = 0,3, nulo | 0,05 | 0,054 (OK) | 0,033 |
| S53 | 8 + 8, q = 0,5, nulo | 0,05 | 0,041 (OK) | 0,018 |
| S54 | 8 + 8, q = 0,3, δ = 1,2 en log | potencia | **0,575** | 0,305 |
| S55 | 3 × 8, q = 0,4, nulo (Kruskal-Wallis) | 0,05 | 0,039 (OK) | 0,037 |

El análisis no falló en ninguna réplica (0 de 4000).

## S56: medias iguales con asimetría y dispersión distintas (auditoría del 16-10, NA-3)

Tres grupos de 5 lognormales con la misma media (10) y DE del logaritmo 0,3,
0,6 y 1,0 (CV del 31, 66 y 131 %): la asimetría y la dispersión crecen a la
vez. Estimando de medias, como en la app por defecto; la permutación es la que
la app enseña como comprobación (F de Welch studentizada, aquí con 999).
Ejecutado aparte, con 2000 réplicas (unos 12 s con 24 núcleos):

```
Rscript Developer/Numora/tests/simulation/validate_engine.R --reps=2000 --scenario=S56
```

| Qué | Esperado | 2000 rép. | Veredicto |
|---|---|---|---|
| Welch ANOVA | 0,05 | 0,124 | **LIBERAL** |
| Games-Howell, FWER / cob. simultánea | ≤ 0,05 / ≥ 0,95 | 0,120 / 0,879 | **LIBERAL / BAJA** |
| permutación (Welch studentizada) | 0,05 | 0,151 | **LIBERAL** |
| la permutación también rechaza, entre los falsos positivos de Welch | — | 0,956 (de 249) | coinciden al equivocarse |
| confianza «baja», entre los falsos positivos de Welch | — | 0,606 (151 de 249) | la avisa NA-3 |
| motivo `conf_skew_spread`, en todas las réplicas | — | 0,789 (de 2000) | |

Coincide con la auditoría (0,131, 0,869 y 0,16 con el proceso entero de
`run_analysis()`). Por eso los textos de la permutación ya no dicen que
coincidir con ella confirme el resultado (NA-4), y la explicación de la prueba
global da este número junto al de Welch. La regla de confianza que proponía la
auditoría (asimetría > 1 y cociente de varianzas ≥ 4) no saltaba aquí: la
asimetría solo se calcula con 8 unidades o más por grupo. Por eso la señal que
se decidió el 17-10 (NA-3) no calcula la asimetría: con el estimando de medias,
la confianza baja a «baja» (motivo `conf_skew_spread`, que propone analizar el
logaritmo) cuando todos los valores son mayores que 0, el cociente de varianzas
entre grupos es ≥ 4 y algún grupo tiene un CV (DE / media) mayor del 50 %
(`skew_spread_risk()`, `Numora/R/stats_design.R`). Con grupos de 5 salta en el
79 % de las réplicas y en el 61 % de los falsos positivos de Welch (151 de
249; ninguno de ellos sale «baja» por otro motivo sin este). No cambia ningún p
ni ningún intervalo.

## Lo que queda

- **Welch y Games-Howell con un grupo de 3 entre grupos mayores** (S21, S22):
  0,07-0,08 en lugar de 0,05. Opciones para decidir: un aviso cuando el grupo
  más pequeño tiene 3 y los tamaños son distintos (como el de rangos con DE y
  tamaños distintos), o mencionarlo en la explicación de la prueba global. No
  se ha tocado el motor.
- Las limitaciones que ya estaban (rangos con DE y tamaños distintos, medias
  recortadas con un grupo de 6 muy variable, permutación con DE distintas, PS
  con 3 + 3, Welch-James con una celda de DE triple y 3 por celda) siguen igual.
- **Medias iguales con asimetría y dispersión distintas** (S56): decidido el
  17-10 y hecho (NA-3). Welch sigue en 0,12 y la permutación en 0,15 con grupos
  de 5, pero la confianza diagnóstica de las medias baja a «baja» con datos
  positivos, cociente de varianzas ≥ 4 y algún grupo con CV > 50 %: el 61 % de
  los falsos positivos de Welch sale así (sección S56). No se ha tocado el
  motor de las pruebas.
