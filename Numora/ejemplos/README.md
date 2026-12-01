# Ejemplos sintéticos de reactores / Synthetic reactor examples

*English below.*

Dieciséis ficheros de ejemplo. **Todos los valores son inventados**: no proceden
de ningún experimento real. Se abren en Numora con **Cargar un ejemplo**, o
como cualquier otro fichero.

- Cuatro **Excel para Numora** exportados por BioTracker de sus propios ejemplos
  sintéticos (`Developer/Numora/herramientas/make_bt_examples.R`, que no se entrega con la
  aplicación, los rehace).
- Nueve **CSV** genéricos (uno por tipo de reactor, un BMP con seis réplicas,
  un BMP con la masa de inóculo como covariable,
  un BMP repetido con tres inóculos, botellas con cinco dosis, reactores
  antes y después de un cambio y digestores seguidos en el tiempo), generados con
  semilla fija por `make_fixtures.R` (tampoco se entrega).

## `biotracker_airlift.xlsx`: un reactor de BioTracker en dos etapas

Un solo reactor airlift (metano a ectoína) muestreado en dos etapas de
salinidad, NaCl 3 % y 6 %: **35 filas de una única unidad** (18 en la etapa 1 y 17 en la 2), con el estado
estacionario marcado.

- Numora propone la Unidad como identificador y la Etapa como factor: es un
  solo reactor, así que en «2 · Variables» se elige **«Un solo reactor:
  describir sus etapas»**.
- La biomasa crece durante la etapa 1: sale sin p y con aviso de deriva. Las
  demás variables se comparan entre etapas con el modelo de la
  autocorrelación, con la etiqueta «Solo describe este reactor».

## `biotracker_bmp.xlsx`: ensayo BMP de BioTracker

9 botellas: celulosa (control positivo) y dos algas, tres de cada una. Una
fila por botella, con las etiquetas y unidades de la hoja `variables`.

- Numora reconoce el Excel para Numora: tarjeta **Origen**, unidad = Unidad,
  factor = Tratamiento.
- La celulosa es el control positivo: valida el ensayo y no se propone como
  nivel de referencia.

## `biotracker_botellas.xlsx`: botellas de BioTracker muestreadas en el tiempo

15 botellas (sin dosis, tres dosis de metanol y etanol como control positivo)
muestreadas 8 veces: **120 filas, pero 15 unidades**.

- Numora propone la Unidad como unidad experimental y el Día como tiempo.
  Cada botella es una curva: en «2 · Variables» se pueden elegir las
  **«Curvas»** (tres botellas por condición, el mínimo), o construir un valor
  por botella en «3 · Depuración», con el filtro de estabilidad como «Valor de
  cada unidad» («Últimas observaciones» con 1 deja el último muestreo;
  «Tramos estables», la media de su estado estacionario).

## `biotracker_salinidad.xlsx`: botellas de BioTracker a cuatro salinidades

El caso de la presentación *Del reactor al resultado*, que recorre BioTracker,
Numora y MOSAIC con las mismas muestras. 15 botellas de un cultivo metanótrofo
halotolerante con un 8 % de CH4 en el espacio de cabeza: NaCl 1,5, 6 y 9 %, el
3 % del cultivo como control positivo y 3 botellas sin inóculo, muestreadas 8
veces en 7 días: **120 filas, pero 15 unidades**.

- Respuesta: «CH4 consumido (mg)». En «3 · Depuración», «Últimas
  observaciones» con 1 deja el último muestreo de cada botella.
- El 3 % es la condición del cultivo: se elige como «Nivel de referencia
  (control)», aunque BioTracker lo marque como control positivo. Las botellas
  sin inóculo van a «Controles de validación (fuera de las comparaciones)».
- Al 9 % se consume en torno a un 30 % menos de CH4 que al 3 %; el 1,5 % y el
  6 % no se distinguen de él con tres botellas.
- El mismo experimento está en los ejemplos de BioTracker (*Botellas:
  salinidad y consumo de metano*) y su 16S en los ejemplos de MOSAIC.

## `bmp.csv`: ensayo BMP (una fila por botella)

12 botellas: celulosa (control positivo) y tres sustratos (Lodo A, Lodo B,
Paja), tres botellas de cada uno. Cada fila es ya una **unidad experimental**
(una botella con sus resultados finales: BMP, CH4 neto y bruto, eliminación de
SV, B0 y k). No hay columnas de tiempo y el código de botella no se repite.

- Numora propone `material` como factor y las tres primeras respuestas
  continuas.
- El análisis se hace directamente sobre 12 unidades, sin ninguna declaración.

## `bmp_codigestion.csv`: BMP de una codigestión, seis botellas por mezcla

24 botellas: lodo solo y lodo con 10, 20 y 30 % de grasa (base SV), seis de
cada. Una fila por botella con su BMP y su k; cada fila es ya una unidad.

- Numora propone `mezcla` como factor y el lodo solo como referencia.
- Con seis réplicas por grupo hay análisis de **sensibilidad** (estimador
  robusto y sin extremos): la pestaña «Sensibilidad» de Resultados. Una
  botella del 30 % (C24) está en parte inhibida: el análisis principal la
  conserva y un escenario la deja fuera, para ver si la conclusión depende
  de ella.

## `bmp_inoculo_covariable.csv`: BMP con la masa de inóculo como covariable

24 botellas: tres sustratos (lodo solo y con 10 y 20 % de grasa), a 35 y
55 °C, sin y con pretratamiento térmico, dos botellas de cada combinación.
Cada botella recibió una masa de inóculo algo distinta (de 9 a 15 g SV) y
lleva sus AGV iniciales.

- La masa de inóculo mueve el BMP unos 14 NmL/g SV por gramo: comparados sin
  más, los sustratos no se distinguen (p = 0,09).
- Con `inoculo (g SV)` como **Covariable** en «2 · Variables» y «Comparar
  los grupos ajustando por la covariable (ANCOVA)», las pendientes son
  paralelas (p = 0,59) y los sustratos con grasa quedan por encima del lodo
  solo (p ajustadas < 0,002).
- Con «Efecto de cada predictor (regresión múltiple)» y las dos columnas
  numéricas, el VIF señala que masa y AGV van juntas.
- Con `temperatura` como segundo factor y `pretratamiento` como **Tercer
  factor**, el modelo de tres factores (dos botellas por celda: F clásica).

## `bmp_tres_inoculos.csv`: el mismo BMP con tres inóculos (bloques)

27 botellas: tres sustratos (lodo solo y con 10 y 20 % de grasa), montados
tres veces, una con cada inóculo, con tres botellas por sustrato e inóculo.

- El inóculo mueve todas las botellas de su tanda (de −35 a +45 NmL/g SV), más
  de lo que difieren los sustratos.
- Sin bloque, dos de las tres diferencias se pierden en esa variación
  (p = 0,22).
- Con `inoculo` como **Bloque** en «2 · Variables», se comparan
  los sustratos dentro de cada inóculo y las tres diferencias salen claras
  (p < 0,002).

## `botellas_metanol_dosis.csv`: cinco dosis de metanol

15 botellas, tres por dosis (0; 0,5; 1; 2 y 4 g/L de metanol), con el CH₄
acumulado y los AGV de cada una.

- Con `metanol (g/L)` como factor y **«dosis numérica»**:
  - el CH₄ cae unos 26 mL por cada g/L, con su intervalo;
  - los AGV suben unos 67 mg/L por g/L;
  - en las dos, una recta basta.
- La dispersión del CH₄ crece con la dosis, y Numora avisa de que, con tres
  botellas por dosis, la pendiente puede ser algo liberal.
- Con **«Correlación entre respuestas»** en el paso 4, AGV y CH₄ van juntos
  (Spearman −0,84).

## `bottles_6x5.csv`: ensayo en botellas (una fila por botella y muestreo)

6 botellas (3 de lodo solo, control negativo; 3 de lodo + FeCl3) muestreadas
5 veces (días 0, 3, 7, 14 y 21): **30 filas, pero solo 6 unidades**. Es el
caso que motivó la fase 0: antes Numora lo analizaba como 30 botellas (Welch
con N = 30).

- Numora reconoce `fecha`, `hora` y `tiempo_d` como columnas de tiempo y
  `botella` como identificador, y no los preselecciona.
- Sin identificador de unidad, el análisis queda **bloqueado** y se explica por
  qué. Aquí no se puede declarar «cada fila es una unidad independiente»: la
  columna `botella` vuelve en cada muestreo (B1…B6 en los cinco días), así que
  los datos lo contradicen, y Numora pide elegirla como identificador.
- Con `botella` como identificador, cada botella es una serie temporal:
  promediar la curva no se ofrece. Con tres botellas por tratamiento se pueden
  comparar las **«Curvas»** (nivel y tendencia, con 4 grados de libertad); si
  no, se construye un valor por botella (un *endpoint*: valor final, máximo,
  velocidad, área bajo la curva) en BioTracker o a mano y se analiza esa tabla
  de 6 filas. Por ejemplo, quedarse con el último muestreo (`fecha` =
  2026-03-23, día 21).
- La declaración «cada fila es una unidad independiente» existe para el
  muestreo destructivo (una botella distinta abierta en cada momento, sin una
  columna que se repita en cada muestreo); consta en el informe y rebaja la
  confianza.

## `continuous_reactor.csv`: reactor continuo (una fila por muestreo)

Un único reactor (R1) en tres etapas, 8 muestreos del estado estacionario en
cada una: **24 filas de una sola unidad**. El código de muestra (`sample_id`)
no se repite, pero todas las filas son el mismo reactor medido una y otra vez.
Dos valores de AGV están por debajo del límite de detección y aparecen como
`<LD`.

- Numora reconoce `fecha`, `hora`, `tiempo_d` y `tiempo_etapa_h` como
  columnas de tiempo y propone `etapa` como factor.
- Con `sample_id` como identificador, las filas son únicas pero están situadas
  en el tiempo: el análisis queda bloqueado hasta que se diga de dónde salen.
  Cada fila **no** es una unidad independiente: comparar etapas de un mismo
  reactor con un test de grupos independientes da p-valores demasiado
  optimistas.
- La opción **«Un solo reactor: describir sus etapas»**
  (o `experimento` como identificador, que nombra ese único reactor) compara
  las etapas con un modelo que tiene en cuenta la autocorrelación entre
  muestreos seguidos. El resultado lleva la etiqueta «Solo describe este
  reactor»: dice cuánto cambió este reactor, no si otro respondería igual.
- La columna `AGV (mg/L)` aparece marcada con sus 2 valores censurados. Numora
  nunca los sustituye por el límite, su mitad o cero: hay que resolverlos en
  origen o declararlos ausentes, y la decisión consta en el informe.

## `reactores_antes_despues.csv`: los mismos reactores antes y después

Seis reactores de lecho percolador con biogás, cada uno medido en estado
estacionario antes y después de añadir oligoelementos: **12 filas, 6
unidades**, con el CH₄ del biogás y la productividad de CH₄.

- Con `condición` como factor y `reactor` como identificador, cada reactor
  aparece en las dos condiciones y Numora pregunta qué son: con **«Las mismas
  unidades en cada condición (pareado)»** compara cada reactor
  consigo mismo.
- Los reactores difieren mucho más entre sí que lo que cambia cada uno:
  pareado, el CH₄ sube 1,9 puntos [1,4; 2,4] y la productividad 0,31 L/L·d
  [0,11; 0,51] (p ajustadas < 0,005); comparados como grupos, ninguna
  diferencia sale (p ≈ 0,6).
- Con el estimando de rangos, seis pares no bastan para dos respuestas con
  Holm (la p exacta mínima es 0,031), y Numora lo avisa.

## `reactores_curvas.csv`: digestores seguidos en el tiempo (curvas)

Doce digestores en tres condiciones (control, Fe y Fe + Ni), cuatro de cada
una, muestreados en 8 días a lo largo de cuatro semanas (dos muestreos
perdidos): **94 filas, 12 unidades**, con el rendimiento de CH₄ y el pH.

- Con `reactor` como identificador y `día` como tiempo, cada reactor es una
  curva y Numora ofrece **«Curvas»**: modelo mixto con nivel y pendiente
  propios de cada reactor y 9 grados de libertad (12 reactores − 3
  condiciones).
- Con «Cada condición frente a la referencia» (control): el rendimiento crece
  1,9 mL/g SV por día más con Fe + Ni [0,7; 3,1] (p ajustada = 0,003); con Fe
  solo, nada claro. El nivel en el tiempo medio de Fe + Ni queda por encima
  (+25 mL/g SV) pero, con cuatro reactores por condición y corregido por las
  dos comparaciones, no se distingue (p ajustada = 0,19). El pH no cambia.

## Tanda 2a: recuentos, categorías y curvas no lineales

Tres CSV más, generados con semilla fija por
`Developer/Numora/herramientas/make_examples_t2a.R` (no se
entrega con la aplicación).

### `placas_fitotoxicidad.csv`: germinación, colonias y contaminación por placa

32 placas Petri: agua (la referencia) y digestato al 10, 25 y 50 %, ocho de
cada; una fila por placa con 20 semillas sembradas, las germinadas, las
colonias de hongos y si la placa se contaminó (sí / no).

- En «2 · Variables», **Tipo de respuesta**: «Éxitos de n ensayos» con
  `germinadas` y la columna de ensayos `semillas` (modelo binomial: la
  germinación baja con el digestato; las placas varían más de lo binomial,
  dispersión 1,8, y los intervalos lo tienen en cuenta); «Recuento» con
  `colonias de hongos` (Poisson, razón de tasas: unas cuatro veces más
  colonias con el 50 %); o «Categoría» con `contaminación`.
- Con ocho placas por tratamiento alguna frecuencia esperada de
  `contaminación` es menor que 5: responde la prueba exacta de Fisher y se
  avisa.

### `ensayo_inhibicion.csv`: inhibición por amonio en dos inóculos

48 botellas: ocho dosis de amonio (0 a 8 g N/L), tres botellas por dosis y
inóculo; el CH₄ producido baja de un plateau a otro.

- Con `amonio (g N/L)` como factor (se lee como dosis), `inóculo` como
  segundo factor y la forma **«Log-logística de 4 parámetros (EC50)»**: una
  curva por inóculo. La EC50 del inóculo A es 2,2 g N/L [1,9; 2,6] (IC por
  perfil); la del B, 1,8 veces mayor [1,4; 3,3] (prueba F de modelos
  anidados, p < 0,001).

### `bmp_cinetica.csv`: CH₄ acumulado de un BMP (Gompertz)

8 botellas (lodo y lodo + grasa, cuatro de cada) muestreadas en 10 días:
80 filas, 8 unidades.

- Con `botella` como identificador, `día` como tiempo y «Curvas», en
  «4 · Análisis» la forma **«Gompertz modificado (P, Rm, λ)»**: una curva por
  botella. La grasa sube el potencial P en unos 125 mL/g SV y alarga la
  latencia λ unos 2,4 días; la velocidad máxima Rm no cambia.

---

## English

Sixteen example files. **Every value is invented**: none comes from a real
experiment. Open them in Numora with **Load an example**, or like any other
file.

- **`biotracker_airlift.xlsx`, one BioTracker reactor in two stages.** One
  airlift reactor sampled through two salinity stages (NaCl 3 % and 6 %): 35
  rows of a single unit (18 in stage 1 and 17 in stage 2). Step 2 offers «One reactor: describe its stages»
 ; the biomass, growing during stage 1, gets no p-value and a
  drift warning.
- **`biotracker_bmp.xlsx`, BMP test from BioTracker.** An Excel for Numora
  exported by BioTracker from its synthetic BMP example: 9 bottles, cellulose
  (positive control) and two algae. One row per bottle, with labels and units.
- **`biotracker_botellas.xlsx`, bottles from BioTracker.** 15 bottles sampled 8
  times: 120 rows but 15 units. Each bottle is a curve: step 2 offers
  «Curves» (three bottles per condition, the minimum), or one value per bottle
  can be built with the stability filter of step 3, used as "Value of each
  unit".
- **`biotracker_salinidad.xlsx`, BioTracker bottles at four salinities.** The
  case of the presentation *Del reactor al resultado*, which goes through
  BioTracker, Numora and MOSAIC with the same samples: 15 bottles of a
  methanotrophic culture (NaCl 1.5, 6 and 9 %, the culture's 3 % as positive
  control, 3 without inoculum) sampled 8 times: 120 rows, 15 units. Take
  "CH4 consumed (mg)", keep the last sampling of each bottle in step 3, choose
  the 3 % as "Reference level (control)" and put the bottles without inoculum
  in "Validation controls (left out of the comparisons)". At 9 % about 30 %
  less CH4 is consumed than at 3 %; 1.5 % and 6 % cannot be told apart from
  it with three bottles.
- The four Excel files are rebuilt by `Developer/Numora/herramientas/make_bt_examples.R`; the
  nine CSV files (one per kind of reactor, a BMP with six replicates, a BMP
  with the inoculum mass as a covariate, a BMP
  repeated with three inocula, bottles with five doses, reactors before
  and after a change and digesters followed over time), by
  `make_fixtures.R` (neither is
  handed out with the application).

- **`bmp.csv`, BMP test, one row per bottle.** 12 bottles (cellulose as the
  positive control and three substrates, three bottles each). Every row is
  already an experimental unit, with no time column: the analysis runs on 12
  units without any declaration.
- **`bmp_codigestion.csv`, BMP of a co-digestion.** 24 bottles: sludge alone
  and with 10, 20 and 30 % grease, six of each, one row per bottle. Six
  replicates per group give a sensitivity analysis (robust estimand and
  extremes left out), the «Sensitivity» tab of Results; one partly inhibited
  30 % bottle (C24) is kept by the primary analysis and left out by one
  scenario.
- **`bmp_inoculo_covariable.csv`, BMP with the inoculum mass as a
  covariate.** 24 bottles: three substrates × two temperatures × two
  pretreatments, two of each, with the inoculum mass (9 to 15 g VS) and the
  initial VFA of each bottle. Compared as they are, the substrates cannot be
  told apart (p = 0.09); with `inoculo (g SV)` as a **Covariate** (ANCOVA) the
  slopes are parallel and the substrates with grease lie above sludge alone
  (adjusted p < 0.002). It also serves for the multiple regression (the VIF
  shows that mass and VFA go together) and, with `temperatura` and
  `pretratamiento`, for the three-factor model.
- **`bmp_tres_inoculos.csv`, the same BMP with three inocula.** 27 bottles:
  three substrates set up three times, once with each inoculum. The inoculum
  moves every bottle of its run more than the substrates differ. Without a
  block two of the three differences are lost (p = 0.22); with `inoculo` as
  the **Block** the three come out clearly (p < 0.002).
- **`botellas_metanol_dosis.csv`, five doses of methanol.** 15 bottles, three
  per dose, with the cumulative CH₄ and the VFA. With «numeric dose» the CH₄ falls about 26 mL per g/L and the VFA rise about 67 mg/L per
  g/L, with a line enough for both; with «Correlation between responses»,
  VFA and CH₄ go together (Spearman −0.84).
- **`bottles_6x5.csv`, batch bottles, one row per bottle and sampling.** 6
  bottles sampled 5 times: 30 rows but only 6 units. Numora recognises the time
  columns and the bottle identifier and never preselects them. Without a unit
  identifier the analysis is blocked, and every row cannot be declared an
  independent unit: the `botella` column comes back at every sampling, so the
  data contradict it and Numora asks for it as identifier. With `botella` as
  identifier each bottle is a time course, and averaging the curve is not
  offered: with three bottles per treatment their «Curves» can be compared
  (level and trend, 4 degrees of freedom); otherwise build one value per bottle (final value, maximum, rate, area) in
  BioTracker or by hand, for example by keeping the last sampling (`fecha` =
  2026-03-23, day 21). The declaration that every row is an independent unit
  exists for destructive sampling (a different bottle opened at each time, with
  no column that comes back at every sampling); it is reported and lowers the
  confidence grade.
- **`continuous_reactor.csv`, one continuous reactor, one row per sampling.**
  One reactor in three stages, 8 steady-state samplings each: 24 rows of a
  single unit. The sample code never repeats, but the rows are the same reactor
  measured again and again: comparing the stages as independent groups gives
  p-values that are too small. «One reactor: describe its
  stages» compares them with a model of the serial correlation between
  samplings, labelled «Describes this reactor only». Two volatile
  fatty acid values are below the detection limit (`<LD`): the column is
  flagged, and Numora never replaces them by the limit, half of it or zero.
- **`reactores_antes_despues.csv`, the same reactors before and after.** Six
  trickle-bed reactors on biogas, each measured at steady state before and
  after adding trace elements: 12 rows, 6 units. With `reactor` as identifier
  and «The same units under each condition (paired)» each
  reactor is compared with itself: the CH₄ content rises 1.9 points [1.4; 2.4]
  and the productivity 0.31 L/L·d [0.11; 0.51] (adjusted p < 0.005); compared
  as groups, neither difference comes out (p ≈ 0.6). With the rank estimand,
  six pairs are not enough for two responses under Holm (the smallest exact p
  is 0.031), and Numora says so.
- **`reactores_curvas.csv`, digesters followed over time (curves).** Twelve
  digesters in three conditions (control, Fe and Fe + Ni), four each, sampled
  on 8 days over four weeks (two samplings lost): 94 rows, 12 units. With
  `reactor` as identifier and `día` as time, each reactor is a curve and Numora
  offers «Curves»: a mixed model with a level and a slope of each reactor's
  own and 9 degrees of freedom. Against the control, the yield grows 1.9 mL/g
  VS per day faster with Fe + Ni [0.7; 3.1] (adjusted p = 0.003); with Fe
  alone, nothing clear. The level of Fe + Ni at the mean time is higher (+25
  mL/g VS) but, with four reactors per condition and corrected for the two
  comparisons, it cannot be told apart (adjusted p = 0.19). The pH does not
  change.
- **Tanda 2a.** Three more CSV files, rebuilt by
  `Developer/Numora/herramientas/make_examples_t2a.R`.
  **`placas_fitotoxicidad.csv`**: 32 Petri dishes (water and digestate at 10,
  25 and 50 %), with the seeds germinated out of 20 (step 2, «Successes out of
  n trials»), the fungal colonies («Count») and contamination yes / no
  («Category», where Fisher's exact test answers). **`ensayo_inhibicion.csv`**:
  CH₄ against ammonium in two inocula; with the four-parameter log-logistic
  shape the EC50 of inoculum A is 2.2 g N/L [1.9; 2.6] and that of B 1.8 times
  higher [1.4; 3.3] (nested-model F test, p < 0.001). **`bmp_cinetica.csv`**:
  cumulative CH₄ of 8 bottles over 10 days; with «Curves» and the modified
  Gompertz of step 4, grease raises the potential P by about 125 mL/g VS and
  lengthens the lag λ by about 2.4 days, with the same maximum rate Rm.
