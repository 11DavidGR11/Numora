# Registro de cambios de Numora

La versión sale en la barra de la app, en el informe y en la trazabilidad
(«Numora x.y.z»). Aquí se anota qué cambia en cada una, sobre todo lo que
puede dar otro resultado con los mismos datos.

## Una p de un reactor que se escribía como α (30-11, dentro de la 2.0.0)

No cambia ningún resultado: solo cómo se escriben las p. En las etapas de un
solo reactor, la tarjeta y la tabla de contrastes escribían «0,050» para una p
ajustada entre 0,0495 y 0,0500, al lado de «Diferencia significativa» (visto
en el material suplementario de un airlift). Ahora, como en el resto de frases
desde NA-13, llevan los decimales que la distinguen de α: «0,0496»
(`ui_reactor.R`). **Pruebas:** `test-un-reactor.R`.

## El informe acepta una sección de BioTracker (30-11, dentro de la 2.0.0)

No cambia ningún resultado. `render_report_html()` pone tal cual, después de
los resultados y antes de los avisos, el HTML que le pasan en
`meta$extra_html`. BioTracker lo usa para la tabla de sensibilidad de
Estadística › Análisis (el mismo análisis con el otro criterio), que hasta
ahora solo salía en su pantalla. Sin él, el informe es el de antes.
**Pruebas:** `test-un-reactor.R`.

## Los nombres y el orden de BioTracker (23-11, dentro de la 2.0.0)

Lo decidido el 13-11 (FA-6 de la evaluación del 13-11-2026,
opción 6a). No cambia ningún resultado.

- **«Analizar»** (antes «Ejecutar análisis»; en inglés, «Analyse», como en BioTracker) y
  **«Descargar informe (HTML)»**.
- **La cabecera:** «local», con el portátil, junto a la marca; el idioma, antes del modo
  oscuro.
- **Recuerda el idioma y el modo oscuro** en el navegador. Para eso arranca siempre en el
  mismo puerto, el 7850 (`numora_port()`, `local_requests.R`; el siguiente libre hasta el
  7859 si está ocupado, nunca los de BioTracker y su móvil, 7820 a 7839; `NUMORA_PORT`
  manda). Antes, uno al azar en cada arranque.
- La guía rápida y sus guiones de captura dicen los nombres nuevos; las capturas aún
  enseñan los de antes.
- **Pruebas:** `test-red-local.R`.

## La revisión del 14-11: pareados, permutación, Holm, la unidad y la referencia de Botellas (23-11, dentro de la 2.0.0)

De la revisión del 14-11 (puntos
RF-11 a 13, 24 a 26, 33, 35, 36, 53 y 55; decididos con David el 22-11). **Puede dar
otro resultado con los mismos datos:** los pareados con «rangos» y datos de pocos
decimales, la permutación de dos grupos con un reparto sin varianza, los pares sin p
y, con un Excel de Botellas de BioTracker, la referencia que se propone.

- **Pareados, «rangos» (RF-11):** las diferencias iguales sobre el papel empatan
  (`snap_diffs`, `stats_paired.R`; también en los Wilcoxon tras Friedman y en el
  guion de R). 1,2 − 0,9 y 0,5 − 0,2 eran distintas por el ruido de la coma
  flotante. Ejemplo de la revisión: p = 0,0391, ahora 0,0625; el peor de 2000 juegos
  sin efecto, 0,6875, ahora 1.
- **Todas las diferencias iguales (RF-12):** sin p con la media y la recortada, y la
  tarjeta dice que no hay variación (antes: «menos de 3 unidades», falso con 6).
- **Un par sin p cuenta en m (RF-13):** en categóricas, dos condiciones enteras en la
  misma categoría tienen la p de Fisher, 1 (el ejemplo de tres condiciones: los otros
  dos pares pasan de 0,0159 a 0,0238); en dos factores y en las demás pruebas, Holm
  cuenta los contrastes sin p y una nota lo dice (`note_twoway_no_p`).
- **Permutación de dos grupos (RF-25 y RF-26):** cuentan todos los repartos, también
  los que dejan un grupo sin varianza (`perm_t2`, `stats_assumptions.R`). 5, 5, 5
  frente a 6, 7, 8: sin p, ahora 0,10; 5, 5, 6 frente a 5, 7, 8: 0,333, ahora 0,40;
  2, 2, 2, 3 frente a 2, 4, 5, 6: 0,118, ahora 0,143. Con tres grupos o más no cambia.
- **Games-Howell con grupos de 2 (RF-35):** un par con menos de 2 grados de libertad
  queda sin p ni intervalo y sin los avisos de R (antes, NaN).
- **La unidad, por el contenido (RF-24):** sin identificador, una columna que repite
  las mismas unidades dentro de una condición se reconoce aunque su nombre no lo diga
  (`content_id_candidates`, `stats_design.R`): aviso `val_unit_no_id_candidate` y
  confianza baja. Las 30 filas de 6 botellas de `bottles_6x5` con las columnas
  «nombre» e «incubación (d)» salían como N = 30, p = 0,43, confianza alta y sin aviso.
- **Paso 2, «Diseño detectado» (RF-53):** con identificador, las fichas y la tabla
  cuentan unidades, y las filas van en letra pequeña.
- **La referencia de Botellas (RF-55):** con un Excel de BioTracker con control
  negativo y positivo, se propone el positivo (la condición del cultivo, el mismo que
  propone BioTracker, SC-503) y el control sin inóculo queda fuera de las
  comparaciones (`default_reference`, `default_validation`, `stats_control.R`). Lo
  propone el paso 4; el motor, sin que se le diga nada, aparta solo los positivos,
  así que Análisis de BioTracker no cambia. En el BMP, la celulosa sigue apartada.
- **Kaplan-Meier con valores negativos (RF-33):** la media sigue siendo la de NADA, y
  un aviso dice que se cuenta desde el menor valor medido (`val_censored_surv_negative`).
- **El CSV de BioTracker (RF-36):** «CH4 consumido (% del inicial)» tiene la unidad
  «%», y «pH (lab)», ninguna.
- **Los cuatro Excel de BioTracker de `ejemplos/` (RF-8 y RF-18):** rehechos con los
  ejemplos de hoy. El airlift tiene 35 muestreos (18 en la etapa 1 y 17 en la 2; el
  texto decía 18), y en los dos de botellas el CO₂ ya no pasa del carbono consumido
  (en el de salinidad, ≈ 0,6 mol por mol de CH₄; antes, del 158 al 182 %). Una prueba
  de BioTracker (`test_ejemplos_app.R`, parte «excel_numora») los rehace en una
  carpeta temporal y los compara.
- **Pruebas:** `test-pareado.R`, `test-complementarios.R`, `test-categoricas.R`,
  `test-twoway.R`, `test-small-n.R`, `test-diseno.R`, `test-biotracker-excel.R` y
  `test-censura-supervivencia.R`.

## Un reactor con una etapa constante, y la concordancia de una sola unidad (07-11, dentro de la 2.0.0)

De la revisión del 07-11 (E3 y E1; en BioTracker, SC-569 y SC-567 de
su registro de cambios científicos). **Puede dar otro resultado con
los mismos datos:** los contrastes de un reactor con una etapa en la que todos los
muestreos valen lo mismo, y la concordancia con todos los pares de una unidad.

- **Una etapa con DE 0 sale del ajuste de varianzas por etapa** (`reactor_fit`,
  `reactor_constant`, `stats_reactor.R`). Antes se quitaba la varianza por etapa a
  todas: la varianza común juntaba los residuos 0 de esa etapa. Ahora las demás
  conservan la suya y, frente a la constante, su media cuenta como un valor exacto
  (el límite de la t de Welch, con los n − 1 grados de libertad de la otra etapa).
  Dos etapas constantes: la diferencia, sin p (razón «constant»). Aviso nuevo
  (`val_reactor_constant`) y una frase en el párrafo de métodos; el guion de R hace
  lo mismo. En 1000 juegos simulados (tres etapas, la tercera constante, las dos
  primeras con la misma media), el contraste entre las dos primeras se rechazaba
  al 5 % en el 8,0 % con 6 muestreos y un AR(1) de ρ = 0,5; ahora, en el 2,7 %.
- **La concordancia (Bland-Altman) nunca da «ok» sin límites**
  (`agreement_analysis`, `stats_agreement.R`): varios pares que son todos de una
  unidad dan el estado «one_unit», sin límites (aviso `t5_ba_one_unit`), y unos
  límites que no son números, «not_estimable» (`t5_ba_not_estimable`). Antes, con
  una sola unidad, los límites salían NaN con el estado «ok».
- **Pruebas:** `test-un-reactor.R` (una etapa constante, dos constantes, los
  límites de correlación frente a una constante, los textos y 150 juegos con
  semilla), `test-guion-r-disenos.R` (el guion coincide con la app) y
  `test-complementarios.R` (Bland-Altman con una unidad).

## Un solo reactor: desde 3 muestreos por etapa, y la correlación límite de los contrastes sin p (04-11, dentro de la 2.0.0)

Viene del boceto de BioTracker del 04-11 (`BOCETOS_NUMORA_POCOS_MUESTREOS_04-11-2026.html`,
decisiones 1b, 2a, 3b y 4a): los estados estacionarios cortos se quedaban sin
p. **Puede dar otro resultado con los mismos datos:** las etapas de 3 a 5
muestreos ahora entran en los contrastes.

- **El mínimo de muestreos por etapa baja de 6 a 3** (`REACTOR_MIN_N`), fijo,
  sin control. El 6 salía de que la simulación de la fase A empezaba en 6.
  Medido con `Developer/Numora/tests/simulation/fase_a/fase_a_pocos.R` (400
  series por escenario, el análisis de la app tal cual, también con muestreos
  cada uno o dos días): con dos etapas, el peor error de tipo I fue 0,030 con
  3, 0,045 con 4, 0,065 con 5 y 0,063 con 6; la cobertura, al menos 0,965 con
  3. Con menos muestreos el límite superior de la autocorrelación sube y el
  método se vuelve más prudente; el precio es la potencia (con 3, una
  diferencia de 1 DE sale significativa como mucho un 2 % de las veces).
  Validado con la regla ya puesta (`fase_a_pocos_app.R`, 1000 series en 57
  escenarios): con dos etapas, el error de tipo I no pasó de 0,036 con 3
  muestreos ni de 0,041 con 4; con 5, 0,065 en el peor caso (muestreos cada
  uno o dos días y correlación 0,8, como con 6). El párrafo de métodos y
  «¿Por qué?» dicen estas cifras.
- **Los contrastes sin p dicen hasta qué correlación serían significativos**
  (`reactor_rho_limit`, columnas `Rho_limit` y `Rho_limit_state`): la
  correlación más alta entre muestreos seguidos, de 0 a 0,99, con la que la
  diferencia seguiría siendo significativa (p < α, sin corregir), con esas dos
  etapas solas y la correlación fija. En la tarjeta («Sería significativa
  (p < 0,05, sin corregir) mientras la correlación entre muestreos seguidos no
  pase de 0,42»), en la tabla de contrastes («Correlación límite»), en el
  párrafo de métodos y en el guion de R (`rho_limite`).
- **Límite conocido, documentado** (README, «¿Por qué?» de la tarjeta y
  `fase_a/LEEME.md`): con tres etapas, muestreos cada uno o dos días y una
  correlación alta (0,8), el error del conjunto de comparaciones llegó a
  0,06–0,08, también con 6 y 8 muestreos.
- **Pruebas:** `test-un-reactor.R` (las etapas de 3, la correlación límite) y
  `test-guion-r-disenos.R` (una etapa de 2 muestreos, igual en el guion).

## «Los n mayores (o menores)» en el paso 3, y una segunda frase de sensibilidad (04-11, dentro de la 2.0.0)

Viene del boceto de BioTracker del 03-11 (`BOCETOS_ESTADISTICA_CRITERIOS_03-11-2026.html`,
decisiones 2a, 3a y 4a). No cambia ningún análisis guardado.

- **Un criterio más en el paso 3, «Los n mayores (o menores)»** (`top` en
  `filter_stable`): las n observaciones mayores (o menores) de cada unidad y,
  con una columna de etapa, de cada etapa; los empates, la primera. Con
  «Una fila por unidad» (por defecto), cada unidad entra con la media de cada
  respuesta en ellas. Elige por el valor, como el MAD: como **valor de cada
  unidad** se declara con un aviso ámbar (sube el valor y compara máximos;
  decidirlo antes de mirar los p), y **no vale como control de calidad**.
  Su frase de métodos: «El valor de cada unidad experimental se definió antes
  del análisis por sus valores máximos, dentro de cada condición
  experimental (…): se conservaron las observaciones que estaban entre las 3
  mayores de cada unidad experimental (…) (12 filas de 35); cada unidad entró
  en el análisis con la media de cada respuesta en esas observaciones».
  Está en la vista previa, se guarda y se reabre con sus valores.
- **«Las n últimas» se pueden juntar en una fila por unidad** cuando se pide
  (`reduce`), como los tramos: BioTracker lo usa para «la media de los n
  últimos». En Numora sola, igual que antes.
- **Una segunda frase de sensibilidad** (`state$filter_sens`): un criterio que
  se repite al lado del principal se dice en el párrafo de métodos («Como
  análisis de sensibilidad, y sin modificar el análisis principal, se repitió
  la estimación conservando …»). Lo pone BioTracker (la media en estado
  estacionario al lado de los n mayores, o un criterio solo como
  sensibilidad).
- **Pruebas:** `tests/testthat/test-n-mayores.R`.

## La correlación sola y los censurados, en el párrafo de métodos (28-10, dentro de la 2.0.0)

No cambia ningún resultado; cambia el párrafo de métodos. Vienen de las
decisiones 1 y 2 del 27-10 de BioTracker.

- **La correlación sola** (solo el módulo «Correlación entre respuestas», sin
  «Descriptivos» ni la comparación de grupos) tiene su párrafo de métodos:
  el programa, la frase de la correlación (y la de dentro de los
  tratamientos), lo excluido, la unidad, los controles de validación y α.
  Antes salía vacío. BioTracker pide ahora así «¿Se relacionan las
  variables?»: con «Descriptivos», Numora hacía también el ANOVA de los
  tratamientos, que es de otra pregunta.
- **Los valores censurados declarados ausentes** (`censored_na`) se dicen en
  el párrafo de métodos de cualquier análisis, con cuántos: «Los valores
  censurados de … (n en total; por debajo o por encima de un límite, como el
  de detección) se dejaron fuera del análisis sin sustituirlos por ningún
  número, por lo que los resultados pueden quedar sesgados». Antes solo lo
  decía el aviso.

## «Botellas» en la correlación, desde BioTracker (27-10, por la noche, dentro de la 2.0.0)

No cambia ningún resultado. Con `unit_noun = "bottle"` en las opciones del
análisis (lo pasa BioTracker en botellas y BMP, donde cada unidad es una
botella), los textos de la correlación que hablan de las unidades dicen
«botella»: «Todas las botellas juntas», «Pocas botellas por tratamiento…»,
«Cada botella menos la media de su tratamiento…», «una fila por botella» y
«lo que varía cada botella». Lo pedía así la decisión 8 del 26-10 y se
había quedado en «unidades». Sin esa opción (Numora sola), como antes.

## Las decisiones del 26-10 en BioTracker (27-10, dentro de la 2.0.0)

Dos cambios que vienen de las decisiones 9 b y D b de BioTracker. **El
primero cambia un resultado con los mismos datos:** la comparación de las
curvas cuando hay un control de validación.

- **Los controles de validación, también fuera de las curvas.** En la
  comparación de grupos ya se apartaban (un control positivo, como la
  celulosa de un BMP); en la de las curvas en el tiempo entraban en el
  modelo y en la corrección por multiplicidad. Ahora se apartan igual (salvo
  el que sea el nivel de referencia, o todos si se pidió incluirlos), y lo
  dice un aviso informativo («Controles de validación fuera de la
  comparación de las curvas…»). No sale la tabla de resumen de los
  controles, que mezclaría los días.
- **La unidad no se repite.** Al poner la unidad junto a una etiqueta que ya
  termina con ella («CH4 consumido (% del inicial)»), no se añade otra vez
  («… (% del inicial) (%)»). BioTracker escribe igual la cabecera del Excel
  para Numora.

## Lo que salió al correr el caso completo (dentro de la 2.0.0)

Cinco cosas que salieron al correr el caso de botellas de principio a fin el
18-10 (`Del reactor al resultado/REVISION.md`, apartado 4). **La última
cambia un resultado con los mismos datos:** el IC de la η² parcial con dos o
tres factores, una covariable o varios predictores.

- **El IC de la η² parcial, con el N total del modelo.** Los límites de la no
  centralidad se pasaban a η² parcial con N = gl1 + gl2 + 1, que es el N de
  un solo factor; con dos factores, los demás términos se llevan grados de
  libertad y ese N es menor. Ahora se usa el N total, como
  `MBESS::ci.pvaf()` y Steiger (2004). Comprobado con una simulación
  (`Developer/Numora/tests/simulation/eta2p/`): en un diseño 3 × 4 con tres
  unidades por celda, el IC del 95 % cubría el 93,8–94,1 % de las veces y
  ahora el 95,3–95,7 %, y es más estrecho en todos los diseños probados. Con
  un factor no cambia nada; la estimación tampoco. Cambia la tabla de dos y
  tres factores, la del ANCOVA y la de la regresión múltiple.
- **Holliger et al. (2016), solo en un BMP.** La frase de los controles de
  validación en Métodos y la bibliografía citaban siempre esa guía, que es de
  ensayos BMP, también en las botellas de metanol. Ahora solo la citan si los
  datos son de un BMP: una columna que se llama BMP, biometano o potencial de
  metano, o que va en metano por gramo de sólidos (NmL CH4/g SV), en su
  nombre, su etiqueta o su unidad.
- **La respuesta que se propone para un Excel de botellas de BioTracker** es
  lo consumido o producido («CH4 consumido (mg)»), no la composición del
  espacio de cabeza con que empieza el fichero («CH4 espacio de cabeza
  (%)»). Si no hay nada consumido ni producido, como en un BMP, la primera
  respuesta, como antes.
- **Una ruta demasiado larga para Windows.** Con 260 caracteres o más (el
  MAX_PATH de Windows, si no están activadas las rutas largas), un CSV se
  leía como «El archivo está vacío» y un Excel mandaba a comprobar el
  formato, la hoja y el separador. Ahora lo dice: «Su ruta es demasiado
  larga para Windows…», con qué hacer. Un archivo que ya no está en su sitio
  también lo dice.
- **Los nombres largos de los grupos no se pisan** en la figura de los
  grupos ni en la de la interacción: se parten en líneas al ancho de cada
  grupo, nunca entre un número y su unidad («3 %»). La leyenda de debajo de
  la figura de los grupos ya no se corta por la derecha, y la de ninguna
  figura al exportarla o en el informe. Al exportar, todo se ajusta al ancho
  elegido (16 cm por defecto; también a 8 o 10 cm).
- Pruebas en `test-effectsize.R`, `test-validacion-externa.R`,
  `test-diseno.R`, `test-biotracker-excel.R`, `test-datos.R` y
  `test-small-n.R`.

## Solo este ordenador (dentro de la 2.0.0)

- **E-1 de la auditoría del 18-10.** Numora escucha en 127.0.0.1, pero el
  navegador deja que cualquier página abierta en él abra un WebSocket a esa
  dirección y ese puerto, y Shiny no miraba de dónde venía: una web que diera
  con el puerto podía manejar la sesión y leer lo cargado en ella, también con
  un nombre suyo que apunte a 127.0.0.1 (DNS rebinding). Ahora la página y el
  WebSocket solo se sirven si Host y Origin, cuando vienen, son 127.0.0.1,
  localhost o [::1] (`R/local_requests.R`): si no, la página da 403 con el
  aviso en los dos idiomas y el WebSocket se cierra antes de dar nada. Abierta
  como siempre, nada cambia. Ningún resultado cambia.
- Pruebas en `test-red-local.R`, y a mano con la app arrancada: 403 con un
  Host o un Origin de fuera, y el WebSocket de otra web o con Origin «null»,
  cerrado tras el primer mensaje de Shiny; desde 127.0.0.1, igual que antes.

## Los ejemplos, en `ejemplos/` (dentro de la 2.0.0)

- Los ejemplos de «Cargar un ejemplo» pasan de `inst/examples/` a
  `ejemplos/`, como en BioTracker: `inst/` es una costumbre de los paquetes de
  R, y Numora no se instala como paquete. Los ejemplos y los resultados no
  cambian.

## La auditoría del 18-10 (dentro de la 2.0.0)

Tres fallos de la auditoría del 18-10 (F-1, F-2 y F-3).
**F-3 puede dar otro
resultado con los mismos datos:** con respuestas censuradas, los p ajustados
de la familia principal cambian.

- **F-1. El aviso «parece un identificador» llega al resultado.** Sin
  identificador elegido, una columna que lo parece (Botella, Réplica…) y se
  repite dentro de una condición daba un aviso en los pasos 2 y 4, pero se
  perdía al analizar: el resultado no lo traía, la confianza no bajaba por
  pseudorreplicación y los métodos decían solo que cada fila se trató como
  una unidad. Ahora:
  - el aviso va con el resultado y da el efecto sobre n: «27 filas en vez de
    las 9 unidades que da Botella»;
  - la confianza de cada respuesta lleva «posible pseudorreplicación» y es
    baja;
  - los métodos nombran la columna: «…cada fila se trató como una unidad
    experimental (27 filas), aunque Botella parecía serlo: con Botella habría
    9 unidades…».
  Los números del análisis no cambian: se sigue analizando cada fila, como
  hasta ahora, porque la columna no se ha elegido.
- **F-2. Botellas numeradas otra vez en cada tratamiento, con lecturas
  técnicas.** Con Botella 1 a 3 en A y otras Botella 1 a 3 en B, y varias
  lecturas de cada una, ninguna clase servía: «independientes» se bloqueaba
  pidiendo un valor por unidad «en BioTracker o a mano», y «pareado»
  emparejaba la botella 1 de A con la 1 de B, que no tienen nada que ver.
  Se decidió bloquear y explicar (la clase nueva, solo si pasa a menudo):
  - el bloqueo dice qué hacer: dar a cada botella su propia etiqueta en el
    fichero (A1, A2, A3, B1…) y volver a cargarlo, y Numora promedia sus
    lecturas; si son muestreos en el tiempo, «Valor de cada unidad» en el
    paso 3;
  - la descripción de «independientes» lo dice también;
  - el aviso del pareado con varias filas por unidad y condición pasa de
    información a aviso, y dice que se empareja por la etiqueta y que, si la
    numeración vuelve a empezar en cada tratamiento, no es un diseño pareado.
  Ningún resultado cambia. No se hizo el punto 4 de la auditoría (dejar fuera
  de las columnas candidatas las que, como «Rep_tecnica», tienen un valor por
  fila dentro de cada identificador): la regla podría descartar la columna
  buena.
- **F-3. Las respuestas censuradas cuentan en su familia con las demás.** Con
  respuestas analizadas con métodos de supervivencia, la familia se partía en
  dos: con z normal y yc, y2c censuradas, las tres principales, z se ajustaba
  como una familia de una (p = 0,0335, «sin ajuste») y las censuradas como
  una de dos. Con Holm sobre las tres, z da 0,067. Ahora:
  - los p globales de toda la familia se ajustan juntos (`analyse_family(extra
    = )`, `censored_surv_extra()`); las censuradas se calculan antes que las
    demás para que cuenten;
  - sus pares se corrigen como los de las demás respuestas de la familia
    (`censored_surv_family()`), no solo dentro de cada respuesta: con medias,
    cada respuesta a α/m; con las otras estimaciones, la corrección de la
    familia sobre sus M pares, que cuentan también los de las censuradas;
  - con dos grupos, el único par lleva el ajuste de su p global;
  - los métodos nombran la familia entera («familia primaria (3 hipótesis,
    Holm: z, yc, y2c)») y dicen cómo se corrigieron los pares de las
    censuradas;
  - el guion R hace lo mismo: su sección de los censurados va antes que la
    de un factor, que ajusta la familia entera y corrige después los pares
    de las censuradas.
- Pruebas en `test-diseno.R` (F-1 y F-2), `test-censura-supervivencia.R` (F-3:
  las dos estimaciones, una censurada exploratoria fuera de la familia
  principal y solo censuradas) y `test-guion-r-censored.R` (el guion da los
  números de la app en una familia mixta, con medias y con medias
  recortadas).

## La carpeta de Numora, ordenada (dentro de la 2.0.0)

En la carpeta de Numora queda solo lo que necesita quien la usa:
`Abrir Numora.bat`, `README.md`, `LICENSE` y `desktop.ini` (el icono), con
`www/` e `inst/` como estaban. **Ningún cálculo cambia:** solo cambian de
sitio los ficheros.

- `app.R` y `run.R` pasan a `R/`, con el resto del código, y con ellos
  `DESCRIPTION`, `CITATION.cff` y `versiones_paquetes.tsv` (los escribe y los
  lee `Developer/Numora/herramientas/versiones.R`). `Abrir Numora.bat` abre
  `R\run.R`; `run.R` se pone en la carpeta de Numora (la de encima de `R/`),
  comprueba los paquetes como antes y abre el objeto de la aplicación que
  devuelve `R/app.R`, no la carpeta. En RStudio se abre `R/run.R` y se pulsa
  *Source*; desde una terminal, `Rscript R/run.R`.
- La guía rápida (`Guia rapida Numora.html`), `README.en.md` y este registro
  pasan a `manuales/`. Los enlaces entre los dos README están al día, y
  `Developer/Numora/guia/build.py` escribe allí la guía.
- `R/app.R` sirve los ficheros de `www/` en `www/`
  (`shiny::addResourcePath()`), porque el objeto de la aplicación no lo hace
  por su cuenta, como `shiny::runApp()` sobre la carpeta. La página no usa
  ninguno: el emblema y el icono de la pestaña van dentro de ella.
- Fuera `R/_disable_autoload.R`: solo impedía que `shiny::runApp()` sobre la
  carpeta leyera `R/` por segunda vez (NB-10), y ya no se abre la carpeta.
  `load_app_sources()` (`R/deps.R`) se salta `app.R` y `run.R`, que arrancan
  la aplicación.
- El aviso de los paquetes que faltan dice `R/run.R` donde decía `run.R`.
- Pruebas: `test-deps.R` arranca `R/run.R` como lo hace *Source*, desde otra
  carpeta (la carpeta de trabajo, `www/` y `R/` leído una vez), y comprueba
  lo que queda en la carpeta, el lanzador y los enlaces de los README;
  `helper-numora.R` encuentra Numora por `R/app.R`.

## Las botellas a cuatro salinidades (dentro de la 2.0.0)

Salió al correr un ejemplo entero por BioTracker, Numora y MOSAIC. **Ningún
número cambia:** solo una etiqueta y un ejemplo nuevo.

- Con varias respuestas en una familia, la comparación frente al control
  salía como «Holm» en la tabla y en el texto de métodos, aunque los p y los
  intervalos son los del máximo de t (NA-14). `R/stats_oneway.R` ya no
  cambia la corrección que le da `control_comparisons()`. Prueba en
  `test-control.R`.
- Ejemplo nuevo, `inst/examples/biotracker_salinidad.xlsx`: el Excel para
  Numora del ejemplo de BioTracker «Botellas: salinidad y consumo de
  metano», con 15 botellas, 8 muestreos y 120 filas. Se elige en «Cargar un
  ejemplo», con su descripción en `R/i18n_pend.R`, y lo genera
  `Developer/Numora/herramientas/make_bt_examples.R`.

## Para BioTracker (dentro de la 2.0.0)

El análisis vuelve al estudio de BioTracker del que salió el Excel
(SC-410 de BioTracker, `docs/DISENO_ESTUDIO_REDACCION.md`). **Ningún
resultado cambia:** solo se añade una exportación.

- **Exportar › Para BioTracker** (`R/export_biotracker.R`, tarjeta en
  `R/mod_export.R`): un .zip con el formato `numora-for-biotracker`,
  versión 1, con `manifest.json` (el identificador del análisis, el fichero
  de entrada con su MD5 y su SHA-256, el origen de los datos en BioTracker,
  el párrafo de métodos en español y en inglés y la lista de tablas y
  figuras), `analysis_record.json` (el registro de Exportar), `tables/*.csv`
  (cada tabla de los resultados, con punto decimal) y `figures/*.png` (las
  figuras que haya). BioTracker reconoce el Excel por su huella, avisa si
  los datos de un experimento han cambiado desde entonces y usa el párrafo
  en Materiales y métodos del manuscrito del estudio.
- Al cargar un fichero se recuerda su SHA-256 junto a su MD5
  (`bt_remember_sha256`, en `R/mod_data.R`), porque el estado del análisis
  solo guarda el MD5. Con R anterior a la 4.5 no hay SHA-256 y BioTracker
  reconoce el Excel por el MD5.
- Los textos, en `R/i18n_biotracker.R` (español e inglés).
- Pruebas: `Developer/Numora/tests/testthat/test-para-biotracker.R`.

## Auditoría del 16-10-2026, bloque 3 (dentro de la 2.0.0)

Lo que toca a Numora del bloque 3 de la auditoría del 16-10-2026
(auditoría del 16-10-2026; entre paréntesis, el ID
de cada punto). **Con los mismos datos, esto puede dar otro resultado:**

- **Datos positivos cuya dispersión crece entre grupos: confianza «baja»
  (NA-3, decisión del 17-10).** Con el estimando de medias, la confianza
  diagnóstica baja a «baja» cuando todos los valores de la respuesta son
  mayores que 0, el cociente de varianzas entre grupos es 4 o más y algún
  grupo tiene un CV (DE / media) mayor del 50 % (`skew_spread_risk()` y
  `grade_confidence()`, en `R/stats_design.R`). El motivo nuevo
  (`conf_skew_spread`) dice que, con medias iguales, Welch puede dar p < 0,05
  de más, y propone analizar el logaritmo (medias geométricas). Salta con 5
  unidades por grupo, porque no usa la asimetría (que solo se calcula con 8 o
  más). La fila de cada respuesta lleva dos columnas nuevas, `Min_value` y
  `Max_cv` (`distribution_diagnostics()`, en `R/stats_assumptions.R`); los p,
  los intervalos y las demás columnas no cambian. En el escenario S56 de la
  validación (tres grupos de 5 lognormales con la misma media), el 61 % de
  los falsos positivos de Welch (151 de 249) sale ahora con confianza «baja»,
  y el 79 % de todas las réplicas (`tests/simulation/results/LEEME.md`). La
  explicación de la prueba global lo dice.
- **«inf», «-Inf» y «NaN» (NB-5).** Una respuesta con esos valores paraba el
  análisis con un error de R sin traducir. Ahora son valores ausentes, como
  una celda de texto: el paso 1 avisa de la columna («valores que no son
  números finitos… suelen salir de una división por cero o del logaritmo de
  0») y el paso 2 de la respuesta elegida (`as_numeric_response()` y
  `cell_kinds()`, en `R/utils_format.R`; `R/data_validation.R`). El guion de R
  los lee igual (`numero()`, en `R/rscript.R`).
- **Lo que falla se dice (NB-8).** Los pares, las comparaciones con el
  control, la prueba de Dunn, la corrección de los pares en su familia y los
  escenarios de sensibilidad que fallaban desaparecían sin una palabra. Ahora
  una nota en los avisos de los resultados dice qué no se ha podido calcular
  y el error («los pares no se han podido calcular (…): no se dan pares ni
  letras»; «sensibilidad: el escenario «Sin observaciones extremas» no se ha
  podido calcular (…)»), en `R/stats_oneway.R` y `R/stats_sensitivity.R`. Sin
  pares, las letras quedan vacías: «a» para todos los grupos se leía como «no
  hay diferencias». Los pares que no se iban a enseñar (prueba global no
  significativa, con «Solo si la prueba global es significativa») no dan nota.

**Sin cambiar ningún resultado:**

- **Coma decimal sin comillas en un CSV con «,» (NB-2).** «Grupo,Y» con
  filas «A,12,5» se lee, como antes, Y = 12 y los decimales en una columna
  V3, pero ya no en silencio: si el separador es «,», la cabecera nombra
  menos columnas de las que hay, la mitad o más de las filas llenan las
  columnas sin nombre y esas celdas son solo cifras, el paso 1 avisa de que
  parece una coma decimal (o de miles) sin comillas, qué columnas pueden haber
  perdido los decimales y cómo guardar el archivo (`comma_split_info()`, en
  `R/data_io.R`; `read_issues()`, en `R/mod_data.R`). Lo que quería decir el
  archivo no se adivina. En el paso 2, esas columnas siguen en la lista con
  «¿coma decimal sin comillas? (paso 1)», pero no se proponen como respuesta.
- **El factor no se propone también como respuesta (NB-9).** Con «Dosis (0;
  0,5; 1; 2) + CH4_mL», el paso 2 abría con Dosis como respuesta y como
  factor, y el error «La columna Dosis no puede ser a la vez factor y variable
  respuesta». Ahora la respuesta propuesta no es el factor propuesto ni una
  columna constante dentro de cada uno de sus niveles, una variable del diseño
  como la concentración de cada tratamiento (`default_responses()`, en
  `R/data_io.R`; `R/mod_variables.R`). El Excel para Numora de BioTracker
  propone lo mismo que antes.
- **`R/` se lee una vez (NB-10).** `shiny::runApp()` leía por su cuenta todos
  los ficheros de `R/`, además de la carga de `app.R`, y en cada arranque
  avisaba de que la carpeta «appears to contain an R package» (por el
  `DESCRIPTION` de las dependencias). El fichero sin código
  `R/_disable_autoload.R` lo apaga, como en BioTracker, y `load_app_sources()`
  (`R/deps.R`) no lo lee.
- Pruebas: `Developer/Numora/tests/testthat/test-auditoria-16-10.R`; el
  escenario S56 de `validate_engine.R` cuenta también la confianza.

## Auditoría del 16-10-2026, bloque 2 (dentro de la 2.0.0)

Lo que toca a Numora del bloque 2 de la auditoría del 16-10-2026
(auditoría del 16-10-2026; entre paréntesis, el ID
de cada punto). **Con los mismos datos, esto puede dar otro resultado:**

- **Un título encima de la cabecera (NB-3).** Una hoja o un CSV con un título
  en la primera fila («Ensayo BMP 2026 - lodo» en A1) y la tabla más abajo se
  leía desde la fila 1: el título era el nombre de la primera columna, la
  cabecera pasaba a ser una fila de datos y todas las columnas eran texto.
  Ahora, si la primera fila con algo tiene una sola celda y una de las 30
  primeras filas de más abajo tiene dos o más, casi todas no numéricas, y lo
  de encima es sobre todo texto (un título, no la columna de una tabla de una
  sola columna con una nota debajo), la cabecera se toma de esa fila, y un aviso dice de qué fila y qué título se
  ha saltado (`guess_header_row()`, en `R/data_io.R`). El paso 1 tiene un
  campo nuevo, «La cabecera está en la fila», para decirla a mano (vacío,
  Numora la busca; 1, lee desde la primera fila). Ninguno de los ejemplos ni
  de los ficheros de las pruebas cambia de cabecera, y un nombre entre
  comillas que ocupa varias líneas la deja donde estaba.
- **El intervalo del tamaño del efecto en los escenarios de sensibilidad
  (NB-6).** En los escenarios (medias recortadas, sin extremos, datos
  completos, filtro), el intervalo bootstrap de la d de AKP y de la ε² de
  rangos era el de percentiles con 1999 remuestras, como en el análisis
  principal, aunque solo se muestra: la clasificación del escenario no lo
  usa. Con 15 grupos (105 pares) y medias, el análisis tardaba 15,7 s, casi
  todo en esos intervalos. Ahora es el normal, con el error estándar de 100
  remuestras (`BOOT_SE_B`), y los métodos lo dicen: sus límites cambian algo;
  la estimación, la clasificación y el intervalo del análisis principal, no.
  Esos 15 grupos tardan unos 2 s. Un análisis con muchos pares y medias
  recortadas (75 000 remuestras o más entre todos los pares y respuestas: con
  una respuesta, desde 9 grupos de 10 unidades o más) se hace en otro
  proceso, como los de 10 000 filas, y la página sigue respondiendo.

**Sin cambiar ningún resultado:**

- **Dosis: lo que dice la falta de ajuste (NA-2).** La tarjeta decía «una
  recta describe bien ese cambio» cuando la falta de ajuste no rechazaba, y
  también cuando no se había calculado (una dosis sin varianza propia, con la
  pendiente por mínimos cuadrados con HC3). Con una saturación clara y 2
  unidades por dosis, la auditoría vio que no la detecta en el 42–47 % de los
  casos. Ahora hay tres casos: la relación se curva; «la falta de ajuste no
  detecta curvatura, lo que no prueba que la relación sea recta (con pocas
  unidades por dosis apenas tiene potencia)»; o «no se pudo comprobar si una
  recta basta». «¿Basta una recta?» dice «no se detecta curvatura» en lugar
  de «sí», y lo mismo el resumen de la potencia. «Con tres dosis o menos no
  se puede comprobar» no era cierto (se comprueba desde tres dosis): es «no
  se ha podido comprobar», y el «por qué» dice tres dosis, no cuatro.
- **Coincidir con la permutación no confirma (NA-4).** Los textos decían que
  el estadístico studentizado deja la permutación «aproximadamente válida»
  con varianzas distintas, y con grupos pequeños y varianzas distintas puede
  rechazar hasta el 16 % de las veces sin ningún efecto. Ahora dicen que es
  exacta si las distribuciones de los grupos son iguales y que, con varianzas
  o formas distintas y pocas unidades, puede equivocarse igual que la prueba
  principal, así que coincidir con ella no confirma el resultado (la
  justificación, la explicación de la permutación y la nota de Welch con un
  grupo pequeño).
- **Medias iguales con asimetría y dispersión distintas (NA-3).** Escenario
  nuevo S56 en `Developer/Numora/tests/simulation/validate_engine.R`: tres
  grupos de 5 lognormales con la misma media y CV del 31, 66 y 131 % (unos
  12 s con 2000 réplicas en 24 núcleos). Welch rechaza el 12,4 % de las veces,
  Games-Howell el 12,0 % y la permutación el 15,1 %, que además rechaza en el
  96 % de los falsos positivos de Welch. La explicación de la prueba global
  da ese número y propone el logaritmo o los rangos con datos positivos y
  asimétricos cuya dispersión cambia entre grupos. **La confianza
  (`grade_confidence()`) no se ha tocado:** la regla de la auditoría
  (asimetría > 1 y cociente de varianzas ≥ 4) no salta con menos de 8
  unidades por grupo, donde la asimetría no se calcula, y queda para decidir
  (`tests/simulation/results/LEEME.md`).
- **Un grupo sin ningún valor de una respuesta, nombrado (NB-4).** Salía del
  análisis de esa respuesta sin decirlo; ahora una nota lo dice («sin ningún
  valor de esta respuesta, fuera del análisis: T2»).
- **Un análisis en otro proceso que se para, y «Cancelar» (NB-7).** El otro
  proceso dice primero su PID: si se para sin resultado (sin memoria, un
  paquete que falta), la página lo sabe en unos segundos y enseña la última
  línea que escribió, en lugar de esperar al límite de 4 horas. Mientras
  corre, un botón «Cancelar» lo termina (`tools::pskill()`), y cerrar la
  página también.
- **Las pruebas que se saltan, contadas (NB-12).** `run_tests.R` y el
  ejecutor mínimo cuentan las pruebas omitidas porque falta un paquete y
  dicen cuál («Total: … passed, … failed, … skipped»).
- Pruebas: `Developer/Numora/tests/testthat/test-auditoria-16-10.R`.

## Auditoría del 16-10-2026, bloque 1 (dentro de la 2.0.0)

Lo que toca a Numora del bloque 1 de la auditoría del 16-10-2026
(auditoría del 16-10-2026; entre paréntesis, el ID
de cada punto). **Con los mismos datos, esto puede dar otro resultado:**

- **Contrastes de dos factores corregidos entre las respuestas de su familia
  (NA-5).** Los efectos simples y los contrastes de interacción se corregían
  solo dentro de cada respuesta (Holm sobre los de un tipo, intervalos a
  1 − α/m), mientras los términos del modelo se corrigen entre las
  respuestas de su familia. Con 3 respuestas principales y ningún efecto
  real, algún efecto simple de A salía significativo en el 8,8 % de los
  ensayos simulados (3,3 % con una respuesta), algún contraste en el 20,5 %,
  y la tarjeta de un 2 × 2 decía «interacción significativa» con la tabla
  corregida diciendo que no en el 7 %. Ahora, como los pares de un factor
  desde la 1.2.1 (NA-3), los contrastes de un mismo tipo (efectos simples de
  A, de B, interacción) de todas las respuestas de una familia corregida con
  Holm o Bonferroni forman una sola familia de M hipótesis: su corrección
  sobre los M p sin ajustar a la vez, e intervalos de Bonferroni a 1 − α/M.
  Con una sola respuesta, o en una familia con BH o sin corrección, nada
  cambia. La tarjeta y la tabla dicen la corrección y su m (la tabla, «p
  corregido» con el método si es Bonferroni); los métodos añaden una frase;
  el guion de R hace lo mismo. Con la misma simulación (2000 ensayos por
  caso, n = 3 por celda, 3 respuestas sin efecto): en un 2 × 2, algún efecto
  simple de A pasa del 8,8 al 2,0 %, el contraste de interacción de la
  tarjeta del 10 al 3,1 %, algún contraste del 20,5 al 6,1 % (con una sola
  respuesta, 8,5 %, por las tres familias de contrastes) y la tarjeta ya no
  contradice nunca a la tabla (0 %, antes 7 %); en un 2 × 3, del 9,2 al
  2,9 %, del 19,8 al 6,7 % y del 5,4 al 0,7 % (allí la tarjeta enseña tres
  contrastes de interacción y la tabla una prueba F).
- **Una columna que parece el identificador de la unidad, con aviso (NA-1).**
  Sin identificador de unidad elegido, una columna como «Botella», «Réplica»
  o «Muestra» que se repite dentro de una misma condición hacía de cada fila
  una unidad, con solo una nota; con 3 botellas de 3 lecturas cada una, el
  error de tipo I era 0,32 en lugar de 0,05. Ahora es un aviso que nombra la
  columna y dice que, si las filas con el mismo valor son lecturas de una
  misma unidad, se elija como identificador. No se elige sola.
- **«0.123» en un CSV con «;» ya no se lee como 123 (NB-1).** El separador de
  miles con punto («1.234», «12.500,5») no admite un cero delante: «0.123» es
  un decimal.
- **Los derivados de un censurado del Excel de BioTracker, censurados (BC-1).**
  Un valor calculado a partir de uno < LD (una masa, una producción neta)
  llega vacío con el estado heredado del dato de partida, y se leía como dato
  que falta: la media del resto salía más alta (un 59 % en el caso de la
  auditoría). Ahora es censurado, sin límite propio (el del estado es el del
  dato de partida, en su unidad), y se trata como los demás censurados.

## Revisión del 13-10-2026 (dentro de la 2.0.0)

Lo que toca a Numora de la revisión de BioTracker del 13-10-2026.
**Con un Excel de
BioTracker nuevo, esto puede dar otro resultado:**

- **Cada censurado del Excel de BioTracker, con su límite (Q-5).** Antes, la
  columna «· estado» decía «censurado (< LD)» y la celda se escribía «< LD»:
  Numora suponía un límite común a toda la columna, y un < 1 y un < 10 se
  trataban igual (en las pruebas de rangos, como un empate por debajo del
  menor medido). BioTracker escribe ahora «censurado (< 0,5)» (o «censored
  (< 0.5)») cuando conoce el límite de ese valor, y Numora escribe la celda
  «<0.5». Con límites distintos, las pruebas de rangos lo dicen
  («different_ld») y los métodos de supervivencia usan el de cada valor. Un
  «censurado (< LD)» sin límite (los ficheros de antes, o con la política
  «Censurado» de BioTracker) se lee como siempre.

## 2.0.0 (06-10-2026) · la versión para el grupo

La versión que se reparte al grupo de investigación, como la carpeta
`Numora/`. Cierra lo que dejó abierto la auditoría independiente del
04-10-2026 (entre
paréntesis, el ID de cada punto). Cada cambio de método se decidió con una
simulación, en `Developer/Numora/tests/simulation/<carpeta>/LEEME.md`.
**Con los mismos datos y las mismas opciones, esto puede dar otro resultado o
otro texto:**

### Comparaciones

- **Pares con rangos y grupos pequeños: prueba de Dunn con p exacto (NA-4;
  `na4/`).** Con tres grupos o más y pocas unidades (tres grupos de 3, cuatro
  de 4, cinco de 5), ningún par de Mann-Whitney con Holm podía salir
  significativo: el p ajustado más pequeño posible era 0,30, 0,17 o 0,079.
  Ahora, cuando m × el menor p alcanzable de Mann-Whitney no es menor que α
  (depende solo de los tamaños; en una familia de varias respuestas, con el M
  de la familia), los pares usan la prueba de Dunn (1964) sobre los rangos de
  todas las unidades, con su p exacto de permutación, y Holm. El p mínimo de
  un par pasa a 2·nᵢ!·nⱼ!·(N − nᵢ − nⱼ)!/N!. Método «Dunn (Holm)», con una
  nota y una fuente. Donde Mann-Whitney puede llegar a α no cambia nada; con
  tres grupos de 2 tampoco llega Dunn, y se dice en una nota (sin letras). En
  simulación (2000 réplicas), el error de algún par con n ≤ 4 queda en
  0,025–0,048 (antes, 0), y la potencia del par extremo pasa de 0 a 0,14
  (3 × 3), 0,29 (4 × 4) y 0,40 (5 × 5) con un desplazamiento moderado, y a
  0,49 con 3 × 3 y un tratamiento muy distinto. Con varianzas muy distintas e
  igual mediana llega a 0,061–0,087.
- **Frente al control con medias: máximo de las |t| de Welch (NA-14;
  `na14/`).** Antes, p de Holm e intervalos de Bonferroni: un tratamiento
  podía salir significativo con el cero dentro de su intervalo (hasta en el
  33,5 % de los ensayos simulados). Ahora la familia usa el máximo de las |t|
  de Welch (tipo Dunnett; Dunnett, 1955; Hasler y Hothorn, 2008) en su forma
  equilibrada, el mínimo de los p de Welch (Westfall y Young, 1993). Su
  distribución sale de un bootstrap paramétrico de 20 000 réplicas con la
  semilla del análisis, y p ajustado = (1 + #{mín* ≤ p})/(B + 1). Todos los
  intervalos (la diferencia, d_av y el cambio porcentual de Fieller) son de
  Welch al nivel crítico de esa distribución, así que el intervalo y la
  decisión siempre coinciden. Método «Welch (Dunnett)», ajuste «maxt». Con un
  solo tratamiento, la t de Welch, como antes; la equivalencia (TOST) sigue
  con Holm. Cambian los p ajustados y los intervalos de todos los análisis
  con dos tratamientos o más (intervalos entre un 3 y un 12 % más estrechos).
  En simulación (2000 réplicas): discordancias de hasta 0,335 a 0; error de
  familia 0,028–0,044 bajo H0 y 0,049–0,064 con varianzas distintas (con
  Holm, 0,024–0,039 y 0,050–0,066); potencia con un solo tratamiento
  distinto 0,188 → 0,247 (m = 2, n = 3) y 0,469 → 0,530 (m = 4, n = 5), y con
  todos distintos 0,662 → 0,599 (m = 4, n = 8).
- **Gompertz: P, Rm y λ corregidos juntos (`gompertz/`).** Antes cada
  parámetro era su propia familia, y sin diferencias alguno de los tres salía
  significativo en el 10–16 % de los ensayos. Ahora la familia de una
  respuesta contiene los tres parámetros de todos sus pares, con Holm (BH en
  la exploratoria), y los intervalos van al nivel de esa corrección: con un
  solo par, m = 3, así que los p ajustados suben y los intervalos se
  ensanchan. Las botellas que no producen siguen contando como 0 en P (NB-6).
  En simulación (1000 réplicas) el error de familia baja a 0,020–0,049, a
  costa de potencia con 3 / 4 / 6 botellas: P 0,21 / 0,36 / 0,60 →
  0,08 / 0,18 / 0,37; Rm 0,30 / 0,54 / 0,81 → 0,15 / 0,37 / 0,68; λ
  0,85 / 0,99 / 1 → 0,55 / 0,90 / 1.
- **Peto-Peto con grupos pequeños: p de permutación (`peto/`).** Antes, la
  χ² asintótica de `survdiff(rho = 1)` siempre. Ahora, si el grupo más
  pequeño tiene menos de 15 unidades, el p es de permutación de las etiquetas
  sobre las puntuaciones de Peto-Peto: exacto con dos grupos y 200 000
  repartos como mucho; si no, Monte Carlo con 9999 permutaciones y la
  semilla. Los pares siguen la misma regla. Columna nueva «Cálculo del p»
  (`P_method`: exacto, Monte Carlo o asintótico), y los métodos lo explican.
  En simulación (2000 réplicas), el error de tipo I queda en 0,013–0,058 con
  dos grupos (antes hasta 0,063), 0,035–0,056 con tres (antes hasta 0,069) y
  0,011–0,046 en los pares; la potencia baja con 2 × 5 (0,210 → 0,149) y
  apenas cambia con 12 por grupo. Con un LD distinto en cada grupo y la mitad
  censurada, la permutación es conservadora (0,013–0,041).

### Modelos

- **ANCOVA con grupos desiguales y varianzas distintas (`ancova-hetero/`).**
  Cada término (grupo, covariable, interacciones) se contrasta sobre las
  hipótesis de tipo III con errores HC2 y la T² de Hotelling aproximada (la
  prueba HTZ; Pustejovsky y Tipton, 2018), en lugar de la F clásica de tipo
  II. La tabla dice qué prueba se usó y conserva la F clásica de tipo III
  para la η² parcial. Las medias ajustadas, las pendientes y los pares (las
  comparaciones de emmeans) usan HC2 con los grados de libertad de
  Bell-McCaffrey de cada contraste (los gl salen con decimales). Las
  pendientes paralelas se prueban con un bootstrap salvaje (Rademacher,
  modelo restringido, Wald con HC3, B = 1999 y semilla fija, así que el p se
  repite). En el peor caso simulado (n = 3-6-12, DE triple en el grupo de 3)
  el error de la prueba del grupo baja de 0,234 a 0,061 y el de familia de
  los pares de 0,224 a 0,052; en todos los escenarios, 0,039–0,071 (pares,
  como mucho 0,064). La F clásica de las pendientes paralelas llegaba a
  0,317; el bootstrap queda en 0,039–0,067. Potencia con n = 6 y 1 DE: grupo
  0,317 → 0,271; pares 0,283 → 0,252. Si el ajuste robusto no es posible
  (una observación con palanca 1), se usan la F y la t clásicas de tipo III
  con el aviso de siempre; si es posible, el aviso de heterocedasticidad pasa
  a ser informativo y dice que con 3 o 4 unidades en el grupo más variable
  el error puede llegar a 0,07.
- **Tipo III en lugar de tipo II (NA-16; `na15/`).** La F clásica de
  respaldo de dos factores (alguna celda con una unidad), la de tres factores
  y la del ANCOVA contrastan las medias de celda sin ponderar (contrastes de
  suma cero), como Welch-James y las medias marginales. Con celdas iguales o
  un solo factor no cambia nada; con celdas desiguales e interacción cambian
  el F y el p de los efectos principales. Rechazo de un efecto principal que
  no existe en las medias sin ponderar: 0,158 → 0,051 (2 × 2) y 0,230 → 0,047
  (2 × 3); bajo H0 completa, 0,045–0,052. La regresión múltiple sigue con la
  F de tipo II.
- **La nota de interacción mira el p ajustado (NA-15; `na15/`).** Con varias
  respuestas, «la interacción es significativa» usa el p corregido entre
  respuestas: con tres respuestas sin efecto salía en el 11,1 % de los
  análisis; ahora, en el 3,1 %.
- **ATS de dos factores con efectos sin ponderar (NA-15; `na15/`).** Los
  efectos relativos son los sin ponderar (Brunner et al., 2017) y no dependen
  del tamaño de las celdas. Con celdas iguales nada cambia; con celdas
  desiguales cambian los efectos relativos, el F y el p (con A sin efecto y
  una celda seis veces mayor, la ATS con rangos rechazaba A en el 93,8 % de
  las muestras; ahora, en el 0 %). Bajo H0 con celdas de 3 a 12, 0,062–0,073.
  Si las celdas de un efecto no se solapan, el p ya no sale vacío: 1 si no
  hay efecto, o el de la ATS con rangos.
- **Bloques: HC2 con los gl de Bell-McCaffrey (NA-8; `na8/`).** Los
  contrastes entre tratamientos usan HC2 con los grados de libertad de
  Bell-McCaffrey de cada contraste (Bell y McCaffrey, 2002; Imbens y Kolesár,
  2016) en lugar de HC3 con los gl residuales. Con una unidad por celda, HC3
  era muy conservador; ahora los p bajan y los intervalos se estrechan. Error
  de familia máximo 0,050 (una unidad por celda), 0,056 (dos) y 0,052
  (tres). Potencia de un par a 1 DE: 4 bloques 0,036 → 0,088; 6 bloques
  0,072 → 0,181; 4 × 2 0,216 → 0,291; 6 × 3 0,663 → 0,723.
- **Wilcoxon pareado con empates o ceros: exacto (NA-12; `na12/`).** Por
  debajo de 50 pares, el p sale de la distribución exacta condicionada a los
  rangos medios, y el intervalo de Hodges-Lehmann de invertir esa prueba; la
  tabla da el nivel real del intervalo (igual o mayor que el pedido) y los
  métodos lo explican. Sin empates ni ceros no cambia nada. Con empates, el p
  sube algo con pocos pares y los intervalos se ensanchan: la cobertura al
  95 % pasa de 0,935–0,988 a 0,981–1,000, y la potencia con 6 pares muy
  discretos baja de 0,382 a 0,194 (desde 15 pares, igual).
- **Reactor con correlación alta (NB-10; `nb10/`).** Sin cambios en el
  cálculo: se comprobó el perfil del 75 % con una correlación entre muestreos
  seguidos de 0,85 a 0,95 (antes, solo hasta 0,8), con un error de tipo I de
  0,032–0,062. El perfil del 90 % daba lo mismo en el error y quitaba casi la
  mitad de la potencia, así que no se adoptó. Los métodos amplían el rango
  validado a 0,95, y la tabla del modelo lleva el nivel del perfil usado
  (`Phi_level`, 0,75).

### Reproducibilidad

- **El guion de R cubre todos los diseños (NC-14).** El guion de Exportar
  rehace ahora, con R base, stats, car y nlme (nunca con Numora), también el
  reactor por etapas, los bloques, la dosis, las correlaciones, el ANCOVA
  (tipo III con HC2 y HTZ, pendientes paralelas con bootstrap salvaje), la
  regresión, los tres factores, las respuestas categóricas, binomiales y de
  recuento, las curvas de Gompertz (con la corrección conjunta), las curvas
  4PL y Monod, los censurados con métodos de supervivencia (Peto-Peto por
  permutación, con la misma semilla) y los análisis complementarios
  (Bland-Altman, correlación parcial, Friedman, ART y ATS, factores de
  Bayes). Una prueba por diseño corre el guion en otro proceso de R y
  compara sus números con los de la aplicación (iguales hasta 1e-8; Rho y
  Phi del reactor, hasta 1e-6). Lo que no rehace (figuras, avisos,
  diagnósticos, sensibilidad, Johnson-Neyman…) lo dicen el guion y la ficha
  de Exportar.
- **El registro JSON guarda los resultados de todos los diseños (NC-6;
  versión 3 del registro).** Antes, solo un factor, dos factores,
  sensibilidad y censurados; ahora también el reactor, las medidas
  repetidas, las curvas, la dosis, la correlación, los bloques, las
  categóricas, las curvas no lineales, el ANCOVA, la regresión, los tres
  factores y cada análisis complementario. Solo números y códigos, iguales en
  los dos idiomas; los puntos de las figuras no entran. Las claves de la
  versión 2 siguen igual.
- **Un solo registro de resultados por diseño (NC-16).** La pantalla de
  Resultados, el informe HTML, las tablas de CSV y Excel y el registro JSON
  leen de un mismo sitio (`R/results_registry.R`), así que no pueden
  desfasarse. Se nota en que, en los bloques, el informe y las tablas
  empiezan por los contrastes, como la pantalla; en que las tablas de la
  dosis y de las curvas no lineales llevan en el informe la misma ayuda que
  en pantalla; en que la dosis avisa en pantalla de los controles de
  validación apartados, y en que, en un factor, la pestaña de correlaciones
  va después de la de avisos.

### Muchos datos y ficheros grandes

- **Análisis en segundo plano desde 10 000 filas (NC-7).** El análisis se
  hace en otro proceso de R: la página sigue respondiendo, dice «Analizando
  en segundo plano» y abre los Resultados sola al terminar. «Ejecutar
  análisis» espera mientras tanto, y si cambias de datos antes de que acabe,
  ese resultado se descarta. Por debajo de 10 000 filas todo sigue igual. Con
  más de 2001 unidades en una comparación, los intervalos bootstrap de la d
  robusta de AKP y de la ε² de rangos son normales con el error estándar de
  entre 100 y 400 remuestras (con tantas unidades, prácticamente iguales a
  los de percentiles); los métodos lo dicen. Con 50 000 filas el análisis
  baja de 91 a 22 s sin permutaciones.
- **Límite de los ficheros (NC-8).** Un fichero de más de 500 MB se rechaza
  antes de enviarlo, con un mensaje en tu idioma que dice su tamaño, el
  límite y qué hacer (guardar solo las columnas y filas que vas a analizar, o
  un CSV en lugar de un Excel).

### Otros cambios (no cambian ningún número)

- **Todo en el idioma de la página (NC-11).** Los errores del filtro de
  estacionario, «no hay ninguna figura que exportar», las etiquetas de las
  explicaciones y el resumen de notas informativas salen del diccionario; la
  frase del filtro de la exportación lleva coma decimal en español.
- **Controles de validación (NC-15).** Si se ofrece el selector se calcula a
  partir de los datos (tres grupos o más, ni pareado ni curvas), y el dibujo
  y el análisis leen lo mismo: ya no puede usarse un valor viejo.
- **Código sin uso, fuera (NC-17)**: `note_text()`,
  `response_axis_label()`, `bf_jzs_t_delta()`, `posthoc_skeleton()`,
  `UNIT_CLASSES`, `T2B_KINDS` y 22 textos del diccionario que nada usaba.
- Métodos, notas, tablas, ficha, informe y guion hablan de tipo III, HC2 y
  Bell-McCaffrey donde antes decían tipo II o HC3.
- Referencias nuevas, con el DOI comprobado en Crossref: Dunn (1964),
  doi:10.1080/00401706.1964.10490181; Hasler y Hothorn (2008),
  doi:10.1002/bimj.200710466; Pustejovsky y Tipton (2018),
  doi:10.1080/07350015.2016.1247004; Imbens y Kolesár (2016),
  doi:10.1162/REST_a_00552; Wu (1986), doi:10.1214/aos/1176350142; Davidson
  y Flachaire (2008), doi:10.1016/j.jeconom.2008.08.003; Brunner et al.
  (2017), doi:10.1111/rssb.12222. Sin DOI: Westfall y Young (1993), un
  libro, y Bell y McCaffrey (2002), con su URL de Statistics Canada.

### Límites conocidos

- **Gompertz con 3 botellas por grupo:** la corrección conjunta de P, Rm y λ
  cuesta mucha potencia (P de 0,21 a 0,08; Rm de 0,30 a 0,15). Con tan pocas
  botellas, un «sin diferencia significativa» dice poco: mira los
  intervalos.
- **ANCOVA robusto con 3 o 4 unidades por grupo:** el error de tipo I de la
  prueba HTZ es de un 6–7 % en lugar del 5 % cuando el grupo más variable es
  así de pequeño.
- **Johnson-Neyman** y las comparaciones a valores de la covariable siguen
  con la t clásica, no con HC2.
- **El guion de R** no rehace las figuras ni algunos diagnósticos y avisos:
  la lista exacta está en el apartado «límites» de cada sección del guion y
  en la ficha de Exportar.
- **Dunn** con varianzas muy distintas e igual mediana llega a 0,06–0,09, y
  con tres grupos de 2 ningún par puede ser significativo.

## 1.2.1 (05-10-2026) · las decisiones sobre lo que la auditoría dejó abierto

Aplica lo que se decidió el 05-10-2026 sobre los puntos que la auditoría
independiente del 04-10-2026 dejó abiertos
(auditoría del 04-10-2026; entre paréntesis, el ID
de cada punto). **Con los mismos datos y las mismas opciones, esto puede dar
otro resultado o otro texto:**

- **Pares de medias recortadas y de rangos con varias respuestas en la
  familia (NA-3).** Con tres grupos o más y una familia de varias respuestas
  corregida con Holm, los pares de todas sus respuestas se corrigen juntos:
  cada par con su propia prueba (Yuen; Mann-Whitney) y Holm sobre los M
  pares de la familia a la vez (Bonferroni sobre los M si esa es la
  corrección elegida). En la 1.2.0, cada respuesta iba a α/m (Bonferroni
  entre las m respuestas). Los intervalos de los pares y de su tamaño del
  efecto son de Bonferroni, a 1 − α/M (con tres respuestas de cuatro grupos,
  M = 18 y el 99,7 %), porque Holm no tiene intervalos compatibles propios.
  Cambian los p ajustados, los intervalos y las letras. La tabla de pares
  («Yuen · Holm sobre 18 pares de 3 respuestas»), la tarjeta, la nota, los
  métodos, la ayuda y el guion R lo dicen.

  **Con medias, los números son los de la 1.2.0**: cada respuesta sigue con
  Games-Howell (o con Welch y Holm frente al control) a α/m, con sus
  intervalos a 1 − α/m, y la equivalencia (TOST) también a α/m. Solo cambia
  una respuesta sin p global por un grupo sin variación (NA-6), que sigue
  contando en su familia y cuyos pares ahora también van a α/m. Se probó
  Holm sobre todos los pares con la t de Welch y se descartó: controla el
  error, pero es menos potente que Games-Howell a α/m, que aprovecha la
  correlación entre los pares de una misma respuesta. En simulación (2000
  réplicas, tres respuestas, k = 4, n = 5), con medias P(algún par
  significativo) bajo H0 es 0,045 y la potencia de un par a 2 DE, 0,252 (con
  Holm sobre los 18 pares, 0,032 y 0,206); con medias recortadas, Holm sobre
  los 18 pares da 0,038 y 0,054, igual que α/m (0,038 y 0,056), y con rangos
  0 en los dos casos. Lo dicen ahora la tabla («Games-Howell · α/3
  (Bonferroni entre 3 respuestas)»), la cabecera de la tarjeta, la nota y los
  métodos. Con una sola respuesta, o en una familia con Benjamini-Hochberg,
  no cambia nada. Detalle: `Developer/Numora/tests/simulation/na3/LEEME.md`.
- **Gompertz con unidades que no producen (NB-6).** Una unidad «no produce»
  si su valor final (el del último muestreo) es menor que un umbral: por
  defecto, el 5 % de la media del valor final del grupo que más produce
  («Umbral de «no produce»» en «4 · Análisis», con su ayuda). Entra en la
  comparación de P con P = 0 y queda fuera de las de Rm y λ, que no existen
  sin curva. En la 1.2.0, las comparaciones con un grupo así no se probaban;
  ahora se prueban (con una botella inhibida de tres, P = 196 en lugar de
  296), y también cambian la media de P de la tabla y la curva media de la
  figura. Un aviso, la tarjeta, las tablas (columnas «Valor final» y «No
  producen») y los métodos lo dicen; el umbral queda en el registro JSON
  (opciones) y en el informe. Con 0 el umbral no se aplica (como en la
  1.2.0). Una unidad que sí produjo pero no tiene curva (el ajuste no
  convergió) sigue dejando su grupo sin comparar.
- **Razón de riesgos de una respuesta de dos categorías (NB-11).** Su
  intervalo es el MOVER-Wilson (Zou y Donner, 2008), construido con el de
  Wilson de cada proporción, en lugar del de Katz con 0,5 sumado a los
  eventos. Con 100 % frente a 100 % ya no sale [1; 1]; con 0/4 frente a 4/4
  la razón es «∞ [1,78; ∞)», que excluye el 1 como la prueba de Fisher
  (p = 0,029), cuando antes daba un intervalo con el 1 dentro. Sin ningún
  evento en una condición la razón es ∞ (o 0) con su cota finita; se
  escribe así en la tarjeta (junto a la diferencia de proporciones y su
  intervalo de Newcombe), en la tabla de pares del informe y en la de CSV y
  Excel, y un aviso explica cómo leerla. Cambian los intervalos de todas las
  razones de riesgos, también sin ceros.

### Avisos nuevos (no cambian ningún número)

- Medias recortadas con cinco unidades o menos en el grupo más pequeño
  (NA-9): una nota en los resultados («cada media recortada al 20 % se apoya
  en 3 valores: el p y el intervalo de Yuen … son aproximados con tan pocas
  réplicas») y una frase en los métodos, también cuando las medias
  recortadas son el escenario robusto del análisis de sensibilidad. La
  auditoría no confirmó que sean liberales (Yuen 0,040 y ANOVA de medias
  recortadas 0,055 con n = 5), así que no cambia la prueba.

### Otros cambios

- **«Rellenar hacia abajo» (NB-13).** Bajo el aviso de filas con valores y
  sin condición (celdas combinadas de Excel), en «2 · Variables», un botón
  copia en cada celda vacía de la columna de condición el valor de la fila
  de arriba y dice antes cuántas filas va a rellenar («Rellenar hacia abajo
  (4 filas)»). Nunca se hace solo; cada celda cambiada queda en el registro
  de ediciones (con su motivo) y se puede deshacer en «1 · Datos». Las filas
  vacías de lado a lado y las de antes de la primera condición no se
  rellenan.
- `rmarkdown` deja de ser una dependencia de Numora (`R/deps.R`,
  `DESCRIPTION`, `versiones_paquetes.tsv` y la línea de instalación de los
  README): el informe es el HTML autónomo desde la 1.2.0 y nada lo carga ya,
  tampoco `knitr`. Los dos siguen llegando instalados como dependencias de
  `DT` (a través de `htmlwidgets`), y la comprobación del arranque los mira
  como tales.
- **R 4.2 o posterior en todos los sistemas (NC-13).** El arranque lo pide
  también en macOS y Linux (antes, 4.1), como ya decía `DESCRIPTION`; los
  README lo dicen igual.

### Límites conocidos

- **Pares con varias respuestas principales:** la corrección entre
  respuestas sigue costando potencia (con medias, la de la 1.2.0: un par a
  2 DE baja de 0,47 a 0,25 con tres respuestas), y con rangos y 5 unidades
  por grupo ningún par puede salir significativo (se dice el p más pequeño
  alcanzable). Con una sola respuesta principal (las demás, secundarias o
  exploratorias) no hay coste.

## 1.2.0 (05-10-2026) · los fallos de la auditoría independiente del 04-10-2026

Arregla los fallos que encontró la auditoría independiente del 04-10-2026
(auditoría del 04-10-2026; entre paréntesis, el ID
de cada punto). **Con los mismos datos y las mismas opciones, esto puede dar
otro resultado o otro texto:**

- **Etiquetas numéricas guardadas como texto (NB-2/NA-1).** «01», «1.0» o
  «0.50» ya no pasan a NA: cada etiqueta es un grupo, tal como está escrita y
  ordenada por su valor. Un grupo que antes desaparecía sin aviso ahora entra
  (cambian k, N, la prueba y los p). Si «1» y «1.0» conviven, son dos grupos
  y se avisa.
- **Blancos alrededor de las etiquetas en un CSV (NA-7).** «Control » y
  «Control» son ahora el mismo grupo: al leer se quitan los blancos de los
  lados de cada celda de texto (también el espacio duro de Excel).
- **CSV con coma decimal (NB-3, NB-9).** «1.234» y «1.234,5» se leen como
  1234 y 1234,5 (antes, 1,234 sin aviso), con un aviso que lo dice. Con «;»
  y todos los puntos de miles («12.500»), el separador decimal es la coma
  (antes se leía 12,5). Una palabra suelta en una columna con coma decimal
  ya no la bloquea: los números se leen celda a celda y la palabra cuenta
  como dato que falta, con su aviso.
- **Dosis en notación científica (NB-1).** 1e-04 o 2e+05 se leen enteros;
  antes se leía solo la mantisa, y la pendiente, la falta de ajuste y la
  CE50 salían falsas.
- **Dosis con DE 0 o con una sola unidad (NB-7).** En lugar de «sin
  pendiente» (con el motivo equivocado), la pendiente de mínimos cuadrados
  sobre todas las unidades con errores HC3 y n − 2 grados de libertad, sin
  prueba de falta de ajuste, y un aviso para cada causa.
- **Pares con varias respuestas en la familia (NA-3, NA-17).** Con tres
  grupos o más y una familia de m respuestas corregida con Holm o
  Bonferroni, los pares de cada respuesta (Games-Howell, Yuen o Mann-Whitney
  con Holm, y frente al control) van a α/m: su p ajustado se multiplica por
  m y sus intervalos son del 1 − α/m; la equivalencia (TOST) frente al
  control, también. Con una sola respuesta no cambia nada. La planificación
  del siguiente ensayo usa el mismo nivel. En simulación (H0, 3 respuestas,
  k = 4, n = 5), la probabilidad de algún par significativo pasa de 0,134 a
  0,037. Los métodos, la ayuda y la tabla de pares («Games-Howell ·
  Bonferroni × 3») lo dicen.
- **Una sola respuesta preseleccionada (NC-3).** Antes, hasta tres, todas
  principales.
- **Letras de agrupación (NA-2, NA-4, NA-6, NA-11).** Con guiones en las
  etiquetas («Lodo-A», «T-1») ya no salen «a» para todos. Sin p en algún par
  (un grupo sin variación, dos grupos de dos unidades) o con rangos y tan
  pocas unidades que ningún par puede salir significativo (se dice el p más
  pequeño alcanzable), no hay letras, con una nota, en vez de «a» para todos.
- **Grupos sin variación (NA-5, NA-6).** Una respuesta constante dentro de
  cada grupo es «no aplicable», con su motivo, y las demás se analizan
  (antes fallaba el análisis de todas). Si la ANOVA de Welch no tiene p por
  un grupo sin variación, la respuesta sigue contando en su familia: los p
  ajustados de las demás pueden subir.
- **Gompertz con unidades sin curva (NB-6).** Las comparaciones con un grupo
  que perdió unidades sin curva (una botella inhibida) ya no se prueban: su
  P, Rm y λ salían sesgados hacia las unidades que sí produjeron.
- **Filtro de periodos estables con fecha y hora (NB-8).** La tendencia se
  mide por día. Con una columna de fecha y hora de Excel el límite era
  86 400 veces más laxo, así que el filtro puede quedarse ahora con menos
  muestreos.
- **Figura principal (NC-4).** Las barras son del nivel 1 − α y del
  estimando (media, media recortada al 20 % o mediana) y el pie dice qué
  son; antes, siempre media ± IC del 95 %, sin pie.
- **Informe (NC-1, NC-5).** Una sola vía, el HTML autónomo. Con RStudio
  instalado, el informe de pareado, curvas, un reactor, dosis, bloques,
  correlación y tandas 2a/2b/3/5 salía sin resultados; ahora los trae. Las
  comillas y los signos de nombres y textos se escapan («Hoagland's» ya no
  corta la figura).
- **Textos.** Un p que se escribiría igual que α lleva los decimales que lo
  distinguen («0,0496 < α = 0,05», NA-13). Los errores que paran el análisis
  salen en el idioma de la interfaz (NC-11). La descripción del ejemplo de
  botellas: 8 muestreos y 120 filas. La nota de privacidad dice que el
  archivo se lee desde una copia temporal que se borra (NC-12).

### Avisos nuevos (no cambian ningún número)

- Excel para Numora sin columnas «· estado»: los < LD llegan como datos que
  faltan (NB-4); fichero con las columnas de un Excel para Numora que no se
  pudo abrir como tal (NC-9).
- Etiquetas casi iguales («Control» y «control», «1» y «1.0»), con el botón
  «Unir las etiquetas casi iguales» en el paso 1, que deja cada cambio en el
  registro (NA-7); filas con valores y sin condición, de celdas combinadas
  (NB-13).
- Exclusiones «por debajo del límite de detección» (NB-14).
- Factores de Bayes de un par con varianzas más de cuatro veces distintas
  (NB-12).
- Welch con un grupo de tres: el aviso llega a 3 frente a 9 y a un grupo
  pequeño el doble de variable frente a 5 o más (NA-10; en simulación, 0,062
  a 0,073 de falsos positivos).

### Otros cambios

- Los nombres de columna pierden los saltos de línea y demás caracteres de
  control al leer, y el guion R los limpia en sus comentarios: un nombre ya
  no puede romper el guion ni meter código en él (NC-2). La cabecera de un
  CSV con un salto de línea entre comillas se lee bien.
- Al reabrir un `.json`, los controles del filtro de estabilidad del paso 3
  muestran el filtro aplicado (era un límite conocido de la 1.1.0).
- Ficheros de hasta 500 MB en el paso 1 (Shiny aceptaba 5 MB y un registro
  de reapertura grande no se podía abrir, NC-8). La copia temporal del
  archivo elegido se borra al cargar otro y al cerrar la sesión (NC-12).
- Se quita la plantilla `inst/report/report.Rmd` y su vía por pandoc.
  `rmarkdown` ya no se usa, pero sigue en las dependencias hasta revisarlas.
- Pruebas nuevas en `Developer/Numora/tests/testthat/test-auditoria.R`
  (NB-15), una por punto arreglado.

### Límites conocidos

- **Pares con varias respuestas principales:** la corrección entre
  respuestas cuesta potencia. En simulación (cuatro grupos de 5, un
  desplazamiento de 2 DE entre dos de ellos), la potencia de ese par baja de
  0,47 a 0,25 con tres respuestas en la familia; con rangos y 5 unidades por
  grupo, ningún par puede salir significativo. Con una sola respuesta
  principal (las demás, secundarias o exploratorias) no hay coste.
- **Gompertz:** un grupo con alguna unidad sin curva no se compara; el valor
  final de cada unidad (paso 3) sí se puede comparar.

## 1.1.0 (02-10-2026) · más tipos de respuesta y de diseño, Planificar y reproducibilidad

**Con los mismos datos y las mismas opciones, casi todo da lo mismo que en la
1.0.1.** Lo nuevo solo se activa al elegirlo. Lo que puede dar otro resultado
o otro texto es esto:

- **d de AKP** (Algina, Keselman y Penfield, 2005): la constante de
  reescalado del recorte del 20 % es ahora la exacta, 0,641940… (la raíz de
  la varianza winsorizada de la normal estándar), en lugar de la cifra
  redondeada 0,642. La d baja un 0,01 %: cambia en el cuarto decimal
  significativo y coincide con `WRS2::akp.effect()`.
- **Párrafo de métodos que salía vacío:** en dosis, curvas, bloques, pareado
  y un reactor, el paso 6 dejaba vacío el párrafo de métodos y su sección del
  informe. Ahora cada tipo de análisis lleva su párrafo.
- **Pruebas previas en curvas y dosis:** sus números no cambian, pero el
  informe y el párrafo de métodos llevan frases nuevas que declaran la prueba
  previa (curvatura de las curvas; falta de ajuste de la recta de dosis) como
  un procedimiento en dos etapas.
- Los textos de la opción por rangos para valores censurados ya no dicen que
  Numora no tenga métodos de supervivencia.

### Análisis nuevos

- **Recuentos, éxitos de n ensayos y categorías.** «Tipo de respuesta» en
  «2 · Variables»: medida continua (lo de siempre), recuento, éxitos de n
  ensayos o categoría.
  - Categorías: tabla de contingencia con χ² de Pearson; si alguna frecuencia
    esperada es menor que 5, la prueba exacta de Fisher. V de Cramér; con dos
    categorías, diferencia de proporciones (IC de Newcombe), razón de odds y
    razón de riesgos por par.
  - Recuentos y éxitos: `glm` de Poisson (razones de tasas, con exposición
    opcional) o binomial (razones de odds). La sobredispersión se corrige
    siempre (dispersión de Pearson acotada por debajo en 1), elegido por
    simulación: sin corregir, el error de tipo I llegaba a 0,55.
  - Una fila por unidad experimental; con réplicas técnicas sin identificar
    se bloquea.
- **Curvas no lineales.** Con la dosis marcada, «Forma de la dosis–respuesta»:
  log-logística de 4 parámetros (EC50 con IC por perfil) o Monod (μmax, Ks);
  con un segundo factor, sus curvas se comparan con la F de modelos anidados.
  Con «Curvas», «Gompertz modificado (P, Rm, λ)»: una curva por unidad (al
  menos 5 muestreos) y Welch entre condiciones. Si `nls()` no converge, se
  dice; nunca se inventa un valor.
- **ANCOVA.** «Covariables (opcional)» en «2 · Variables» y «Comparar los
  grupos ajustando por la covariable (ANCOVA)»: F de tipo II, medias
  ajustadas, pares con Holm/BH, prueba de pendientes paralelas (si no lo son,
  comparaciones en valores de la covariable y región de Johnson-Neyman) y
  diagnósticos (Cook, palanca, extrapolación).
- **Regresión múltiple.** «Efecto de cada predictor (regresión múltiple)»:
  coeficientes con IC, F de tipo II, R² y R² ajustado, VIF, prueba de
  Cook-Weisberg y coeficientes estandarizados opcionales.
- **Tres factores.** «Tercer factor (opcional)», con un segundo factor
  elegido: factorial completo con Welch-James (o la F clásica de tipo II con
  celdas de 1 o 2 unidades), medias por celda y marginales con pares.
- **Análisis complementarios** (paso 4, panel plegado; ninguno cambia el
  análisis principal):
  - concordancia de **Bland-Altman** entre dos métodos (sesgo y límites con IC
    exacto; con medidas repetidas, MOVER);
  - **correlación parcial** de Spearman y Pearson;
  - **Friedman** (con Conover o Wilcoxon por pares) y **dos factores por
    rangos** (ART y ATS);
  - **factores de Bayes** JZS junto a cada t de dos grupos y pareada, y del
    ANOVA de un factor, siempre al lado de p, nunca en su lugar.

### Valores censurados con métodos de supervivencia

- Opción nueva, la primera y recomendada en la tarjeta de valores censurados
  del paso 2: «Analizar con métodos de supervivencia (Kaplan-Meier, Turnbull
  y Peto-Peto)».
- Kaplan-Meier invertido con un límite de detección; Turnbull con límites
  distintos. Los grupos y los pares se comparan con Peto-Peto (Holm). Se dan
  la mediana, Q1, Q3 y la media de Kaplan-Meier («≤» si el valor más bajo es
  censurado). Coincide con NADA.
- Solo para grupos independientes con un valor por unidad; con otros diseños
  se rechaza con un mensaje.
- **Paquete nuevo de la app: `survival`** (viene con R; no hay que
  descargarlo).

### Pruebas previas declaradas e historial

- La prueba previa que elige el método (curvatura de las curvas, umbral
  0,05) o que solo avisa (falta de ajuste de la recta de dosis) se muestra
  con su p, su umbral, lo que se intentó, lo que se eligió y por qué
  (Rochon et al., 2012).
- **Historial de análisis de esta sesión:** cada «Ejecutar análisis» con los
  mismos datos queda anotado (opciones, métodos, pruebas previas y qué
  cambió), con el informado señalado. Si se ejecutó más de una vez, el
  párrafo de métodos lo dice.

### Planificar: potencia y tamaño de muestra

- Página nueva **«Planificar»** en la barra de arriba, antes del
  experimento. Exactos: t de dos grupos, t pareada, ANOVA de una vía y dos
  proporciones. Por simulación con semilla: Welch con varianzas distintas,
  Yuen y dos factores cruzados.
- Devuelve n por grupo, n total, la potencia alcanzada y la curva de
  potencia. El efecto se puede tomar del experimento analizado, con aviso de
  que suele estar inflado.

### Editor de datos

- Tarjeta **«Corregir celdas»** en el paso 1: doble clic en una celda,
  motivo opcional y «Deshacer el último cambio». Cada cambio queda en la
  trazabilidad, en el informe y en los métodos. El fichero del disco no se
  modifica.

### Reproducibilidad

- **Guion R reproducible** (Exportar): un `.R` comentado en español y los
  datos analizados en `.csv`. Rehace el análisis solo con R base, stats, car
  y nlme (un factor, dos factores, pareado y curvas) con el mismo efecto, IC,
  p y ajuste, y dice al final lo que no reproduce.
- **Reabrir un análisis:** el «Registro del análisis» (`.json`) lleva los
  datos, las variables, las exclusiones y las opciones. Al cargarlo en el
  paso 1, Numora lo restaura todo y recalcula los mismos resultados. Los
  controles del filtro de estabilidad no se restauran en pantalla (su
  resumen y los datos filtrados sí).
- `DESCRIPTION` (versión, autor con ORCID, GPL ≥ 3, R ≥ 4.2.0),
  `versiones_paquetes.tsv` con las versiones comprobadas y `CITATION.cff` al
  día.
- Prueba de la interfaz completa con `testServer` y pruebas en Linux
  (Docker, R 4.5.3). GitHub Actions «Pruebas de Numora», que solo se lanza a
  mano.

### Validación externa y simulación global

- Cada análisis se repite con paquetes independientes (WRS2, PMCMRplus,
  rstatix, emmeans, effectsize, MBESS, car, survival, BayesFactor); solo en
  las pruebas, la app no los usa. Las diferencias de convención que quedan
  (IC de η² parcial y ω², p de Welch-James, IC de lincon…) están
  documentadas.
- Nueve conjuntos de ejemplos publicados (sleep, PlantGrowth, InsectSprays,
  ToothGrowth y otros) con su fuente.
- Validación global repetida: los 55 escenarios del motor dan exactamente lo
  mismo que en la versión anterior, y las fases A–D (reactor, bloques, dosis
  y correlación, pareado y curvas) quedan dentro de lo documentado.
- Cada análisis nuevo tiene su simulación de calibración (error de tipo I,
  error por familia y cobertura) en `Developer/Numora/tests/simulation/`.

### Límites conocidos

- **ANCOVA con grupos de tamaño distinto en los que el más pequeño es el más
  variable:** el error de tipo I llega a 0,18 (como en el ANOVA clásico).
  Numora avisa (Levene o cociente de varianzas > 4), pero no lo corrige.
- **Gompertz:** P, Rm y λ son tres preguntas sin corrección conjunta; sin
  diferencia real, alguna sale significativa el 8–14 % de las veces.
- **Peto-Peto** es algo liberal (0,061–0,066) con 3 grupos de 5 a 8
  unidades.
- **Media pareada con cambios muy asimétricos:** el error de tipo I llega a
  0,18; ya estaba documentado (usa la media recortada o los rangos).
- **Una covariable y un tercer factor a la vez** no se analizan todavía, ni
  se combinan con bloque, dosis, pareado, curvas o un reactor.
- **Correlación parcial de Spearman** algo liberal (0,055–0,061); **ART**
  algo liberal y **ATS** conservador con 3 unidades por celda.
- **Bland-Altman** supone diferencias normales: con colas pesadas la
  cobertura de los límites baja a 0,85–0,91, y Shapiro-Wilk lo avisa.
- **Recuentos y éxitos** con datos realmente de Poisson o binomiales y pocas
  unidades: la corrección de la dispersión hace la prueba conservadora.

## 1.0.1 (01-10-2026) · curvas de varias unidades

**Lo que antes se bloqueaba ahora se puede analizar:** varias unidades por
condición, cada una muestreada varias veces (el tiempo cambia dentro del
identificador). Con los mismos datos de antes, el resto de análisis da lo
mismo.

- **«Curvas»**, nueva clase de repetición en «2 · Variables»: cada unidad es
  una curva y las condiciones se comparan en su **nivel** (en el tiempo
  medio) y su **tendencia** (pendiente) con un modelo mixto (`nlme::lme`,
  nivel y pendiente propios de cada unidad, autocorrelación CAR1; Laird y
  Ware, 1982). Los grados de libertad son los de las unidades (unidades −
  condiciones), no los de los puntos.
- **Mínimo de 3 unidades por condición**; con menos se bloquea con la
  explicación. Lo decidió la simulación (`fase_d_mixto.R` y
  `fase_d_mixto_app.R`, 2000 réplicas): error por familia de 0,02–0,05 en
  todos los escenarios.
- **Curvas que se doblan** (saturación, como el metano acumulado de un BMP):
  si las curvaturas de las unidades se apartan de 0 (p < 0,05), la recta no
  vale y se responde con el valor de cada unidad (Welch sobre su nivel y su
  pendiente; Matthews et al., 1990). Sin esta regla el modelo no detectaba
  nada en la simulación.
- Siempre se da al lado el valor de cada unidad (Welch) y se avisa si dice
  otra cosa; si el modelo no converge, responde ese valor.
- Holm o BH por separado en el nivel y en la tendencia; tablas, gráfico de
  curvas con las rectas del modelo, informe y párrafo de métodos.
- Ejemplo nuevo `reactores_curvas.csv` (doce digestores, tres condiciones).
- Textos de bloqueo y de ayuda reescritos para nombrar la opción «Curvas».

## 1.0.0 (01-10-2026) · primera publicación

Primera versión publicada. Reúne todo el desarrollo previo, que se numeró
internamente de la 2.0.0 a la 3.1.0 sin publicarse (abajo, por si un informe
de prueba lleva uno de esos números).

- **Grupos independientes** con uno o dos factores: t de Welch, ANOVA de
  Welch, media recortada y rangos, con comparaciones múltiples (Holm/BH), su
  tamaño del efecto y análisis de sensibilidad; valores censurados;
  controles de validación; equivalencia frente a un control.
- **Ensayos por bloques** (inóculos, tandas).
- **Dosis–respuesta** (pendiente frente a una dosis numérica) y
  **correlación** entre respuestas.
- **Un solo reactor** en varias etapas, con la autocorrelación entre
  muestreos (resultado solo descriptivo de ese reactor).
- **Las mismas unidades antes y después** (pareado), también como cociente
  en escala log.
- Lee CSV, TXT, Excel y el Excel para Numora de BioTracker; informe HTML,
  tablas, párrafo de métodos con referencias y trazabilidad.

# Desarrollo previo (numeración interna, sin publicar)

## 3.1.0 (01-10-2026)

### El cambio como cociente (escala log del pareado)

**No cambia nada con los mismos datos** salvo que se marque la opción nueva.

- **Opción en «4 · Análisis»**, solo en el diseño pareado: «Analizar el
  cambio como cociente (escala log)». Se analiza log(después / antes) con el
  mismo estimando (t, media recortada o Wilcoxon) y el resultado se devuelve
  como cociente (1 = sin cambio) con su intervalo y el % de cambio; la tabla
  de cada unidad da su cociente y el gráfico usa eje log con la media
  geométrica de cada condición. Cita: Keene (1995).
- **Necesita valores positivos:** con algún valor ≤ 0 en una respuesta, error
  que lo dice (`val_paired_log_nonpositive`).
- **Aviso en escala original:** si la unidad mayor es 3 o más veces la menor
  (`PAIRED_LOG_HINT`), una nota propone la escala log por si el cambio es
  proporcional (`val_paired_log_hint`).
- **Por qué es opcional y no por defecto** (simulación
  `Developer/Numora/tests/simulation/fase_d/fase_d_log.R`, 10 000 réplicas):
  con cambios proporcionales y unidades muy distintas (σ log = 1), la t sobre
  log(cociente) mantiene el error de tipo I en 0,04–0,05 con cobertura
  0,95 y dobla o triplica la potencia de la t sobre las diferencias (6 pares:
  0,26 frente a 0,10); con unidades parecidas, las dos dan lo mismo. Si el
  cambio es asimétrico incluso en log, la t en log sube a 0,08–0,11: la
  escala no arregla eso, y sigue el aviso de asimetría.

## 3.0.0 (01-10-2026)

### Las mismas unidades antes y después (fase D del plan, primera entrega)

**Cambia con los mismos datos** solo si un identificador aparece en varias
condiciones: hasta la 2.9.0 eso se clasificaba como «Medidas repetidas» y el
análisis se bloqueaba. Ahora se ofrece **«Las mismas unidades en cada
condición (pareado)»**, y una clasificación antigua «repeated» de un
identificador así se lee como pareada.

- **Dónde se elige:** en «2 · Variables», cuando el identificador de unidad
  aparece en varias condiciones (`stats_design.R`). Si cada unidad tiene
  además varias medidas en el tiempo dentro de una condición, se bloquea
  (`val_paired_time_course`): eso necesita el modelo mixto de la segunda
  entrega. Las réplicas técnicas de una unidad en una condición se promedian
  antes.
- **Lo que hace el análisis** (`stats_paired.R`), sobre las diferencias de
  cada unidad:
  - estimando media: t pareado; media recortada: la media recortada al 20 %
    de las diferencias, desde 6 pares (con menos, la t); rangos: Wilcoxon de
    rangos con signo, exacto sin empates, con el desplazamiento de
    Hodges-Lehmann;
  - todos los pares de condiciones o frente a la referencia, con Holm o BH
    dentro de cada familia y los intervalos al nivel correspondiente;
  - la referencia propuesta es la condición llamada «antes», «pre», «basal»
    o «t0»: cada cambio se lee «después − antes»;
  - al lado, el otro estimando y la comparación como si las unidades fueran
    distintas (Welch), plegada, para ver lo que gana el emparejamiento, y la
    correlación entre condiciones.
- **Las comprobaciones y avisos:**
  - error con un segundo factor o un bloque (aún no), con una sola condición
    y con valores censorados por rangos (un cambio necesita los dos valores);
  - con menos de 3 pares no se da p;
  - con rangos, aviso cuando el número de pares no permite una p
    significativa con el tamaño de la familia (la p exacta mínima es 2/2ⁿ);
  - asimetría de las diferencias (Shapiro), desacuerdo entre los dos
    estimandos, respuesta que depende de una unidad y unidades sin todas las
    condiciones.
  - Si el nivel pedido para el intervalo de Wilcoxon no se alcanza con tan
    pocos pares, se da el más amplio posible con su nivel real.
- **Resultados e informe:** tarjeta «Pareado por …», pestañas Cambios,
  Condiciones y Diferencias por unidad, y un gráfico con una línea por unidad;
  métodos e informe citan a Student (1908), Wilcoxon (1945), Hodges y
  Lehmann (1963), Wilcox (2017) y Welch (1938).
- **Validación por simulación** (`Developer/Numora/tests/simulation/fase_d/`):
  10 000 réplicas
  para elegir y 5000 con la app tal cual:
  - con cambios simétricos, error de tipo I de 0,03 a 0,054 con la t, ≤ 0,054
    con Wilcoxon y de 0,04 a 0,06 con la media recortada; Holm con tres
    condiciones, ≤ 0,052;
  - Wilcoxon con 3–5 pares cubre su nivel real (75 %, 87,5 %, 93,75 %), que
    la tabla indica;
  - límite: con cambios muy asimétricos la t llega a 0,15–0,18, y el aviso
    de Shapiro apenas lo detecta con menos de 8 pares; por eso se enseña
    siempre el otro estimando;
  - comparar las mismas unidades como grupos encuentra un cambio de 1 DE en
    el 2–7 % de los casos (el pareado, en el 51 % con 6 pares).
- **Ejemplo** `reactores_antes_despues.csv`: seis reactores antes y después
  de añadir oligoelementos; pareado, el cambio sale claro (p < 0,005), y
  como grupos no (p ≈ 0,6).
- **Guía rápida:** sección «Antes y después» con su captura
  (`capturas/7_pareado.json`); la lista «No sirve para» se pone al día.
- **«Para qué no sirve»:** ahora habla de los cursos temporales de varias
  unidades; el antes y después ya no está en esa lista.
- **Otros:** `expect_s3_class` en el ejecutor mínimo de las pruebas (sin
  testthat, dos pruebas de 2.7.0 y 2.8.0 fallaban por eso).
- **Pruebas:** `test-pareado.R`; la suite, 30 ficheros y 8735 comprobaciones sin fallos (R 4.6.1).

## 2.9.0 (01-10-2026)

### Dosis–respuesta y correlación entre respuestas (fase C del plan de ampliación)

**Nada cambia con los mismos datos** si no se marca la dosis numérica ni el
módulo de correlación.

- **Dosis numérica:** cuando los niveles del factor son números, el paso 2
  ofrece «El factor es una dosis numérica: ajustar una recta»
  (`stats_dose.R`).
  - **La pendiente:** la de las medias por dosis, con la varianza propia de
    cada dosis y los gl de Satterthwaite (como Welch), con su intervalo y su
    p corregido en la familia.
  - **¿Basta una recta?** Con cuatro dosis o más, una prueba de Welch-James
    comprueba si las medias se apartan de ella.
  - **R² y la recta clásica:** el R² sobre las unidades y la recta clásica
    de mínimos cuadrados, plegada y solo para comparar.
  - **Avisos:** si una recta no basta, con menos de 3 dosis con dos unidades,
    y si la DE de una dosis es más de 5 veces la de otra con tres unidades
    por dosis o menos.
- **Correlación entre respuestas:** módulo del paso 4, con una fila por
  unidad, en cualquier modo salvo un solo reactor.
  - Spearman con el intervalo de la z de Fisher y la varianza de Fieller,
    Hartley y Pearson (1957), y Holm entre los pares;
  - Pearson al lado;
  - pestaña «Correlaciones» con su gráfico de dispersión.
- **Resultados:**
  - tarjeta «Dosis: …» con «Tendencia significativa / Sin tendencia
    significativa»;
  - pestañas Pendientes y Medias por dosis, y un gráfico con las unidades,
    las medias y la recta;
  - tablas, métodos e informe, que citan a Satterthwaite (1946), Welch
    (1938), Johansen (1980), Fieller et al. (1957) y Bonett y Wright (2000).
- **Validación por simulación** (`Developer/Numora/tests/simulation/fase_c/`,
  5000 réplicas):
  - pendiente: error de tipo I de 0,03 a 0,05 con DE igual o una dosis más
    variable, y de 0,06 a 0,08 con la DE ×5 a lo largo de las dosis; en ese
    caso, MCO 0,18 y HC3 0,11;
  - falta de ajuste: ≤ 0,054 (F clásica 0,097);
  - Spearman: cubrió 0,95 desde 8 unidades; Pearson, 0,84 con datos
    asimétricos.
- **Ejemplo** `botellas_metanol_dosis.csv`: 15 botellas con cinco dosis de
  metanol, CH₄ y AGV.
- **Guía rápida:** sección «Dosis y correlación» con su captura
  (`capturas/6_dosis.json`).
- **«Para qué no sirve»:** ahora habla de la regresión con varias variables
  y de las curvas no lineales; la pendiente frente a una dosis y la
  correlación ya no están en esa lista.
- **Pruebas:** `test-dosis.R`; la suite, 29 ficheros y 8398 comprobaciones sin fallos (R 4.4.0).

## 2.8.0 (01-10-2026)

### Ensayos por bloques (fase B del plan de ampliación)

**Nada cambia con los mismos datos** si no se indica un bloque.

- **Dónde se elige:** «Bloque (opcional)» en «2 · Variables», para el
  inóculo, la tanda o el día de montaje.
- **Lo que hace el análisis** (`stats_block.R`):
  - compara los tratamientos dentro de cada bloque, con un modelo aditivo
    tratamiento + bloque y errores estándar robustos HC3;
  - todos los pares o frente al control, con Holm o BH dentro de cada
    familia y los intervalos al nivel correspondiente;
  - el control positivo sigue fuera de las comparaciones.
- **Las comprobaciones:**
  - error si el bloque es el factor, el identificador o va con un segundo
    factor, o si cada bloque tiene un solo tratamiento (bloque y tratamiento
    confundidos);
  - aviso si un bloque tiene un solo tratamiento o si los bloques son
    incompletos;
  - un bloque con un solo nivel se ignora;
  - con réplicas en cada celda, una prueba F dice si el efecto cambia entre
    bloques;
  - con una unidad por celda hay un aviso de que el resultado es prudente.
- **Resultados:**
  - tarjeta «Ajustado por …», con la DE entre bloques y la residual;
  - lo que daría ignorar el bloque, plegado;
  - pestañas Contrastes, Tratamientos y Modelo, y un gráfico con las medias
    de cada bloque unidas;
  - tablas, métodos e informe, que cita a MacKinnon y White (1985) y a Long
    y Ervin (2000).
- **Validación por simulación** (`Developer/Numora/tests/simulation/fase_b/`,
  2000 réplicas): con 2 a 4 bloques, 1 a 3 unidades por celda y varianzas
  distintas, el error por familia no pasó de 0,044. En el peor caso:
  - el modelo aditivo clásico llegó a 0,078;
  - un GLS con una varianza por tratamiento, a 0,15;
  - ignorar el bloque mantuvo el error, pero perdió casi toda la potencia
    cuando los bloques diferían.
- **Ejemplo** `bmp_tres_inoculos.csv`: el mismo BMP con tres inóculos. Sin
  bloque se pierden dos de las tres diferencias (p = 0,22); con él, las tres
  quedan en p < 0,002.
- **Guía rápida:** sección «Ensayos por bloques» con su captura
  (`capturas/5_bloque.json`).
- **Pruebas:** `test-bloque.R`; la suite, 28 ficheros y 8171 comprobaciones sin fallos (R 4.4.0).

## 2.7.0 (01-10-2026)

### Un solo reactor: describir sus etapas (fase A del plan de ampliación)

**Nada cambia con los mismos datos** salvo lo que antes se bloqueaba: un
reactor muestreado en sus etapas.

- **Dónde se elige:** en «2 · Variables», la tarjeta «Unidad experimental»
  ofrece **«Un solo reactor: describir sus etapas»**. Sale cuando las filas
  están en el tiempo sin identificador (o con uno que no se repite), y cuando
  un único identificador recorre todas las etapas (sale la primera, con un
  texto propio).
- **El Excel para Numora de un solo reactor** propone ahora la etapa como
  factor.
- **Lo que hace el análisis:**
  - el modelo es un GLS con autocorrelación de tiempo continuo (CAR1) y una
    varianza por etapa (`stats_reactor.R`);
  - los intervalos y los p se calculan con la autocorrelación más alta
    compatible con los datos: el límite superior de su intervalo de
    verosimilitud perfilada al 75 %;
  - se comparan todos los pares de etapas, o cada una frente a la de
    referencia;
  - Holm (o BH en la exploratoria) corrige dentro de cada familia, con los
    intervalos al nivel correspondiente.
- **Las salvaguardas:**
  - una etapa con menos de 6 muestreos se describe sin p;
  - no hay p con una correlación entre muestreos seguidos de más de 0,95, ni
    si el modelo no converge;
  - hay aviso si una etapa tiene una tendencia de más del 2 %/d, y siempre
    sobre la confusión de etapa y tiempo.
- **Resultados:**
  - una tarjeta por variable con la etiqueta «Solo describe este reactor»,
    la correlación estimada y la usada, y los muestreos independientes
    equivalentes;
  - lo que daría una t sobre los muestreos, plegado y solo para comparar;
  - pestañas Etapas, Contrastes y Modelo, y un gráfico en el tiempo;
  - tablas en CSV y Excel, párrafo de métodos e informe, que cita a Pinheiro
    y Bates (2000) y a Zuur et al. (2009).
- **Validación por simulación**
  (`Developer/Numora/tests/simulation/fase_a/`):
  - con 6 a 20 muestreos por etapa y una correlación de 0 a 0,8 entre
    muestreos seguidos, error de tipo I ≤ 0,047, error por familia ≤ 0,043
    con tres etapas y cobertura ≥ 0,94;
  - en el peor caso, la t sobre los muestreos llegó a 0,56 y el GLS con la
    autocorrelación estimada, a 0,26.
- **Ejemplos:**
  - `continuous_reactor.csv` pasa de bloqueado a analizable;
  - nuevo `biotracker_airlift.xlsx`: el airlift de BioTracker en dos etapas
    de salinidad. Su etapa 1 no es estacionaria, y RE CH₄ y la biomasa salen
    sin p, con su motivo.
- **Guía rápida:** sección «Un solo reactor» con su captura
  (`capturas/4_reactor.json`).
- **Pruebas:** `test-un-reactor.R`; la suite, 27 ficheros y 7941 comprobaciones sin fallos (R 4.4.0).

## 2.6.0 (01-10-2026)

### Controles de validación fuera de la inferencia (N10)

**Cambia el resultado con los mismos datos** cuando hay un control positivo
(la celulosa de un ensayo BMP) y no se toca nada.

- Un control de validación (el positivo marcado en «Qué comparar»; por
  defecto, los que la app reconoce como control positivo) sale de la prueba
  global, de las comparaciones por pares y de la corrección por
  multiplicidad. Se describe aparte, sin prueba: media ± DE, n, IC t al 95 %
  y CV, en la pestaña nueva «Controles de validación» de Resultados, en el
  informe y en CSV/Excel. Sirve para juzgar si el ensayo es válido frente al
  criterio del protocolo (Holliger et al., 2016); la app no da el valor
  teórico.
- Nota visible en Resultados, en métodos, en el informe y en la
  trazabilidad («Controles de validación»), y en el registro JSON
  (`validation_controls`).
- En «Qué comparar» (con 3 o más grupos) se eligen los controles de
  validación y se pueden **incluir en las comparaciones**, como antes de la
  2.6.0; sin ninguno marcado, todo queda como antes.
- Un control de **referencia** (el grupo frente al que se compara, p. ej. un
  blanco) nunca se aparta: si el control de validación es también la
  referencia, se queda con un aviso. Si quedarían menos de dos grupos, se
  queda con un aviso.
- BMP de ejemplo, `vs_removal`, Lodo B − Lodo A: ahora t de Welch,
  −7,87 [−11,93; −3,80], p = 0,0059; con la celulosa en la familia
  (Games-Howell), [−13,09; −2,65], p ajustada 0,0128 (un 28 % más ancho). Con
  las dos respuestas principales, Bonferroni al 97,5 %: [−12,99; −2,75].

### Etiqueta del factor en la columna de grupos (N11)

No cambia ningún resultado. La columna «Grupo» de las tablas de
descriptivos, de validación e independencia, y de CSV/Excel, lleva la
etiqueta del factor (p. ej. «Tratamiento»); si repite otro encabezado, sigue
«Grupo».

### Hodges-Lehmann exacto según n1 × n2 (N11)

**Puede cambiar el resultado con los mismos datos**: el IC de Hodges-Lehmann
y la p de Mann-Whitney con un grupo de 50 o más.

- El IC y la p son exactos mientras **n1 × n2 ≤ 2500** (antes, mientras los
  dos grupos tenían menos de 50); por encima, la aproximación normal con
  corrección por empates. Todo lo que era exacto lo sigue siendo; pasan a
  exactos, por ejemplo, 50 × 50, 10 × 250 o 2 × 50 (este último ya admite el
  99 %). Da lo mismo que `wilcox.test(conf.int = TRUE, exact = TRUE)`.
- El método (exacto, asintótico o mixto entre pares) sale en la columna
  `HL_method` de la tabla global y en la justificación de la prueba.
- Visto al comprobarlo, sin cambiar: por encima del umbral, con un grupo
  diminuto y otro enorme (5 × 510, 2 × 1260), la aproximación normal puede
  dar un IC algo más estrecho que el exacto.

### Aviso de Welch y Games-Howell con un grupo muy pequeño (N13)

No cambia ninguna p. Nota en Resultados, frase en métodos y motivo de
confianza «moderada» cuando se comparan medias con un grupo de 2 o 3 valores
y otro al menos el doble de grande (el cuádruple con dos grupos): en la
simulación (`Developer/Numora/tests/simulation/n13/`) esos diseños rechazan
un 6–9 % en lugar del 5 %.

### Modo oscuro

No cambia ningún resultado. Contraste corregido en el botón de borrar
(contorno rojo), la insignia «Diferencia significativa» y los números de los
pasos y de las explicaciones. Los gráficos siguen sobre fondo blanco, como se
exportan.

### Ejemplo con seis réplicas por grupo

- `bmp_codigestion.csv` en «Cargar un ejemplo»: 24 botellas de una
  codigestión (lodo solo y con 10, 20 y 30 % de grasa), seis por mezcla. Es
  el primer ejemplo con el que sale la pestaña «Sensibilidad»; una botella
  del 30 % está en parte inhibida y el escenario sin extremos sale
  «desplazado» (p = 0,070 con ella; < 0,001 sin ella).
- Guía rápida: captura de «Sensibilidad» rehecha con este ejemplo
  (`capturas/3_sensibilidad.json`).
- Pruebas: 26 ficheros, 7619 comprobaciones, sin fallos (R 4.4.0). La de
  Hodges-Lehmann exacto ya no depende de cómo rotula `wilcox.test()` el
  nivel de confianza, que cambió en R 4.6.

## 2.5.0 (30-09-2026)

### Pie de autoría

No cambia ningún resultado. Pie pequeño y gris al final de todos los pasos,
como en BioTracker: «Numora 2.5.0 · © 2026 David Garrido Rodríguez · Licencia
GPL-3.0-or-later · Cómo citar». Al pasar el ratón dice que la autoría es de la
aplicación, no de los datos; «Cómo citar» abre la cita con la versión.

### Estado estacionario como en BioTracker (filtro de estabilidad)

**Puede cambiar el resultado con los mismos datos** si se elige el nuevo uso
«Valor de cada unidad».

- Dos criterios nuevos en el paso 3, los primeros de la lista:
  - **Tramos estables (criterio de BioTracker)**: el de SC-122/SC-123 de
    BioTracker, copiado en `stable_periods()`: tramos de N o más muestreos
    seguidos de una unidad en los que ningún valor difiere de otro más de X
    (en % del menor valor absoluto, 2 % por defecto, o en la unidad de la
    variable) y cuya tendencia no pasa de un máximo (2 % de la media por
    unidad de la columna de orden; vacío = sin comprobar).
  - **Marcas de BioTracker**: las filas con «Estado estacionario» = Sí del
    Excel para Numora, agrupadas por su «Tramo de estado estacionario». No
    mira los valores. Sin esa columna, error que lo dice.
- **Tramo que entra**: el último (por defecto), todos o el n-ésimo de cada
  unidad; con columna Etapa, dentro de cada etapa.
- **Resumir cada unidad en la media de su estado estacionario** (marcado por
  defecto): cada unidad (y etapa) entra con la media de cada respuesta en sus
  muestreos del tramo, en la fila de su último muestreo. Un valor censurado
  («< LD») deja vacía la media de su unidad. Sin resumir, los muestreos de
  una unidad siguen siendo pseudorréplicas y el análisis se bloquea.
- Uso nuevo del filtro, **Valor de cada unidad: su estado estacionario**
  (por defecto): se aplica al análisis principal sin motivo de control de
  calidad, porque no es una exclusión sino la definición del valor de cada
  unidad. Solo con tramos, marcas o últimas observaciones. El párrafo de
  métodos lo dice así; la trazabilidad guarda todos los ajustes.
- La vista previa añade la columna del criterio elegido; los avisos de
  unidad valen para los cuatro criterios que siguen a una unidad.
- El aviso del paso 2 para un Excel con varios muestreos por unidad
  recomienda ahora las marcas de BioTracker como valor de cada unidad.

### Significativa o no, en las tarjetas

- Cada tarjeta de resultados lleva la etiqueta **Diferencia significativa** o
  **Sin diferencia significativa** (p corregido en su familia frente a α);
  en una respuesta exploratoria, **Indicio (exploratorio)** / **Sin indicio**.
  Al pasar el ratón explica qué significa y qué no («no significativo» no
  es «no hay efecto»). También en el informe HTML.

### Primaria, secundaria y exploratoria explicadas

- Debajo de los selectores de familia, **¿Qué significa cada papel?**: qué es
  cada una, con qué se corrige y cómo se lee su resultado, y por qué se
  decide antes de ver los datos. La etiqueta de papel de cada tarjeta lo
  resume al pasar el ratón.

### Sin paquetes .zip ni datos de demostración (simplificación)

- **Fuera el paquete `biotracker-numora-v1`** (.zip): BioTracker ya solo
  exporta el Excel para Numora. Se borran su lector y sus comprobaciones
  (`data_manifest.R`, 1161 líneas), su SHA-256 propio (`sha256.R`), sus textos
  (`i18n_manifest.R`: quedan 9 de 117 claves, las que usa el Excel), la ficha
  de devolución a BioTracker (`numora_analysis_record.json`), el nivel de
  referencia declarado en el manifiesto y las etiquetas de factores de su
  diccionario. Un .zip ya no se abre: hay que exportar de nuevo el
  experimento como Excel para Numora.
- **Fuera los datos de demostración**: los ejemplos bastan. El conjunto
  sintético sigue en los tests (`helper-demo-data.R`).
- **Ejemplos**: dos Excel para Numora exportados por BioTracker 2.5 de sus
  ejemplos sintéticos (`biotracker_bmp.xlsx`, `biotracker_botellas.xlsx`,
  rehechos con `Developer/Numora/make_bt_examples.R`), primeros en «Cargar un
  ejemplo», y los tres CSV de siempre.
- El paso 1 explica cómo traer el Excel para Numora (Exportar o Estudios en
  BioTracker) y lo que Numora hace con él.
- Con el filtro como «Valor de cada unidad» ya no sale el aviso de «la
  depuración elimina el X %»: quedarse con un valor por unidad lo hace por
  diseño. Los textos dicen «últimas observaciones» o «estado estacionario»
  según el criterio.
- Tarjetas de resultados más anchas (dos por fila en un portátil): con tres,
  la columna del p corregido quedaba cortada.
- Guía rápida con capturas nuevas (el recorrido con el Excel BMP y el filtro
  «Valor de cada unidad» con el de botellas) y README al día.
- Pruebas: `test-estacionario.R`; los tests que usaban los paquetes usan
  ahora `helper-bmp.R` (los mismos datos, con etiquetas y unidades como las
  de un Excel para Numora). Fuera `test-manifest.R` y las fixtures del
  paquete.

## 2.4.0 (29-09-2026)

### Excel para Numora de BioTracker (N1)

- Numora reconoce el **Excel para Numora** que exporta BioTracker (xlsx con
  las hojas datos, variables, notas y manifiesto; el CSV con solo los datos;
  y sus versiones en inglés) y lo dice en Datos con una tarjeta **Origen**:
  experimento(s), huella SHA-256, versión de BioTracker, unidad, blancos y
  sello de errores, y la tabla de variables con etiqueta, unidad y estados.
- Propuesta del paso 2: unidad = Unidad (o una columna nueva «Experimento ·
  Unidad» si varios experimentos repiten códigos), factor = Tratamiento con
  dos niveles o más (si no, Experimento; nunca Etapa), tiempo = Día. Nunca
  Muestra, Muestreo, Fecha ni Hora como unidad. Con varios muestreos por
  unidad, el paso 2 explica cómo quedarse con un valor por unidad (paso 3,
  «Últimas observaciones» con 1).
- Las columnas «· estado» no se ofrecen como respuesta ni factor: los
  censurados se escriben «< LD» y pasan por la tarjeta de censurados; los no
  válidos quedan vacíos con aviso; los demás estados salen como información.
- Etiquetas y unidades de la hoja variables (o de la cabecera del CSV) en
  tablas, figuras e informe.
- Avisos en Datos: pseudorreplicación, sello de errores de BioTracker, una
  sola unidad por grupo. Las filas con Papel = Blanco quedan fuera por
  defecto («Incluir los blancos» las recupera, con aviso). Los controles
  positivos nunca se proponen como referencia.
- El informe y la trazabilidad citan el experimento y su SHA-256. La ficha
  de devolución a BioTracker no se ofrece para el Excel.
- Los paquetes `.zip` (`biotracker-numora-v1`) se siguen abriendo igual.
- Pruebas: `test-biotracker-excel.R` (170 comprobaciones) con tres Excel de
  ejemplo en `Developer/Numora/tests/fixtures/biotracker-excel/`.

### Dos factores: Welch-James en lugar de HC3 (N2)

**Puede cambiar el resultado con los mismos datos.**

- Los efectos principales y la interacción del modelo de dos factores se
  contrastan con la prueba de **Welch-James** (Johansen, 1980; Keselman,
  Wilcox y Lix, 2003): cada celda con su varianza, como el Welch de un
  factor, sobre las medias de celda sin ponderar. Con un término de 1 gl es
  la t de Welch de su contraste, así que en un 2×2 la p de la interacción es
  la del contraste de interacción. Los gl del denominador son aproximados y
  salen con un decimal.
- Antes (2.3.0) era el tipo II con errores HC3 de `car`, que con pocas
  unidades por celda daba demasiados falsos positivos en los efectos
  principales (0,07 en 2×2 con 3 por celda, 0,10-0,14 en 2×3, 0,18-0,19 en
  3×3) y se quedaba corta en la interacción. Con Welch-James, de 0,03 a 0,05
  con varianzas iguales y de 0,04 a 0,06 con una celda de triple DE (4000
  réplicas por diseño); si esa celda tiene solo 2 unidades, 0,09-0,10,
  frente a 0,12-0,22 de la F clásica. La potencia de la interacción en 2×2 con 3 por celda
  sube de 0,12 a 0,16 (la F clásica, 0,21, supone varianzas iguales).
- Con **todas las celdas de 2 unidades** se usa la F clásica de tipo II:
  ahí Welch-James casi no detecta nada (interacción real el 4 % de las
  veces, frente al 12 % de la clásica). Un aviso lo explica. Con alguna
  celda de 2 entre otras mayores sigue Welch-James, con otro aviso. Con una
  celda de 1 observación, como antes, la F clásica.
- El párrafo de métodos dice la prueba que de verdad se usó en cada
  respuesta (antes decía «HC3» también cuando se había usado la clásica), y
  la tabla lo dice en «Tipo de prueba». Referencias: Johansen (1980) y
  Keselman et al. (2003) en lugar de MacKinnon y White, Long y Ervin, y
  Hayes y Cai.
- La tabla guarda también la F clásica, su p y sus gl (`F_classical`,
  `P_classical`, `Df_res_classical`) y el motivo cuando no se usa
  Welch-James (`Test_reason`).
- Simulaciones: `Developer/Numora/tests/simulation/n2/` (`LEEME.md`).
  Pruebas nuevas en `test-twoway.R`: Welch-James frente a `oneway.test` y a
  la fórmula general de Johansen escrita aparte, el texto de métodos en cada
  rama y la selección por defecto.

### d_av y g de Hedges: la J solo en la estimación (N3)

Puede cambiar un resultado: los dos límites del IC de d_av y de g se
dividen por la J de antes, así que se alejan del cero (con grupos de 3,
entre un 25 y un 75 % para d_av; un 25 % para g), y la estimación de d_av
sale en torno a un 7 % mayor con 3 + 3.

- **Los límites del IC ya no se multiplican por J.** El intervalo es el de
  la t no central (en la t y los gl de Welch para d_av; en la t de varianza
  combinada para g), reescalado, sin más. Con J también en los límites la
  cobertura del IC del 95 % de d_av bajaba a 0,92 (3 + 3, δ = 1), 0,86
  (δ = 2) y 0,84 (δ = 3), 0,92 con 4 + 4 y 0,88 con 6 + 3 y DE 1 y 2; ahora
  0,96-0,97, 0,96 y 0,94. La g de Hedges, igual: de 0,88-0,90 a 0,95.
- **J con los gl del denominador de d_av**, la media de las dos varianzas,
  y no con los de Welch de la t (con 3 + 3 van de 2 a 4). Son los de
  Satterthwaite (1946) de s₁² + s₂² —los que usan Delacre et al. (2021) para
  su g*ₛ—, con los dos momentos estimados sin sesgo (ν = S²/D − 2, con
  S = s₁² + s₂² y D = s₁⁴/(n₁+1) + s₂⁴/(n₂+1); nunca por debajo de
  min(n) − 1 ni de 2). Con las varianzas observadas sin más, ν sale corto y
  J corrige de más (−9 % con 3 + 3). La estimación de d_av salía un 9-10 %
  baja con 3 + 3; ahora, entre −3 y +6 % en todos los escenarios probados
  (varianzas iguales o hasta 9 veces distintas).
- **J exacta** (la forma con la función gamma de Hedges, 1981) en lugar de
  1 − 3/(4 gl − 1): 0,564 frente a 0,571 con 2 gl; con 20 gl difieren en
  menos de 0,0001. La g de Hedges sigue con n₁ + n₂ − 2 gl.
- El IC de d_av sigue excluyendo el cero exactamente cuando lo excluye el de
  la diferencia (un factor positivo no cambiaba eso). La ayuda de los
  tamaños del efecto lo explica; en las referencias de d_av entra
  Satterthwaite (1946).
- Simulaciones: `Developer/Numora/tests/simulation/n3/` (24 000 réplicas por
  escenario). Pruebas: `test-effectsize-j.R`, con valores fijos calculados
  aparte (gamma y la t no central con `uniroot`).

### El IC del tamaño del efecto de cada par, con el ajuste de su comparación (N4)

Puede cambiar un resultado: en las comparaciones por pares, los IC de d_av
(Games-Howell), de la d robusta (Yuen) y de la probabilidad de superioridad
(Mann-Whitney) se ensanchan; frente al control no cambian.

- **Games-Howell: d_av con el valor crítico de Games-Howell.** La t no
  central se invierte al nivel individual 1 − 2·pt(−q, gl), con
  q = qtukey(0,95; k; gl)/√2 y los gl de Welch del par (de 0,972 a 0,995
  con 3 a 6 grupos), así que el IC de d_av es simultáneo al 95 % y excluye el
  cero **exactamente** cuando el par es significativo (y cuando lo excluye
  el IC simultáneo de la diferencia). Antes era el individual del 95 %: con
  4 grupos de 4, B − A daba p = 0,120 y diferencia [−0,59; 4,63], pero
  d_av [0,12; 3,76]; ahora [−0,31; 4,26].
- **Holm (Yuen, Mann-Whitney y frente al control): IC del tamaño del efecto
  al nivel de Bonferroni** 1 − α/m, el mismo que el de su diferencia (frente
  al control d_av ya lo tenía). Holm no tiene un IC simultáneo propio, así
  que un par puede ser significativo por Holm con el 0 dentro del IC (nunca
  al revés en d_av y el desplazamiento de Hodges-Lehmann). La d robusta
  (bootstrap) y la probabilidad de superioridad (Newcombe) no invierten la
  prueba: cerca del límite pueden no coincidir con ella, y los métodos del
  informe lo dicen.
- **La tabla de pares dice el nivel** de cada IC del tamaño del efecto:
  «d_av = 1,76 [−0,31; 4,26] (IC 95 % simultáneo)», «probabilidad de
  superioridad = 0,938 [0,384; 0,997] (IC 99,2 % Bonferroni)». Columnas nuevas
  `ES_CI_type` y `ES_conf` en los pares.
- Simulación (`Developer/Numora/tests/simulation/n4/`, 2400-4800 réplicas
  por escenario): pares con el IC de d_av sin el 0 y p de Games-Howell
  ≥ 0,05, antes/ahora: 916/0 (3 grupos de 3, δ = 1,5), 1742/0 (δ = 2,5),
  2887/0 (4 de 4, δ = 1,5), 4181/0 (5 de 6, δ = 1); ninguno en sentido
  contrario. Cobertura simultánea del IC de d_av: de 0,72-0,90 a
  0,94-0,96 (0,935 con DE 1 y 2). Con Mann-Whitney, 2287 y 950 pares con la
  probabilidad de superioridad sin el 0 y p de Holm ≥ 0,05 pasan a 0; con
  Yuen, 1201 pasan a 499 (bootstrap).
- **La t no central, exacta también con |t| > 30.** Hasta ahora ahí se
  pasaba a una aproximación normal que, con pocos gl, podía dejar el límite
  al otro lado del cero (t = 31 con 2 gl: −6,2 en lugar de 2,64 al nivel de
  Games-Howell con 5 grupos); y `pt()` de R pierde precisión con una no
  centralidad por encima de 37,6 (hasta 0,01). Ahora se integra la
  representación exacta (`pt_nc()`), y la aproximación queda solo de
  reserva.
- Textos: la ayuda de los tamaños del efecto y de los pares, la razón de
  d_av y los métodos del informe ya no dicen que el IC de d_av «excluye el
  cero exactamente cuando lo excluye el de la diferencia» sin más: dicen con
  qué ajuste. Pruebas: `test-es-adjust.R`.

### Varias respuestas con dos grupos: el IC con el mismo ajuste que la p (N5)

Puede cambiar un resultado: con dos grupos y más de una respuesta en la
familia, el IC de la diferencia y el del tamaño del efecto se ensanchan.

- **El IC va al nivel de la p corregida.** Hasta ahora la p se corregía
  dentro de la familia (Holm, Benjamini-Hochberg) pero el IC era el del 95 %
  sin ajustar, la frase de interpretación lo leía y las letras seguían a la
  p: con los datos de demostración, `measurement_1` daba 7,3 [1,4; 13,2],
  p corregida 0,051 (Holm, m = 3), «el IC excluye el cero» y letras «a a».
  Ahora: 7,3 [−0,02; 14,6] (IC 98,3 % Bonferroni). Con Holm y Bonferroni,
  nivel de Bonferroni 1 − α/m; con Benjamini-Hochberg, el ajustado a la FCR
  de Benjamini y Yekutieli (2005), 1 − R·α/m con R respuestas seleccionadas,
  que excluye el 0 exactamente cuando la p corregida es < α. Frente al
  control con dos grupos, el cambio porcentual va al mismo nivel y la tabla
  da la p de la familia.
- **Holm frente a Bonferroni.** Holm no tiene IC propio (Strassburger y
  Bretz, 2008): un IC sin el 0 implica p de Holm < α, pero una respuesta
  puede ser significativa por Holm con el 0 dentro. En ese caso la frase de
  interpretación lo dice; las letras siguen a la p corregida.
- **La tabla y la tarjeta dicen el nivel** («(IC 98,3 % Bonferroni)»,
  «(IC 96,7 % ajustado a la FCR)»), también en el tamaño del efecto; la razón
  de la respuesta, los métodos, la ayuda de multiplicidad, las referencias y
  el registro de trazabilidad (`ci_type`) también. Columnas nuevas `CI_type`,
  `ES_CI_type` y `ES_conf` en la tabla global.
- Con tres grupos o más no cambia: la familia corrige la prueba global y los
  pares llevan la corrección de su método dentro de la respuesta, sin
  ajuste entre respuestas; la ayuda lo explica.
- Un límite de IC que no es cero pero redondea a cero conserva su signo
  («−0,02», antes «−0,0»).
- Simulación (`Developer/Numora/tests/simulation/n5/`, 2400 réplicas por
  escenario, tres respuestas): IC sin el 0 con p corregida ≥ 0,05, antes →
  ahora: 560 de 864 → 0 (3 + 3) y 673 de 2032 → 0 (27 + 27) con Holm; 518
  y 592 → 0 con BH. Significativas por Holm con el 0 dentro: 8 y 72.
  Cobertura simultánea con Holm: de 0,86-0,89 a 0,95-0,97. Pruebas:
  `test-family-ci.R`.

### Filas sin identificador: fuera del análisis, con aviso (N6)

**Puede cambiar el resultado con los mismos datos** (la N y las medias) si
hay columna de identificador y alguna fila la tiene vacía.

- Con una columna de identificador elegida, una fila con el identificador
  vacío contaba como una unidad más, sin aviso: en un control con A1 ×2,
  A2 ×2, A3 y una fila sin ID, N = 4 en lugar de 3. Con celdas combinadas en
  Excel (el ID solo en la primera fila de cada unidad) volvía la
  pseudorreplicación que quitó A1 (2.2.0). Ahora esas filas **se dejan fuera
  del análisis** con un aviso en Variables y en Análisis que dice cuántas y
  cuáles (hasta diez números de fila), y la N es la de las unidades con ID.
  Si ninguna fila tiene ID, el análisis se bloquea.
- **«Rellenar hacia abajo el identificador (celdas combinadas)»**, en la
  tarjeta de la unidad experimental del paso 2, solo cuando hay filas sin ID:
  cada una toma el ID de la fila de encima si es de la misma condición (un
  cambio de condición corta la cadena). Sigue el orden del fichero cargado,
  así que una fila excluida en Depuración sigue pasando su ID a las de
  debajo. Después, la repetición se clasifica como siempre (réplicas
  técnicas…).
- Se anota en el informe (métodos: «N filas sin identificador de unidad se
  excluyeron del análisis» o «recibieron, a petición del usuario, el
  identificador de la fila anterior»), en los avisos de los resultados y en
  la trazabilidad (`experimental_unit.rows_without_id`, `rows_id_filled` y
  `variables.id_fill`). En «filas, unidades» de las réplicas cuentan solo las
  filas con ID.
- El filtro de estabilidad del paso 3 («Últimas observaciones» y
  «diferencias» por unidad, su vista previa y el escenario de sensibilidad)
  usa los mismos ID: rellenados si la casilla está marcada, y sin las filas
  sin ID si no lo está, así que las «últimas filas» de una condición nunca
  son filas que luego no se analizan.
- No afecta a los paquetes de BioTracker (exigen IDs únicos) ni al Excel para
  Numora (siempre trae Unidad). Pruebas: `test-missing-id.R`.

### Welch: el texto dice su coste y la planificación usa su potencia (N7)

**Cambia la tabla de planificación** (diferencias mínimas mayores con pocas
unidades); el análisis, no.

- La explicación de la prueba global decía que Welch «pierde muy poca
  eficiencia» con varianzas iguales. La simulación de validación dice otra
  cosa: con 3 grupos de 3, potencia 0,254 frente a 0,377 de la ANOVA clásica
  (0,749 frente a 0,913 con un efecto mayor; S17 y S18). Ahora da ese coste
  y por qué Welch sigue por defecto (S04: con 8 unidades de DE 3 frente a 24
  de DE 1, la t de Student rechaza una H0 cierta el 19,2 % de las veces;
  Welch, el 3,6 %).
- La diferencia mínima detectable usaba la t no central con los grados de
  libertad esperados, que es la potencia de la t de Student: a esa
  diferencia, Welch llega al 70 % con 3 + 3 (al 62 % con α/3), no al 80 %.
  Ahora usa la **potencia exacta de Welch** (`welch_power_equal()`, una
  integral en una variable, que coincide con la simulación): con 3 + 3 la
  diferencia pasa de 3,07 a 3,51 DE; desde 8 por grupo apenas cambia.
- Con dos grupos, la planificación usa además el α de la **familia de
  respuestas** (Bonferroni, α/m, lo pendiente de N5; también con
  Benjamini-Hochberg, cuyo nivel en el siguiente ensayo nunca baja de α/m).
- Simulación: `Developer/Numora/tests/simulation/n7/`. Pruebas:
  `test-welch-power.R`.

### N8, textos: sensibilidad, % de cambio, métodos, IC descriptivo y filtro

**Puede cambiar el resultado con los mismos datos**: la clasificación de
la sensibilidad (y con ella la confianza), el % de cambio cuando el IC de
Fieller no está acotado y el escenario del filtro de estabilidad «MAD» con
unidad.

- **«Desplazado».** El código solo lo daba si la estimación caía fuera del
  IC principal, y la explicación decía que también cuando cambia la
  conclusión. Ahora el código hace lo que dice el texto: «desplazado» si la
  estimación cae fuera del IC principal, si un intervalo excluye el cero y
  el otro no, o si la p queda al otro lado de α (1,5 [−1; 4] frente a 2
  [0,5; 3,5] ya no es «consistente»). La explicación usa las palabras de
  las etiquetas: «consistente», «desplazado», «INVERTIDO».
- **% de cambio con el IC de Fieller no acotado.** Pasaba en silencio a la
  razón de medias geométricas (escala log), otro estimando: con control
  (2, 10, 30) y tratamiento (20, 25, 30) daba +192 % [−89; +7711] cuando el
  cambio es +79 %. Ahora da «+79 (IC no acotado: la media del control es
  demasiado imprecisa)».
- **Métodos: «Ninguna observación se excluyó por su valor»** salía siempre.
  Ahora solo cuando es cierto; si no, dice cuáles: una regla del paso 3
  sobre la propia respuesta (p. ej., por debajo del LD), exclusiones
  manuales con el motivo «por debajo del LD» o «fuera del intervalo», o el
  filtro de estabilidad como control de calidad con MAD o diferencias; y,
  si se hizo, que el escenario con los datos completos las reincorpora.
- **IC descriptivo.** Se queda en el 95 % aunque cambie α: describe cada
  grupo por separado, como las figuras, y no contrasta nada; los IC de las
  diferencias sí siguen α. Ahora se dice: en la explicación de los
  descriptivos y, con α distinto de 0,05, en los métodos.
- **Filtro de sensibilidad.** `pipeline.R` no leía `filter$unit` y
  funcionaba porque la interfaz mete la unidad al final de `by`; con «MAD»
  eso comparaba los valores de cada unidad y no los de cada condición (la
  vista previa del paso 3, bien). Ahora `filter_as_applied()` lo ejecuta
  como el paso 3: la condición es `by` sin la unidad, y la unidad va aparte.
  Los filtros guardados sin `unit` se ejecutan como antes.
- Pruebas: `test-n8-textos.R`.

### N8, estadística: empates, ε², PS con 3 + 3, Shapiro-Wilk y censurados

**Puede cambiar el resultado con los mismos datos**: el IC de Hodges-Lehmann
con empates, el ε² de rangos, el IC de la probabilidad de superioridad con muy
pocas unidades y la p de Shapiro-Wilk. Detalle y simulaciones (antes y
después) en `Developer/Numora/tests/simulation/n8/`.

- **IC de Hodges-Lehmann con empates.** Antes eran los límites de Bauer sin
  empates, cerrados: [0; 3] con p = 0,017 («incluye el cero»), y una cobertura
  de 0,99–1,00. Ahora el IC invierte la misma prueba con empates que da la p,
  así que excluye el cero exactamente cuando p < α. Su cobertura es de
  0,95–0,97, y el nivel informado es el pedido. Un límite puede quedar
  abierto, y la tabla lo escribe con paréntesis: «(0; 3]». La frase de
  interpretación y los pares lo leen como excluido. Si la prueba rechaza
  todos los desplazamientos, también el cero (muchos empates y formas
  distintas), no se da IC y una nota explica por qué. Sin empates no cambia
  nada.
- **ε² de rangos, ajustado.** H/(N − 1) valía de media 0,25 sin efecto con
  3 grupos de 3, y salía «grande» el 64 % de las veces. Ahora es
  (H − (k − 1))/(N − k), la versión en rangos del R² ajustado, truncada en 0,
  y ya no lleva etiqueta de magnitud.
- **Probabilidad de superioridad con 3 + 3.** El IC de Newcombe cubría 0,5
  solo el 90 % de las veces. Ahora, si la prueba de Mann-Whitney no rechaza,
  el IC se amplía hasta 0,5, con una nota. Con 3 + 3 cubre el 100 %; desde
  6 + 6 casi nunca cambia nada.
- **Shapiro-Wilk y Q-Q sobre los residuos estandarizados por grupo.** Antes
  se usaban los residuos brutos agrupados: con DE 1/3/5 rechazaba el 34 %
  (10 por grupo) y el 63 % (20 por grupo) con datos normales. Ahora rechaza
  alrededor del 5 %. Si algún grupo tiene menos de 10 unidades, la p sale de
  Monte Carlo (1999 simulaciones con los mismos tamaños, semilla fija).
- **Valores censurados (< LD) como empate por debajo.** Hay una opción nueva
  en el paso 2 para analizar por rangos, como empate por debajo de todos los
  valores medidos (Helsel, 2012), los censurados de una columna con un LD
  común. Exige el estimando «Rangos», un valor por unidad y ningún modelo de
  dos factores. Mann-Whitney, Kruskal-Wallis, la probabilidad de
  superioridad y ε² son válidos. Lo que necesita el valor queda en blanco,
  con una nota: el desplazamiento de los grupos con censurados, sus medias y
  DE, y los diagnósticos. Con LD distintos la columna sigue bloqueada y el
  mensaje dice por qué: Kaplan-Meier y ROS quedan fuera. Con un LD común, la
  potencia pasa del 31 % al 55 % (8 por grupo) frente a declararlos
  ausentes, sin inflar el error de tipo I.
- **Gráfico frente al control.** Un % de cambio sin IC acotado ya no deja una
  barra que ggplot quita con un aviso: se marca con «×» y el pie lo explica.
- Pruebas: `test-n8-estadistica.R`.

### La simulación de validación, ampliada y repetida con la 2.4.0 (N9)

No cambia ningún resultado: es la comprobación del motor.

- `Developer/Numora/tests/simulation/validate_engine.R` pasa de 20 a **55
  escenarios** (1000 réplicas cada uno, 16 min con 24 núcleos, semilla fija
  por bloque de réplicas). Se conservan S01-S20 de la 2.0.0 con la misma
  numeración y se añaden: Games-Howell con 4 grupos de tamaños distintos
  (S21-S23); dos factores con Welch-James y la F clásica con celdas de 2
  (S24-S33, con `run_analysis()`); cobertura de d_av, g, AKP y la
  probabilidad de superioridad con dos grupos (S34-S38) y en los pares,
  individual y simultánea (S39-S41); Hodges-Lehmann con empates (S42-S45);
  réplicas técnicas promediadas por unidad (S46-S48); varias respuestas con
  dos grupos (S49-S51); censurados con un LD común (S52-S55). La cabecera
  lee `APP_VERSION` (o `--label=`, o `NUMORA_SIM_LABEL`).
- Resultado (`results/validate_engine_2.4.0_1000reps.txt` y `results/LEEME.md`):
  de 256 resultados con objetivo, 192 dentro de dos errores de Monte Carlo y
  35 conservadores; los 29 restantes, repetidos con 5000 réplicas, son azar
  (5) o limitaciones ya conocidas de los métodos (rangos con DE y tamaños
  distintos, medias recortadas con un grupo pequeño muy variable, PS con
  3 + 3, Welch-James con una celda de DE triple y 3 por celda), salvo una
  nueva: **con un grupo de 3 entre grupos mayores** (n 3/5/8/12), la ANOVA de
  Welch rechaza el 7 % y Games-Howell tiene un error por familia del 8 %,
  también con varianzas iguales. Es la aproximación de Welch, no el código;
  queda en la lista de pendientes para decidir un aviso. Todas las comprobaciones exactas
  (IC y p que coinciden, N = unidades, análisis sin fallos) dan 0
  discrepancias.

## 2.3.0 (28-09-2026)

Lo que quedaba de la revisión del 27-09 sin decisiones pendientes
(lista interna de pendientes, Numora B3–B7 y C). Siguen
abiertos B1 (el control positivo dentro de la familia de comparaciones) y B2
(el contrato de `numora_design()`).

### Lo que puede cambiar un resultado

- **Intervalo de Hodges-Lehmann con 50 unidades o más en algún grupo.** Ya
  no sale de `wilcox.test()`, sino de las diferencias entre pares: el
  desplazamiento es la mediana de las diferencias (como con menos de 50) y
  los límites son dos de ellas, elegidas con la aproximación normal de la
  prueba de Mann-Whitney con corrección de continuidad y por empates. La p
  no cambia. Antes el desplazamiento era un punto cualquiera entre las dos
  diferencias centrales y los límites se buscaban con una tolerancia fija de
  0,0001 en la unidad de los datos: el intervalo cambiaba al pasar de g/L a
  mg/L y, con valores del orden de 0,00001, no servía. Con datos corrientes
  los límites se mueven menos de 0,0001. El párrafo de métodos lo dice.
  - Si la aproximación no alcanza la confianza pedida (2 unidades frente a
    50 al 99 %), el intervalo sale «no estimable», en lugar de [mínimo,
    máximo] de las diferencias con la confianza pedida; la nota da la p más
    pequeña posible con la aproximación (0,018).
  - Con 50 unidades o más y todos los valores iguales: desplazamiento 0,
    intervalo [0, 0] y p = 1 (antes, sin estimación y sin p).

### Datos

- Un CSV cuya cabecera tiene menos nombres que columnas los datos se lee
  bien: los nombres van a las primeras columnas, las que faltan se llaman
  V4, V5… y ninguna se usa como nombres de fila. Antes, con un nombre de
  menos, la primera columna desaparecía y los nombres quedaban corridos
  («botella» traía el tratamiento); con dos o más de menos, o con la primera
  columna repetida, el archivo no se leía, y una fila más larga a partir de
  la sexta se partía en dos. Bajo los controles de lectura una nota lo dice:
  «La cabecera tiene 3 nombres y los datos, 4 columnas: la columna sin
  nombre se llama V4.»
- Las líneas en blanco del principio del archivo se saltan (una línea con
  solo espacios se tomaba como cabecera).

### Resultados e informe

- **Tarjeta del modelo factorial.** Con dos factores, cada variable respuesta
  tiene su tarjeta, con el diseño de la de un factor. Primero, la
  interacción: el contraste de interacción con su IC y una sola p, la
  corregida (con más de tres contrastes, la prueba F de la interacción con su
  p y el η² parcial). Después, los efectos simples del primer factor en cada
  nivel del segundo, con IC de Bonferroni y p de Holm. En «Detalles», las
  pruebas F del modelo y sus avisos. Sale en Resultados siempre que se
  ejecuta el modelo factorial (antes que las tarjetas de un factor, si
  también se ejecutó) y al principio de «Factorial» en los dos informes. No
  calcula nada nuevo.
- **Etiquetas en todas las tablas de resultados**, en pantalla, en los dos
  informes y en los CSV y Excel: cada variable respuesta se llama por su
  etiqueta en el idioma de la página, con su unidad («BMP neto (NmL CH4
  g VS-1)», no «bmp_net (NmL CH4 g VS-1)»), y cada factor por la suya
  («Tratamiento × Factor 2 (bloque)», «Factor 2 (bloque) = 35 °C»). También
  en el párrafo de métodos y en los avisos que enumeran variables. Un CSV
  genérico conserva sus nombres de columna, y el registro JSON, la
  trazabilidad y el bloque de origen también.
- El informe hecho con pandoc titula las figuras y rotula sus ejes con las
  etiquetas, como el otro.
- Las figuras de diagnóstico (Q-Q normal y residuos) tienen el título y los
  ejes en el idioma de la página; antes, siempre en inglés.
- En la tabla «Factorial», los grados de libertad salen como «1; 8» en
  español, donde «1, 8» se leía como el número 1,8.

### Presentación y textos

- **Unidades bien escritas** («NmL CH₄ g VS⁻¹») en los títulos de las
  tarjetas y en las tablas de Resultados, y en las tablas y tarjetas de los
  dos informes, que son páginas HTML. Las figuras (y sus títulos en el
  informe), los CSV, el Excel y la vista previa de Exportar mantienen la
  unidad sin formato («NmL CH4 g VS-1»).
- **Sin enlaces a GitHub**: Numora se reparte copiando su carpeta. La barra
  ya no tiene «GitHub ↗», la portada ya no tiene su botón ni su pie, y el
  README, la guía rápida y `CITATION.cff` dicen a quién avisar de un error
  sin dar una dirección.
- Los README de los ejemplos ya no remiten a `Developer/`, que no se
  entrega con la aplicación.

## 2.2.0 (28-09-2026)

Revisión del 27-09 (lista interna de pendientes, Numora A y B).

### Lo que puede cambiar un resultado

- **Unidad experimental y pseudorreplicación.** La columna de ID nombra la
  unidad experimental: la N es el número de unidades, nunca el de filas.
  - Si el tiempo cambia dentro de cada ID (una serie temporal por botella o
    reactor), el análisis se bloquea sea cual sea la clasificación. Antes, al
    declararla «Réplicas biológicas» o «Unidades independientes», cada fila
    contaba como unidad (6 botellas × 5 tiempos daban N = 30). El mensaje
    explica que hay que construir un valor por unidad (valor final, máximo,
    velocidad, área) en BioTracker o a mano.
  - «Réplicas biológicas» (un ID repetido dentro de una condición) se
    promedian por ID, como las técnicas: la N son los identificadores.
  - «Unidades independientes» ya no se ofrece para un ID anidado; con un ID
    cruzado (la misma etiqueta en varias condiciones) solo vale si cada par
    ID–condición tiene una fila.
- **Segundo factor.** Si hay segundo factor y el modelo de dos vías es
  posible, se ejecuta por defecto el de dos vías. Si se ejecuta el de un
  factor, un aviso dice que junta los niveles del segundo, también en el
  informe.
- **Control de referencia.** Un control positivo (la celulosa de un BMP)
  nunca es la referencia, aunque el paquete de BioTracker lo declare así; si
  falta, la referencia es el único control negativo. En el BMP de ejemplo se
  comparan todos los pares y la celulosa queda en las tablas como validación
  del ensayo.
- **«Últimas observaciones» y «Cambio consecutivo»** (Depuración)
  trabajan dentro de cada unidad experimental (y de su condición), no de la
  condición entera. MAD sigue por condición. Sin identificador, un aviso dice
  que se aplica por condición.
- **Intervalo de Hodges-Lehmann.** Con menos de 50 unidades por grupo se
  calcula el intervalo exacto (Bauer, 1972) con su nivel real, sin depender
  de la versión de R: con 4 y 4 unidades es del 97,1 %, y con 3 y 3 no hay
  intervalo del 95 % («no estimable»). La p con empates es la exacta
  condicional; una nota nueva dice que entonces la confianza es «al menos
  del X %».
- **Resultados que ya no corresponden.** Cambiar las variables o una opción
  del análisis después de ejecutarlo retira los resultados, con un aviso y
  una nota en Análisis, Resultados y Exportar hasta volver a ejecutar.
- **Exclusiones sin aplicar.** Lo cambiado en Depuración sin pulsar
  «Aplicar y continuar» no se aplica solo: el paso 3 no sale como hecho y
  Análisis, Resultados y Exportar lo avisan con las filas que entrarían.

### Datos

- Los CSV guardados por Excel en español se leen sin tocar nada: la
  codificación (UTF-8 con o sin BOM, UTF-16, Windows-1252), el separador y la
  marca decimal («Automático», el valor por defecto) salen del archivo, y
  bajo los controles se dice cómo se leyó.
- Un error de lectura borra los datos anteriores y dice el archivo y el
  motivo.
- Exportar da el CSV «Excel en español» («;» y coma decimal) o «Estándar»
  («,» y punto); por defecto, el del idioma.
- «Usable como factor»: no es el identificador, tiene de 2 a 15 niveles, al
  menos dos con dos filas o más y, si es numérica, valores enteros. La regla
  se explica bajo la tabla de columnas.

### Resultados e informe

- La tarjeta de resultados empieza por el efecto que responde a la pregunta
  (el contraste, cada tratamiento frente al control o los pares) con su IC y
  una sola p, la corregida en su familia. La prueba global, la p sin
  corregir, la de permutación y el análisis robusto van en «Detalles». El
  título es la etiqueta de la variable con su unidad.
- Etiquetas en lugar de nombres de columna en avisos, selector de variable,
  ejes, leyendas, títulos de las figuras, tabla de diseño y roles.
- El párrafo de métodos cita solo los métodos aplicados (sin pares con dos
  grupos; ya no menciona la g de Hedges, que no se usa).
- Arreglos: «<0.001» dentro de la tarjeta rompía el HTML; «ω²» salía como
  «Ω²»; en Exportar no había ninguna figura que guardar hasta abrir la
  pestaña «Gráficos» de Resultados («Esta figura no existe para este
  análisis»).

### Presentación y textos

- **Coma decimal en español** en la pantalla, las tarjetas, las tablas y el
  informe («IC 97,1 %», «F(2; 9,4)», «<0,001»), también en los deslizadores
  de α y del factor MAD. Los archivos descargados llevan el punto, salvo el
  CSV «Excel en español».
- Las tablas (DataTables) hablan el idioma de la página y ordenan bien los
  números con coma.
- Los encabezados ya no se fuerzan a mayúsculas.
- Los motivos de BioTracker salen en palabras, sin códigos internos, y la
  gravedad del control de calidad también.
- Exportar, reordenado: la tabla, el estilo del CSV y los botones arriba; la
  vista previa debajo. Los paneles de Datos y Depuración, sin huecos.
- El informe hecho con pandoc sale al mismo tamaño que el otro.
- Singulares donde toca («1 fila excluida a mano», «1 condición»).
- Unidades bien escritas («CH₄», «VS⁻¹», «m³») en la tabla de variables
  respuesta de un paquete de BioTracker.
- Modo oscuro: botones legibles, líneas de la barra de pasos y barra lateral
  traducida.
- El panel de Análisis empieza por «Pregunta del análisis»; los módulos y
  las opciones avanzadas van plegados, con una línea «Se ejecutará: …».
- Los deslizadores de permutaciones enseñan «4999» y «9999».
- Los mensajes del paso 2 ya no dicen «en el paso 2».
- Tras retirar unos resultados, Resultados y Exportar ya no dicen que
  «todavía no se ha ejecutado ningún análisis».
- El ejemplo BMP y la ayuda de las tarjetas ya no hablan de comparar frente
  a la celulosa.
- Guía rápida rehecha con las capturas nuevas: la pregunta primero, la
  tarjeta, el CSV del Excel en español, las exclusiones sin aplicar y la
  serie temporal bloqueada.

### Del 27-09

- La identidad visual y el estilo de BioTracker (barra, tarjetas, letra,
  logos del mismo tamaño), en azul.
- Los ficheros de `R/` se cargan en un orden fijo.
- «(ninguno)» cambia de idioma en los selectores de Variables.
- En Variables, la unidad experimental se queda marcada y la tarjeta de
  censurados ya no sale vacía.
- Guía rápida (`Guia rapida Numora.html`) e icono de la carpeta desde el
  lanzador.

## 2.1.0 (21-09-2026)

Versión de partida de este registro.
