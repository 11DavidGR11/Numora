<div align="center">
  <img src="www/logo.svg" width="84" alt="">
  <h1>Numora</h1>
  <p><strong>Comparación de grupos en tu ordenador</strong> · <em>Group comparison, on your own computer</em></p>
  <p><a href="manuales/README.en.md">English version</a></p>
</div>

Numora toma una tabla de medidas y compara grupos con un motor adaptativo:
primero el diseño y la unidad experimental, después la pregunta que quieres
responder y solo entonces el modelo. Cada efecto sale con su intervalo de
confianza, la multiplicidad se corrige dentro de cada familia de hipótesis, la
robustez del resultado se comprueba siempre y la aplicación explica por qué
eligió cada método y declara todo lo que hizo. La interfaz está en **español e
inglés** (botones ES | EN de la barra de arriba); al cambiar de idioma no se
pierde nada de lo ya hecho.

Los datos **no salen del ordenador**: se leen del disco, se procesan en memoria
y solo se escribe lo que descargas tú. Sin servicios externos, sin telemetría y
sin CDN. No instala nada sin preguntar.

Para empezar, abre la **guía rápida**, `Guia rapida Numora.html`, en la carpeta
`manuales/`: recorre un análisis paso a paso con capturas. Lo que cambia en
cada versión está en [CHANGELOG.md](manuales/CHANGELOG.md), en la misma
carpeta.

---

## ⚠️ Antes de nada: para qué NO sirve

Es lo primero que se ve al abrirla y el texto más útil de aquí. Numora **no**
sirve para efectos aleatorios generales (un bloque fijo sí; las curvas de
varias unidades, abajo, sí), series temporales largas ni análisis
multivariante.

En cualquiera de esos casos Numora **seguiría dando un p**, y ese número sería
falso sin parecerlo: las pruebas se ejecutarían, las tablas se llenarían y nada
en el fichero delataría que las observaciones no son independientes. Ninguna
regla de validación lo puede detectar, porque la estructura de un experimento
no está en sus columnas. Quien la conoce eres tú.

**Sí** sirve para comparar grupos independientes en una respuesta numérica, con
uno o dos factores categóricos, también con diseños desequilibrados o muestras
pequeñas, también montados en bloques (inóculos, tandas). También estima la pendiente frente a una
dosis numérica y la correlación entre respuestas, y compara las
**mismas unidades antes y después** de un cambio, o en varias condiciones por
turno, cada una consigo misma, también como cociente en escala log
para cambios proporcionales. Y sirve para **describir las etapas de un solo reactor**
con un modelo de la autocorrelación entre muestreos: el resultado vale para
ese reactor, no para otros. Con **tres o más unidades por condición**
seguidas en el tiempo, compara sus **curvas** (nivel y tendencia) con un
modelo mixto; si las curvas se doblan, con el valor de cada unidad.

También analiza **recuentos, éxitos de n ensayos y
categorías** (Poisson, binomial, χ² o Fisher), **curvas no lineales**
(log-logística de 4 parámetros con la EC50, Monod y Gompertz modificado),
**covariables** (ANCOVA y regresión múltiple), **tres factores** y
**valores censurados** con métodos de supervivencia (Kaplan-Meier, Turnbull y
Peto-Peto). En el paso 4 hay **análisis complementarios** opcionales
(Bland-Altman, correlación parcial, Friedman, dos factores por rangos y
factores de Bayes), y la página **Planificar** calcula antes del experimento
cuántas unidades hacen falta. Una covariable y un tercer factor a la vez no
se combinan todavía.

## Instalación

Necesitas **R 4.2 o posterior**, en Windows, macOS y Linux, que se descarga de
[cran.r-project.org](https://cran.r-project.org).

Copia la carpeta `Numora/` entera en tu ordenador (desde una memoria USB, una
carpeta compartida o el ZIP que te pasen) y trabaja siempre desde esa copia.

Numora necesita estos paquetes de R. Para instalarlos tú, abre R (o RStudio) y
ejecuta esta línea una vez:

```r
install.packages(c("shiny", "bslib", "DT", "ggplot2", "car", "multcompView",
                   "readxl", "openxlsx", "jsonlite", "htmltools", "survival"))
```

También puedes saltarte este paso. Numora nunca instala nada sin preguntar: al
abrirla con `Abrir Numora.bat` o con `R/run.R`, si falta un paquete o es
demasiado antiguo, dice cuál y pregunta si descargarlo de CRAN. Solo lo hace si
respondes que sí; si respondes que no, no cambia nada y muestra la línea de
arriba. Numora no busca actualizaciones por su cuenta: conectarse a un
repositorio por internet cada vez que se abre es justo lo que evita.

## Cómo se abre

**En Windows, con doble clic:** abre `Abrir Numora.bat`. Se abre una ventana
con R y Numora aparece en el navegador. Deja esa ventana abierta mientras
trabajas: al cerrarla se cierra Numora. Cada aplicación tiene su ventana, así
que Numora y BioTracker pueden estar abiertas a la vez.

La carpeta lleva el icono de Numora (`www/Numora.ico`, descrito en
`desktop.ini`). Windows solo lo enseña si la carpeta es de solo lectura y
`desktop.ini` es un fichero de sistema, y al copiar o descomprimir la carpeta
se pierden las dos cosas; por eso `Abrir Numora.bat` las vuelve a poner en cada
arranque: el icono aparece tras la primera vez (pulsa F5 en el Explorador si
no). Para un acceso directo en el escritorio: clic derecho en
`Abrir Numora.bat` › Mostrar más opciones › Enviar a › Escritorio, y en
Propiedades › Cambiar icono… del acceso directo elige `www\Numora.ico`.

**En RStudio:** abre `R/run.R` y pulsa *Source*. La consola de RStudio queda
ocupada hasta que se para la aplicación. Para tener BioTracker abierta a la
vez, usa *Source as Background Job* (en el menú junto a *Source*) o el
lanzador de doble clic.

**Desde una terminal**, dentro de esta carpeta:

```bash
Rscript R/run.R
```

De cualquier forma la aplicación se abre en el navegador. Para cerrarla,
cierra la pestaña y para R (o cierra la ventana del lanzador).

## Cómo tienen que ser los datos

Formato largo: **una fila por observación**, una columna por factor
experimental (con el nivel como valor, nunca una columna por nivel) y una
columna por variable respuesta.

| id_muestra | grupo | condicion | tiempo | medida_1 | medida_2 |
|------------|-------|-----------|--------|----------|----------|
| S001       | G1    | 4         | 1      | 51,2     | 22,8     |
| S002       | G1    | 4         | 2      | 53,7     |          |
| S003       | G2    | 10        | 1      | 60,1     | 25,4     |

Vale un número distinto de observaciones por condición, y también las celdas
vacías, siempre que estén vacías de verdad. Se aceptan CSV, TXT y Excel
(`.xlsx`, `.xls`, `.xlsm`).

Un CSV guardado por **Excel en español** (Windows-1252, «;» y coma decimal) se
lee tal cual: la codificación, el separador y la marca decimal (**Automático**,
el valor por defecto) salen del propio fichero, y bajo los controles se dice
cómo se leyó. Si no se puede leer, Numora dice el fichero y el motivo, y no
deja en pantalla los datos anteriores.

Si todavía no tienes un fichero para probar, **Cargar un ejemplo (datos
sintéticos)** abre uno de los ejemplos incluidos (en `ejemplos/`): tres
Excel para Numora exportados por BioTracker y seis CSV genéricos.

**Ficheros grandes.** El límite es de **500 MB** por fichero. Uno mayor se
rechaza antes de enviarlo, con un mensaje que dice su tamaño y qué hacer:
guardar solo las columnas y filas que vas a analizar, o un CSV en lugar de un
Excel. Desde **10 000 filas**, el análisis se hace en otro proceso de R: la
página sigue respondiendo, dice «Analizando en segundo plano» y abre los
Resultados sola al terminar. Si cambias de datos antes de que acabe, ese
resultado se descarta. Con menos filas, todo va como siempre, con su barra de
progreso.

## Datos de BioTracker

### El Excel para Numora

La exportación de BioTracker para Numora es un **Excel para Numora**
(**Exportar/Importar › Del estudio**, con uno o varios experimentos del
estudio; hojas `datos`, `variables`, `notas` y `manifiesto`; en inglés `data`,
`variables`, `notes` y `manifest`) o un CSV con solo los datos. Se abre como
cualquier fichero, en **Fichero de datos**, y Numora lo reconoce por sus
columnas fijas (Muestra, Experimento, Unidad, Tratamiento, Papel…; en inglés
Sample, Experiment, Unit, Treatment, Role…):

- la tarjeta **Origen** dice de qué experimento viene, con qué versión de
  BioTracker se calculó y su huella SHA-256 (de la hoja `manifiesto`); el
  informe y la trazabilidad la citan;
- el paso 2 propone como **unidad experimental** la columna Unidad (si varios
  experimentos repiten los mismos códigos, una columna «Experimento · Unidad»
  que Numora añade), como **factor** el Tratamiento si tiene dos niveles o más
  (si no, con varios experimentos, el Experimento; nunca la Etapa) y como
  **tiempo** el Día. Todo se puede cambiar;
- cada fila es un muestreo: con la Unidad como unidad experimental, los
  muestreos de una misma unidad no cuentan como réplicas y el paso 2 explica
  cómo quedarse con un valor por unidad: en el paso 3, el filtro de
  estabilidad con el uso «Valor de cada unidad», con las **Marcas de
  BioTracker** (las columnas «Estado estacionario» y «Tramo de estado
  estacionario») o con **Tramos estables** (el mismo criterio de BioTracker:
  N muestreos seguidos sin variar más de X, 2 % por defecto, y sin
  tendencia); cada unidad entra con la media de su estado estacionario (el
  último tramo, todos o el n-ésimo; uno por etapa si hay columna Etapa).
  «Últimas observaciones» con 1 deja el último muestreo;
- cada respuesta lleva su etiqueta y su unidad de la hoja `variables` (en el
  CSV, de su cabecera «Etiqueta (unidad)») en tablas, figuras e informe;
- las columnas «· estado» no se ofrecen como respuesta ni como factor: un
  valor censurado (< LD) se marca «< LD» y pasa por la tarjeta de censurados
  del paso 2; uno no válido queda vacío, y los demás estados (extrapolado,
  imputado…) se enseñan como información;
- el aviso de pseudorreplicación y, si lo hay, el sello de errores de
  BioTracker salen en Datos; las filas de los blancos (Papel = Blanco) quedan
  fuera salvo que se marque «Incluir los blancos».

Un control positivo (la celulosa de un BMP, con Papel = Control positivo)
valida el ensayo: nunca se propone como referencia de las comparaciones.

Numora no se limita a BioTracker: los CSV, TXT y Excel de cualquier origen se
analizan igual. Los paquetes `.zip` de las primeras versiones de BioTracker
(`biotracker-numora-v1`) ya no se abren en Numora: vuelve a exportar
el experimento como Excel para Numora.

### De vuelta al estudio de BioTracker

En **Exportar › Para BioTracker**, **Descargar para BioTracker (.zip)** da el
análisis para el estudio del que salió el Excel: el registro del análisis,
el párrafo de métodos en español y en inglés, las tablas y las figuras. En
BioTracker se importa en **Exportar/Importar › Del estudio › Importar un
análisis de Numora**: BioTracker comprueba por su huella que el Excel es uno
de los que exportó el estudio, avisa si los datos de algún experimento han
cambiado desde entonces, lo anota en el cuaderno del estudio y usa el
párrafo en Materiales y métodos del manuscrito. Si los datos no vienen de un
Excel para Numora, el .zip se puede descargar igual, pero BioTracker no podrá
decir de qué exportación salió.

## Limitaciones que conviene tener presentes

La página **Introducción** las explica todas, y vale la pena leerla entera
antes del primer análisis. Las que más cambian cómo leer los resultados:

* Las filas sin valor en la variable que se analiza se descartan. No se imputa
  nada.
* Con grupos muy pequeños ninguna prueba formal de supuestos tiene potencia: el
  análisis se apoya en el diseño, los diagnósticos gráficos y la inferencia
  robusta, y baja la confianza diagnóstica. Por debajo de tres observaciones
  por grupo ninguna prueba es interpretable.
* Fuera de los diseños propios (bloques, pareado, curvas, un solo reactor), no
  se modelan medidas repetidas ni efectos aleatorios. La columna de
  identificador nombra la **unidad experimental**, y la N es siempre el número
  de unidades, nunca el de filas. Si el identificador se repite, hay que
  clasificar la repetición: las réplicas técnicas y las biológicas se promedian
  por unidad, y las medidas repetidas bloquean el análisis. Si el tiempo cambia
  dentro de cada identificador (la misma botella muestreada varias veces), se
  ofrecen las **«Curvas»** (desde 3 unidades por condición); si no, hay que
  construir antes un valor por unidad (valor final, máximo, velocidad, área
  bajo la curva), en BioTracker o a mano. Las filas sin identificador no son unidades: se dejan
  fuera del análisis con un aviso que dice cuántas y cuáles, y el informe lo
  anota. Si vienen de celdas combinadas en Excel (el identificador solo en la
  primera fila de cada unidad), «Rellenar hacia abajo el identificador» les
  da el de la fila de encima de su misma condición, y también queda anotado.
* La autocorrelación entre observaciones consecutivas se diagnostica, pero no
  se corrige.
* Solo se pueden excluir observaciones por un motivo de control de calidad
  documentado, nunca por el valor de la respuesta. Un filtro que depende de la
  respuesta (el criterio MAD) solo puede ser un escenario de sensibilidad. Lo
  cambiado en Depuración solo cuenta al pulsar **Aplicar y continuar**; hasta
  entonces, Análisis, Resultados y Exportar lo avisan.
* La corrección de los p se aplica dentro de cada familia de hipótesis de una
  misma ejecución, no entre ejecuciones ni entre subconjuntos.
* Si cambias las variables o una opción del análisis después de ejecutarlo, los
  resultados se retiran (con un aviso) hasta que lo vuelvas a ejecutar: así
  nunca se exporta un resultado que ya no corresponde a lo elegido.
* **Gompertz con 3 botellas por grupo.** P, Rm y λ se corrigen juntos, y con
  tan pocas botellas eso cuesta mucha potencia: en la simulación, la de P
  bajó de 0,21 a 0,08 y la de Rm de 0,30 a 0,15. Un «sin diferencia
  significativa» dice poco ahí: lee los intervalos.
* **ANCOVA con 3 o 4 unidades por grupo.** La prueba robusta (HC2 y HTZ)
  controla bien el error con varianzas distintas, pero si el grupo más
  variable es así de pequeño su error de tipo I ronda el 6–7 % en lugar del
  5 %. La región de Johnson-Neyman y las comparaciones a valores de la
  covariable siguen con la t clásica, que supone varianzas iguales.
* **El guion de R** rehace los efectos, los intervalos, los p y los ajustes,
  pero no las figuras ni algunos diagnósticos y avisos. La lista exacta está
  en el apartado «límites» de cada sección del guion y en Exportar.

## Los seis pasos

| Paso | Qué hace |
|------|----------|
| 1 · Datos | Lee el fichero y enseña filas, columnas, tipos, celdas vacías y una vista previa. |
| 2 · Variables | Das un papel a cada columna, también el identificador de la unidad experimental, y clasificas la repetición que revele. Solo se ofrecen las columnas compatibles (la regla de «Sirve como factor» se explica bajo la tabla), y cada problema se dice en el momento. |
| 3 · Depuración | *(Opcional)* Decides qué filas entran, siempre con un motivo de control de calidad documentado. El filtro de estabilidad elige el estado estacionario de cada unidad (tramos estables con el criterio de BioTracker, marcas de BioTracker, últimas observaciones, cambio consecutivo o MAD) y puede ser el valor de cada unidad (la media de su estado estacionario), un escenario de sensibilidad o control de calidad. |
| 4 · Análisis | Eliges la pregunta (diferencia de medias, de medias recortadas o desplazamiento basado en rangos), la familia de hipótesis de cada respuesta (primaria, secundaria o exploratoria, explicadas debajo de los selectores) y las opciones. Con un segundo factor, el análisis de dos vías va por defecto si es posible. No se calcula nada hasta pulsar **Analizar**. |
| 5 · Resultados | Una tarjeta por variable, titulada con su etiqueta y su unidad, con la etiqueta «Diferencia significativa» / «Sin diferencia significativa» («Indicio» en una exploratoria) y su explicación al pasar el ratón. Empieza por el efecto que responde a la pregunta (el contraste, cada tratamiento frente al control o los pares) con su IC y una sola p, la corregida en su familia; la prueba global, la p sin corregir, la de permutación y el análisis robusto van en **Detalles**. Después, «¿Por qué se eligió este análisis?», tablas, figuras, diagnósticos, sensibilidad y procedencia. |
| 6 · Exportar | Tablas en CSV (**Excel en español** o **Estándar**; por defecto, la del idioma) y Excel, figuras en PNG, PDF o SVG, un informe HTML autónomo, un párrafo de métodos listo para pegar, un registro del análisis legible por máquina (JSON) y, **Para BioTracker**, un .zip para el estudio del que salió el Excel. |

La fila de círculos de arriba enseña en qué paso estás, cuáles están resueltos
y cuáles no se pueden abrir todavía. Se puede pulsar cualquiera de los
disponibles.

## Qué estadística aplica

El motor sigue un orden fijo, y ninguna prueba de normalidad o de varianzas
elige el método:

```
diseño → unidad experimental → estimando → tamaño y equilibrio → diagnósticos
       → modelo principal → efecto + IC + p → multiplicidad → sensibilidad
       → interpretación
```

El **estimando** (la pregunta que se hace a los datos) decide el modelo:

| Estimando | k = 2 | k > 2 | Por pares |
|-----------|-------|-------|-----------|
| Diferencia de medias (por defecto) | t de Welch · diferencia de medias, d con la DE media (d_av) | ANOVA de Welch · ω² | Games-Howell |
| Diferencia de medias recortadas (20 %) | Yuen · d robusta de AKP | ANOVA heterocedástico de medias recortadas | Yuen + Holm |
| Desplazamiento basado en rangos | Mann-Whitney · desplazamiento de Hodges-Lehmann, probabilidad de superioridad | Kruskal-Wallis · ε² | Mann-Whitney + Hodges-Lehmann, Holm (Dunn con p exacto si Mann-Whitney no puede llegar a α) |

* Las pruebas de rangos comparan distribuciones enteras, no solo su posición.
  Con dispersiones distintas **y** tamaños de grupo distintos su error de tipo
  I se desvía (hacia 0,10 en vez de 0,05 en el estudio de validación), así que
  esa combinación baja la confianza y se propone el estimando de medias
  recortadas.
* El intervalo de Hodges-Lehmann es el exacto (Bauer, 1972) con menos de 50
  unidades por grupo, con su nivel real y el mismo en cualquier versión de R:
  con 4 y 4 unidades es del 97,1 %, y con 3 y 3 no hay intervalo del 95 %. Con
  empates, el nivel es un mínimo («al menos del X %»).
* Cada estimación y cada tamaño del efecto se dan **con su intervalo de
  confianza**. Las etiquetas de magnitud (pequeño, mediano, grande) son
  opcionales y están desactivadas por defecto.
* Shapiro-Wilk y Levene se dan **solo como información**. Los diagnósticos que
  importan (asimetría, observaciones extremas, influencia, cociente de
  varianzas) deciden si se añade un análisis de sensibilidad robusto y
  alimentan la **confianza diagnóstica** (alta, moderada, baja), nunca la
  elección de la prueba.
* La multiplicidad se corrige **dentro de cada familia de hipótesis**: Holm en
  las familias primaria y secundaria, Benjamini-Hochberg en la exploratoria.
  Con dos grupos, el intervalo de la diferencia y el del tamaño del efecto
  llevan el mismo ajuste que la p (Bonferroni con Holm; ajustado a la FCR con
  Benjamini-Hochberg), y la tabla dice su nivel. Con tres grupos o más y
  varias respuestas en una familia con Holm, los pares se corrigen además
  entre las respuestas: con medias, cada respuesta a α/m (Games-Howell, con
  sus intervalos simultáneos a 1 − α/m); con medias recortadas y rangos,
  cada par con su prueba y Holm sobre todos los pares de la familia, con
  intervalos de Bonferroni.
* **Pares por rangos con grupos pequeños: prueba de Dunn.** Con tres grupos
  o más y pocas unidades (tres grupos de 3, cuatro de 4, cinco de 5), ningún
  par de Mann-Whitney con Holm puede salir significativo. En esos casos, y
  solo en ellos, los pares usan la prueba de Dunn (1964) sobre los rangos de
  todas las unidades, con su **p exacto de permutación**, y Holm. La regla
  depende solo de los tamaños: se usa Dunn cuando m × el menor p posible de
  Mann-Whitney no es menor que α. La tabla lo dice («Dunn (Holm)»). Con tres
  grupos de 2 tampoco Dunn puede llegar a α, y una nota lo dice.
* Toda comparación lleva un **análisis de sensibilidad**: el estimando robusto
  alternativo (salvo con 4 unidades o menos en el grupo más pequeño, donde la
  media recortada al 20 % no recorta nada y lo dice), sin las observaciones
  extremas, con todos los datos (si hubo exclusiones de control de calidad) y
  con el filtro de estabilidad. Cada escenario se clasifica como coherente,
  desplazado o invertido.
* Un **análisis de sensibilidad por permutación**, opcional, usa un estadístico
  estudentizado (Welch, Welch recortado o Kruskal-Wallis) y nunca sustituye al
  modelo principal. Con grupos pequeños es exacto (todas las asignaciones:
  1680 con tres grupos de tres) y dice el p más pequeño que puede alcanzar.
* **Frente al control.** Un nivel de referencia (uno llamado como un control
  o el primero; nunca un control positivo) hace que todo contraste se lea tratamiento − control. En lugar de
  todos los pares, cada tratamiento se puede comparar solo con él. Con medias
  y dos tratamientos o más, las k − 1 comparaciones usan el **máximo de las
  |t| de Welch** (tipo Dunnett; Dunnett, 1955; Hasler y Hothorn, 2008): cada
  tratamiento con su t de Welch, y el p ajustado y el intervalo salen de la
  distribución del menor p de Welch de la familia, que se calcula con 20 000
  réplicas de un bootstrap paramétrico y la semilla del análisis («Welch
  (Dunnett)» en la tabla). Así el intervalo excluye el cero exactamente
  cuando el p ajustado es significativo, y los intervalos son más estrechos
  que los de Bonferroni. Con un solo tratamiento es la t de Welch. Además, el
  **cambio porcentual** con su intervalo de Fieller («+18 % [IC 95 %: 6 %,
  31 %]») al mismo nivel y, si se pide, una **prueba de equivalencia** (TOST
  sobre el cociente, con Holm; margen ±10 % de la media del control por
  defecto). Se enseña la diferencia mínima detectable en el próximo ensayo
  con la DE observada.
* **Grupos muy pequeños** (n ≤ 4): se dice, no se esconde. La media recortada
  al 20 % no recorta nada y se marca como no aplicable, un intervalo de
  Hodges-Lehmann que no existe es «no estimable con este n», las figuras
  enseñan siempre las unidades (cajas solo desde cinco por grupo) y los
  resultados empiezan recordando que la información principal es el
  intervalo, no el p.
* Con dos factores: `y ~ A*B` con pruebas de Welch-James (Johansen, 1980),
  que admiten una varianza distinta en cada celda como el Welch de un factor
  (si no se puede, por ejemplo con una celda de una sola unidad, la F
  clásica de tipo III, y se dice), medias de celda con IC (sin ajustar por el
  número de celdas), efectos simples y contrastes de interacción; la η²
  parcial es descriptiva. Las hipótesis son siempre de tipo III: con celdas
  desiguales, cada efecto principal compara las medias de celda sin
  ponderar. Con varias respuestas, la nota «la interacción es significativa»
  mira el p ya corregido entre respuestas. Si con un segundo factor se
  ejecuta el análisis de un factor, un aviso dice que junta sus niveles.

En los resultados y en el informe, **«¿Por qué se eligió este análisis?»**
explica cada decisión con frases llanas, por ejemplo:

> Se eligió la prueba t de Welch para dos muestras porque la respuesta es
> continua, las observaciones se clasificaron como independientes, el
> estimando es la diferencia de medias y el método no exige varianzas iguales.

Por encima de 5000 observaciones no se calcula Shapiro-Wilk; nada más cambia,
porque ninguna prueba de supuestos decide el método.

### Un solo reactor

Un reactor muestreado en varias etapas es una sola unidad: sus muestreos no
son réplicas y muestreos seguidos se parecen entre sí. Con **«Un solo reactor:
describir sus etapas»** (paso 2):

- **El modelo:** mínimos cuadrados generalizados (`nlme::gls`) con la etapa
  como factor, autocorrelación de tiempo continuo (CAR1) y una varianza por
  etapa.
- **La autocorrelación usada:** con pocos muestreos la estimada sale baja y
  daría p demasiado pequeños. Los intervalos y los p se calculan con la más
  alta compatible con los datos: el límite superior de su intervalo de
  verosimilitud perfilada al 75 %.
- **Las salvaguardas:**
  - una etapa con menos de 3 muestreos no entra en los contrastes; esos
    contrastes dicen hasta qué correlación entre muestreos seguidos serían
    significativos (p < 0,05, sin corregir);
  - con una correlación entre muestreos seguidos de más de 0,95 no hay p;
  - se mide la tendencia dentro de cada etapa.
- **La simulación de validación:** dos y tres etapas, de 6 a 20 muestreos por
  etapa y una correlación entre muestreos seguidos de 0 a 0,8. El error de
  tipo I no pasó de 0,047 (un t sobre los muestreos llegó a 0,56) y la
  cobertura no bajó de 0,94. Con una correlación de 0,85 a 0,95 se comprobó
  aparte: 0,032–0,062, compatible con 0,05. Un perfil del 90 % daba lo mismo
  y quitaba casi la mitad de la potencia, así que se queda el 75 % (la tabla
  del modelo lo dice). Detalle en
  `Developer/Numora/tests/simulation/fase_a/LEEME.md` y `nb10/LEEME.md`.
- **Con 3 a 5 muestreos por etapa** (04-11-2026, `fase_a/fase_a_pocos.R`,
  también con muestreos cada uno o dos días; validado con 1000 series en
  `fase_a_pocos_app.R`): con dos etapas, el peor error de tipo I fue 0,036
  con 3, 0,041 con 4 y 0,065 con 5 (0,063 con 6), y la cobertura no bajó de
  0,95 con 3. Con 3, la potencia es mínima (una
  diferencia de 1 DE sale significativa como mucho un 2 % de las veces). Por
  eso el mínimo es 3.
- **Límite conocido:** con tres etapas, muestreos cada uno o dos días y una
  correlación alta (0,8), el error del conjunto de comparaciones llegó a
  0,06–0,08, también con 6 y 8 muestreos; cada contraste por separado, no
  más de 0,043.
- **Lo que dice el resultado:** cada tarjeta lleva la etiqueta **«Solo
  describe este reactor»**. Dice cuánto cambió ese reactor de una etapa a
  otra, no si otro respondería igual. La etapa va unida a su periodo de
  tiempo, así que una diferencia puede deberse también a una deriva.

### Ensayos por bloques

Un BMP repetido con tres inóculos, o botellas montadas en dos tandas: cada
tanda mueve todas sus unidades a la vez. Con **Bloque** (paso 2):

- **El modelo:** aditivo tratamiento + bloque, con errores estándar robustos
  HC2 y, en cada contraste, los grados de libertad de Bell-McCaffrey (Bell y
  McCaffrey, 2002; Imbens y Kolesár, 2016; salen con decimales). Es el
  equivalente de Welch: no supone que todos los tratamientos y bloques varíen
  igual, y con una sola unidad por celda no es tan conservador como HC3.
- **Las comparaciones:** todos los pares o frente al control, con Holm o BH en
  su familia y los intervalos al nivel correspondiente.
- **Los avisos:** con réplicas en cada celda, una prueba F dice si el efecto
  cambia de un bloque a otro. Numora avisa también de los bloques
  incompletos y de los que tienen un solo tratamiento, y se niega si bloque y
  tratamiento van juntos.
- **La simulación de validación:** de 2 a 4 bloques, de 1 a 3 unidades por
  celda, efectos de bloque de 0 a 3 DE y un tratamiento o un bloque tres
  veces más variable. El error por familia no pasó de 0,056 (0,050 con una
  unidad por celda).
  - el modelo aditivo clásico llegó a 0,078;
  - un GLS con una varianza por tratamiento, a 0,15.

  Detalle en `Developer/Numora/tests/simulation/fase_b/LEEME.md` y
  `na8/LEEME.md`.

### Dosis–respuesta y correlación

**Dosis.** Si los niveles del factor son números (0, 1, 2, 4 g/L), la casilla
**«El factor es una dosis numérica»** del paso 2 cambia la pregunta: cuánto
cambia la respuesta por cada unidad de dosis.

- **La pendiente:** la de las medias por dosis, con la varianza propia de cada
  dosis y los gl de Satterthwaite, como Welch.
- **¿Basta una recta?** Con cuatro dosis o más, una prueba de Welch-James
  comprueba si las medias se apartan de ella.
- **La simulación de validación:** 4 y 5 dosis, de 2 a 5 unidades por dosis.
  - El error de tipo I de la pendiente fue de 0,03 a 0,05, y de 0,06 a 0,08
    con la DE multiplicada por cinco a lo largo de las dosis. La recta
    clásica llegó a 0,18 en ese caso, y Numora avisa cuando se da.
  - La falta de ajuste no pasó de 0,054.

**Correlación.** El módulo «Correlación entre respuestas» del paso 4 mide si
dos respuestas van juntas, con una fila por unidad.

- **Spearman** con su intervalo (z de Fisher con la varianza de Fieller,
  Hartley y Pearson, 1957) y Holm entre los pares.
- **Pearson** al lado. En la simulación, el intervalo de Spearman cubrió el
  95 % desde 8 unidades con datos normales o lognormales; el de Pearson solo
  el 84 % con datos asimétricos.

Detalle en `Developer/Numora/tests/simulation/fase_c/LEEME.md`.

### Antes y después con rangos

Con el estimando de rangos, las mismas unidades en dos condiciones se
comparan con la prueba de Wilcoxon de rangos con signo. Por debajo de 50
pares, también **con empates o diferencias nulas**, el p es el **exacto**,
condicionado a los rangos medios, y el intervalo de Hodges-Lehmann sale de
invertir esa misma prueba. Como la distribución es discreta, la tabla da el
nivel real del intervalo, igual o mayor que el pedido. Sin empates ni ceros
es el exacto de siempre. Con empates, el intervalo cubre lo que dice
(0,98–1,00 al 95 % en la simulación, antes desde 0,935), a cambio de algo de
potencia con muy pocos pares (`na12/LEEME.md`).

### Covariables y tres factores

- **ANCOVA.** Cada término (el grupo, la covariable, las interacciones) se
  contrasta sobre las hipótesis de **tipo III** con errores **HC2** y la T²
  de Hotelling aproximada de Pustejovsky y Tipton (2018), la **prueba HTZ**,
  que no supone varianzas iguales en los grupos. La tabla dice qué prueba se
  usó y conserva la F clásica de tipo III para la η² parcial. Las medias
  ajustadas, las pendientes y las comparaciones entre grupos (las de
  emmeans) usan **HC2** con los grados de libertad de Bell-McCaffrey de cada
  contraste. Que las pendientes sean paralelas se prueba con un bootstrap
  salvaje (1999 réplicas, semilla fija: el p se repite). Si el ajuste robusto
  no es posible (una unidad con palanca 1), se usan la F y la t clásicas de
  tipo III, con un aviso.
  - **Grupos desiguales y varianzas distintas.** En la simulación, con
    grupos de 3, 6 y 12 y el de 3 tres veces más variable, la F clásica
    rechazaba una nula verdadera el 23 % de las veces; la prueba HTZ, el
    6 %. En todos los escenarios quedó entre 0,039 y 0,071, y los pares,
    como mucho en 0,064 (`ancova-hetero/LEEME.md`).
  - **Lo que no cambia:** la región de Johnson-Neyman y las comparaciones a
    valores de la covariable siguen con la t clásica.
- **Regresión múltiple:** F de tipo II de cada término (car::Anova), sus
  coeficientes con su intervalo y el VIF.
- **Tres factores:** Welch-James; si no se puede, la F clásica de tipo III.
- **Dos factores por rangos (ATS):** los efectos relativos son los sin
  ponderar (Brunner et al., 2017), así que no dependen del tamaño de las
  celdas (`na15/LEEME.md`).

### Curvas no lineales y valores censurados

- **Gompertz modificado (P, Rm, λ).** Las comparaciones de los tres
  parámetros de una respuesta forman **una sola familia**: Holm (o BH en la
  exploratoria) sobre P, Rm y λ de todos los pares, con los intervalos a ese
  nivel. Antes de corregirlas juntas, sin ninguna diferencia real alguno de
  los tres salía significativo en el 10–16 % de los ensayos; ahora, en el
  2–5 %. El precio es potencia: con 3 botellas por grupo es mucho (ver
  [Limitaciones](#limitaciones-que-conviene-tener-presentes)). Una botella
  que no produce cuenta como P = 0 (`gompertz/LEEME.md`).
- **Valores censurados (Peto-Peto).** Si el grupo más pequeño tiene menos de
  15 unidades, el p de la prueba de Peto-Peto, y el de cada par, es de
  **permutación** de las etiquetas: exacto con dos grupos y hasta 200 000
  repartos, y si no, Monte Carlo con 9999 permutaciones y la semilla del
  análisis. Con más unidades, la χ² asintótica. La columna «Cálculo del p»
  dice cuál se usó (`peto/LEEME.md`).

## Reproducibilidad

El informe termina con una tabla de **procedencia** (versiones de la
aplicación y de los paquetes, huella MD5 del fichero de datos, semilla,
generador de números aleatorios y opciones), y el paso 6 exporta el análisis
entero como un registro JSON. La versión («Numora x.y.z») identifica un
comportamiento: lo que cambia en cada una está en [CHANGELOG.md](manuales/CHANGELOG.md).

El registro JSON guarda **los resultados de todos los diseños** (un factor,
dos y tres factores, reactor, pareado, curvas, dosis, correlación, bloques,
categóricas, curvas no lineales, ANCOVA, regresión, censurados y cada
análisis complementario), solo como números y códigos, iguales en los dos
idiomas. Se puede **volver a abrir** en el paso 1: Numora restaura los
datos, las variables, las exclusiones y las opciones, y recalcula los mismos
resultados.

Exportar da además un **guion de R** comentado y los datos analizados en
CSV, que rehacen el análisis sin Numora, solo con R, car y nlme, **en todos
los diseños**. Cada diseño tiene una prueba automática que corre el guion
en otro proceso de R y compara sus números con los de la aplicación. El
guion rehace los efectos, los intervalos, los p y los ajustes; no rehace
las figuras, el análisis de sensibilidad, la autocorrelación ni algunos
diagnósticos y avisos (por ejemplo, la región de Johnson-Neyman). La lista
exacta de cada análisis está en el apartado «límites» de su sección del
guion y en la ficha de Exportar. Los análisis se comprueban también frente a paquetes independientes
(WRS2, emmeans, effectsize, survival, BayesFactor…) y frente a ejemplos
publicados, solo en las pruebas.

El motor estadístico se ha comprobado con una batería de pruebas automáticas y
con un estudio de simulación del error de tipo I, la potencia, la cobertura y
el sesgo en 55 escenarios (1000 réplicas cada uno), con las
mismas funciones que ejecuta la app.

Con dos grupos, el estimando de medias (Welch) mantuvo su error de tipo I
entre 0,034 y 0,065 y su cobertura entre 0,935 y 0,966 (0,055 y 0,945 al
repetir con 5000 réplicas el escenario más difícil, un grupo pequeño de DE
triple, donde la t de Student rechazó una nula verdadera el 21 % de las
veces). Las medias recortadas se desviaron hasta 0,07-0,09 con un grupo
pequeño muy variable. Los rangos, hacia 0,10-0,12 con dispersiones y tamaños
distintos, por eso esa combinación se señala, y con tres unidades por grupo
fueron conservadores. Con un grupo de 3 entre grupos mayores (3, 5, 8 y 12),
la prueba de Welch y Games-Howell rechazaron de más: 0,07 y 0,08.

Cinco de los escenarios son el ensayo habitual de tres grupos de tres
unidades, uno de ellos el control. Ahí, las comparaciones con el control
mantuvieron su error por familia entre 0,031 y 0,041, la cobertura simultánea
de las diferencias y de los cambios porcentuales quedó entre 0,959 y 0,975, la
prueba de equivalencia declaró equivalente un cambio real en el margen de
±10 % o más allá en el 2,9 % de las réplicas como mucho, y la prueba exacta de
permutación rechazó una nula verdadera entre el 4,2 % y el 7,0 % de las
veces. También recuerda lo poco que ven tres unidades: con tratamientos a una y
dos DE por encima del control, solo en el 26 % de las réplicas se detectó al
menos una diferencia.

Con dos factores, Welch-James mantuvo el error de tipo I entre 0,025 y 0,06
(0,065 con una celda de DE triple y 3 unidades por celda, frente a 0,09 de la
F clásica). Los IC de d_av, de la g de Hedges, de la d robusta y de la
probabilidad de superioridad cubrieron entre 0,94 y 0,97 (0,93 la última con
3 + 3), y el de d_av excluyó el cero exactamente cuando la prueba era
significativa, también en los pares de Games-Howell. Hodges-Lehmann con
empates, las réplicas técnicas promediadas por unidad, varias respuestas con
dos grupos y los valores censurados con un límite común mantuvieron su nivel.
El detalle está en `Developer/Numora/tests/simulation/results/LEEME.md`.

## Privacidad

Los datos no salen de este ordenador.

* El fichero se lee del disco y se procesa en memoria.
* No se sube, guarda en caché, registra ni envía nada a ningún sitio.
* No hay servicios externos, telemetría, analítica ni CDN: el informe HTML es
  autónomo y se abre sin conexión.
* La aplicación no instala nada sin preguntar: un paquete que falta solo se
  descarga si respondes que sí al abrirla.
* Los únicos datos que trae son sintéticos (los ejemplos de «Cargar un
  ejemplo»), y nunca se cargan solos.

## Qué hay en esta carpeta

```
Abrir Numora.bat          abrirla con doble clic (Windows)
README.md                 este documento
LICENSE                   la licencia
desktop.ini               el icono de la carpeta en Windows (lo pone el lanzador)
manuales/                 lo que se lee:
  Guia rapida Numora.html   la guía rápida, con capturas
  README.en.md              este documento en inglés
  CHANGELOG.md              lo que cambia en cada versión
R/                        todo el código: el motor estadístico y la interfaz
R/run.R                   abrirla desde aquí
R/app.R                   el punto de entrada de la aplicación
R/pipeline.R              el análisis entero en una función, la misma en la app y en las pruebas
R/DESCRIPTION             la versión de R y los paquetes que necesita
R/CITATION.cff            cómo citarla
R/versiones_paquetes.tsv  las versiones exactas de R y de los paquetes con las que se comprobó
ejemplos/                 los ejemplos de «Cargar un ejemplo» (datos sintéticos)
www/                      el emblema y el icono
```

Dos reglas mantienen el código legible, por si quieres cambiarlo:

1. **El núcleo estadístico nunca produce una frase terminada.** Devuelve
   números y claves neutras (nombres de pruebas, claves de notas, claves de
   validación) que traduce la capa de tablas. Por eso la interfaz bilingüe no
   duplica ni una línea de lógica, y cada función estadística se puede probar
   desde una consola de R.
2. **Ningún módulo toca a otro.** Todos leen y escriben en un único
   `reactiveValues` compartido, y un módulo *pide* navegar en lugar de navegar
   por su cuenta.

## Cómo citarla

Los datos para citarla (autor, título, versión y licencia) están en
`R/CITATION.cff`, dentro de esta carpeta. Indica también la versión, la
semilla y el criterio de depuración que usaste: la aplicación los escribe en
el párrafo de métodos que exporta en el paso 6, y el registro JSON los guarda
todos.

## Fallos y sugerencias

Cuéntaselo a su autor, David Garrido Rodríguez. Si es un fallo, incluye lo que
dice la pestaña **Avisos del análisis** y, si puedes, reprodúcelo con uno de los
**ejemplos** y no con tus datos: son sintéticos, así que no compartes nada.

## Licencia

**GPL-3.0-or-later**: ver [LICENSE](LICENSE).

Es la licencia coherente con las dependencias: `shiny`, `car` y `DT` son GPL, y
una aplicación que las carga al ejecutarse se considera normalmente una obra
derivada. Puedes usarla, copiarla y modificarla libremente, también con fines
comerciales; si redistribuyes una versión modificada, debes publicar su código
con la misma licencia.
