# Plan de ampliación de Numora

> **Renumeración (01-10-2026):** nada estaba publicado y Numora pasa a
> **1.0.0** con todo lo de las fases A–D (entrega 1 y escala log). Los
> números 2.7.0–3.1.0 de este plan son la numeración interna previa; lo
> siguiente (modelo mixto) sería la 1.1.0.

01-10-2026. Numora 2.6.0 compara bien grupos de unidades independientes:
BMP con varias botellas por sustrato, ensayos en botellas con dosis o
condiciones, uno o dos factores, frente al control. Para el trabajo con
reactores le faltan cuatro situaciones frecuentes. Este plan las añade de una
en una, en el orden en que más ayudan, sin romper lo que hace fiable a Numora:
**no dar nunca un p que parezca válido sin serlo**.

| Fase | Qué añade | Caso típico | Tamaño | Versión |
|---|---|---|---|---|
| A | Etapas de un solo reactor | Reactor en continuo con cambios de carga, salinidad o HRT | Grande | 2.7.0 |
| B | Factor de bloque | BMP repetido con tres inóculos, o botellas en dos tandas | Mediano | 2.8.0 |
| C | Dosis–respuesta y correlación | 0, 1, 2 y 4 g/L de metanol; AGV frente a CH₄ | Mediano | 2.9.0 |
| D | Medidas repetidas y pareadas | Reactores en paralelo muestreados los mismos días; antes y después | Grande | 3.0.0 |

**Fuera de este plan: todo lo de MOSAIC.** Las ómicas y las comunidades
microbianas (diversidad, ordenación, PERMANOVA, abundancia diferencial) tienen
sus propios análisis en MOSAIC, y Numora no los duplica ni los toca. Numora
sigue con respuestas numéricas de proceso (gases, rendimientos, parámetros) y
el puente con MOSAIC sigue siendo BioTracker, por muestra.

---

## Reglas comunes a las cuatro fases

1. **Sin paquetes nuevos.** `nlme`, `mgcv` y `MASS` vienen con cualquier
   instalación de R (son paquetes «recommended»). Numora sigue sin instalar
   nada.
2. **El diseño se declara, no se adivina.** Cada fase añade una forma de
   decir en «2 · Variables» qué estructura tiene el experimento. Si los datos
   la contradicen (por ejemplo, un «bloque» que solo tiene un tratamiento), el
   análisis se bloquea y se dice por qué, como hoy con la unidad experimental.
3. **El mismo recorrido de siempre.** Efecto con su IC primero, una sola p
   corregida en su familia, sensibilidad, «¿Por qué se eligió este análisis?»,
   informe, métodos y registro JSON.
4. **Validado por simulación antes de entrar.** Cada método se añade a
   `tests/simulation/validate_engine.R` con escenarios de error de tipo I y
   cobertura. Lo que no aguante en la simulación no entra, o entra solo con
   el tamaño mínimo en que sí aguanta.
5. **Cada fase deja:**
   - motor en un `stats_*.R` propio;
   - detección y bloqueo en `stats_design.R`;
   - interfaz en `mod_variables.R` y `mod_analysis.R`;
   - frases en `explain.R`;
   - textos en español e inglés;
   - pruebas `testthat`;
   - un ejemplo en `ejemplos/`;
   - una sección y una captura en la guía;
   - CHANGELOG y la lista «Para qué NO sirve» del README al día.

---

## Fase A · Etapas de un solo reactor (2.7.0)

**Hecha el 01-10-2026 (Numora 2.7.0).** Tus respuestas: p con la etiqueta; el
número de muestreos y de repeticiones varía; el orden A → B → C → D vale. De
las alternativas, la simulación eligió el GLS con la autocorrelación fijada
en el límite superior de su intervalo de verosimilitud perfilada al 75 %. El
error de tipo I quedó en ≤ 0,047 desde 6 muestreos por etapa. Detalle en
`tests/simulation/fase_a/LEEME.md` y en el CHANGELOG de Numora.

**El problema.** Un reactor en continuo, tres etapas, 8 muestreos en estado
estacionario en cada una. Hoy Numora bloquea el análisis, con razón: las 24
filas son un solo reactor. Pero te deja sin nada, y en un artículo hay que
decir algo de si la etapa 2 rindió más que la 1. Lo habitual en el área es un
t sobre los muestreos, que trata muestreos seguidos como si fueran
independientes. Si los muestreos seguidos se parecen entre sí (autocorrelación
ρ = 0,6), ese t da «significativo» varias veces más de lo que debería.

**Qué se puede decir y qué no.** Con un solo reactor no se puede
generalizar: no hay réplicas del tratamiento. Sí se puede describir bien ese
reactor: cuánto cambió de una etapa a otra, con un intervalo que tenga en
cuenta que los muestreos seguidos no son independientes. La etapa va además
confundida con el tiempo (aclimatación, envejecimiento del inóculo, deriva),
y eso se dice siempre.

**Cuándo se ofrece.** En «2 · Variables», cuando hay una sola unidad (o
ningún identificador) con una columna de tiempo y un factor de etapa. Es el
caso de `continuous_reactor.csv` y del Excel para Numora de un reactor de
BioTracker. Aparece una opción nueva: **«Un solo reactor: describir sus
etapas»**. Con varias unidades, cada una se puede analizar por separado.

**Método.**
- **Modelo:** GLS (`nlme::gls`) con `y ~ etapa`.
  - Autocorrelación de tiempo continuo, `corCAR1(form = ~ tiempo)`: admite
    muestreos con separaciones distintas.
  - Una varianza por etapa, `varIdent(~ 1 | etapa)`: el equivalente de
    Welch.
- **Contrastes:** cada etapa frente a la anterior o frente a la primera, a
  elegir, con su IC. La p se corrige con Holm entre los contrastes.
- **Lo que se informa:**
  - ρ estimada;
  - el **n efectivo** de cada etapa, n·(1 − ρ)/(1 + ρ): «8 muestreos valen
    como unos 2 independientes»;
  - la tendencia dentro de cada etapa, con el mismo criterio de deriva que
    BioTracker (2 %/d).
- **Sensibilidad:**
  - el mismo contraste suponiendo independencia, para que se vea cuánto se
    estrecharía el IC;
  - solo los muestreos EE frente a todos;
  - sin la primera semana de cada etapa (aclimatación).
- **Alternativas a comparar en la simulación antes de elegir:**
  - bootstrap por bloques;
  - errores estándar de Newey-West, calculados a mano porque `sandwich` no
    está.

  Gana la que mantenga el error de tipo I con menos muestreos.

**Salvaguardas.**
- **Datos de los extremos:** con menos de N muestreos por etapa (N lo fija la
  simulación; previsiblemente 6–8), o con una ρ estimada en el límite (≈ 1),
  no se da p. Solo media ± DE, n y el motivo.
- **Etiqueta propia:** la tarjeta dice **«Solo describe este reactor»** en vez
  de «Diferencia significativa», y la frase de métodos lo repite.
- **Etapa y tiempo:** un aviso fijo dice que la etapa va confundida con el
  tiempo y que para generalizar hacen falta reactores replicados.

**Simulación.**
- **Escenarios:**
  - ρ ∈ {0; 0,3; 0,6; 0,8};
  - 5, 8, 12 y 20 muestreos por etapa;
  - separaciones regulares e irregulares;
  - 2 y 3 etapas, varianzas iguales y distintas;
  - con una deriva lenta sin efecto de la etapa.
- **Objetivos:** error de tipo I ≤ 0,07 y cobertura ≥ 0,93 a partir del N
  mínimo. Se documenta también cuánto falla el t ingenuo (se espera entre
  0,2 y 0,4 con ρ = 0,6).

**Entregables.**
- `stats_reactor.R` y la clasificación nueva en `stats_design.R`.
- `continuous_reactor.csv` deja de ser el ejemplo de «bloqueado» y pasa a
  ser el de esta fase.
- `test-un-reactor.R`.
- Sección «Un solo reactor» en la guía.

---

## Fase B · Factor de bloque (2.8.0)

**Hecha el 01-10-2026 (Numora 2.8.0).** La simulación eligió el modelo
aditivo con errores robustos HC3, y el bloque es fijo. El bloque aleatorio no
mejoró al aditivo y con un tratamiento más variable se pasó del 5 %, como el
aditivo clásico. Detalle en `tests/simulation/fase_b/LEEME.md`.

**El problema.** Un BMP repetido tres veces con inóculos distintos, o un
ensayo en botellas montado en dos tandas. El inóculo o la tanda mueven todos
los valores a la vez. Si se ignora, ese ruido se suma al error y esconde
diferencias. Si se toma como un segundo factor, se pregunta algo que no
interesa.

**Método.**
- **Papel nuevo en Variables:** «Bloque» (inóculo, tanda, día).
- **Bloque fijo:** modelo aditivo `y ~ tratamiento + bloque` con 2 a 4
  bloques, que es lo habitual.
- **Bloque aleatorio:** `nlme::lme`, solo con 5 o más bloques. Con menos, la
  varianza entre bloques no se puede estimar.
- **Contrastes de tratamientos** ajustados por bloque: todos los pares o
  frente al control, con Holm, y el cambio porcentual cuando haya control.
- **¿Cambia el efecto según el bloque?** Con réplicas dentro de cada
  combinación se contrasta la interacción tratamiento × bloque y se informa
  aparte.
- **Sensibilidad:** el análisis sin bloque (para que se vea cuánto gana la
  precisión) y el de cada bloque por separado.

**Salvaguardas.**
- **Bloques incompletos:** si un tratamiento falta en algún bloque, se
  avisa.
- **Bloques que no sirven:** si un bloque tiene un solo tratamiento, no
  aporta nada y se dice.
- **Bloque o unidad:** un bloque no es la unidad experimental. Si el usuario
  elige como bloque la columna de la botella, se bloquea con la explicación.

**Simulación.**
- **Escenarios:**
  - 2 a 4 bloques;
  - 3 tratamientos;
  - 1 a 3 unidades por celda;
  - efecto de bloque nulo, moderado y grande;
  - varianzas distintas entre bloques.
- **Objetivos:** error por familia ≤ 0,05 y cobertura ≥ 0,95.

**Ejemplo.** `bmp_tres_inoculos.csv`, generado en `make_fixtures.R`.

---

## Fase C · Dosis–respuesta y correlación (2.9.0)

**Hecha el 01-10-2026 (Numora 2.9.0).**
- **Lo elegido por la simulación:** para la pendiente, Welch sobre las medias
  por dosis (el MCO y los errores HC aguantaban mal que la dispersión creciera
  con la dosis); para la falta de ajuste, Welch-James; para la correlación,
  Spearman con la varianza de Fieller, y Pearson al lado.
- **Lo que no entra:** la escala logarítmica de la dosis y la curva
  log-logística (IC50) quedan pendientes. La curva habría que validarla antes
  por su cuenta.

Detalle en `tests/simulation/fase_c/LEEME.md`.

**El problema.** Si la dosis es un número (0, 1, 2, 4 g/L), compararla como
grupos pierde información y no responde a «¿cuánto cambia por cada g/L?».
Además, a menudo se quiere saber si dos respuestas van juntas, como los AGV y
el CH₄.

**Método.**
- **Papel nuevo:** «Dosis (numérica)». La unidad sigue siendo la botella o el
  reactor.
- **Regresión lineal** sobre la dosis, o sobre log(dosis + c) si se elige.
  Errores estándar robustos a varianzas distintas (HC3, calculados a mano).
  Se da la pendiente con su IC «por g/L».
- **Falta de ajuste:** con réplicas en cada dosis, se compara la recta con el
  modelo de grupos. Si la recta no basta, se dice y se remite a la
  comparación por grupos, que ya existe.
- **Opcional, en una segunda entrega:** inhibición con curva log-logística de
  4 parámetros (`nls`), con IC50 e IC. Solo si la simulación da coberturas
  aceptables con el n típico; si no, se queda fuera.
- **Correlación** entre dos respuestas: Pearson y Spearman con IC, una fila
  por unidad. Si hay varias filas por unidad, se bloquea, como hoy.

**Simulación.**
- **Escenarios:**
  - 4 o 5 dosis con 3 réplicas;
  - varianza que crece con la dosis;
  - relación lineal, curva y nula.
- **Objetivos:** cobertura de la pendiente, error de tipo I de la falta de
  ajuste y cobertura de la correlación con n pequeño.

**Ejemplo.** `botellas_metanol_dosis.csv`.

---

## Fase D · Medidas repetidas y pareadas (3.0.0)

**Entrega 1 hecha el 01-10-2026 (Numora 3.0.0).**
- Pareado: t pareado, media recortada (desde 6 pares) y Wilcoxon de rangos
  con signo sobre las diferencias, con Holm/BH entre condiciones.
- Simulación y resultados en `tests/simulation/fase_d/LEEME.md`.
- Límite que queda: cambios muy asimétricos con pocos pares (t liberal,
  0,15–0,18).
- **3.1.0:** escala logarítmica opcional (cociente de medias geométricas),
  con aviso cuando las unidades tienen tamaños muy distintos
  (`fase_d_log.R`).
- **Entrega 2 hecha el 01-10-2026 (Numora 1.0.1, tras la renumeración):**
  clase «Curvas». Modelo `lme` con nivel y pendiente aleatorios y CAR1, y los
  grados de libertad de las unidades (unidades − condiciones). La simulación
  (`fase_d_mixto.R`, `fase_d_mixto_app.R`) fijó el **mínimo en 3 unidades
  por condición** (no 4): con esos gl el error por familia queda en
  0,02–0,05. Con curvas que se doblan (saturación) la recta no detectaba
  nada, así que si las curvaturas de las unidades se apartan de 0 se responde
  con el valor de cada unidad (Welch). Detalle en el LEEME de `fase_d`.

**El problema.** Dos o tres reactores por tratamiento muestreados los mismos
días, el antes y el después de las mismas unidades, o las curvas completas de
las botellas. Hoy se resuelven reduciendo cada unidad a un valor (filtro
«Valor de cada unidad»), y es lo correcto con pocas unidades. Esta fase añade
lo que se puede hacer de más.

**En dos entregas:**
1. **Pareado (antes y después, dos condiciones en la misma unidad).** t
   pareado y Wilcoxon de rangos con signo sobre las diferencias, con IC. Es
   sencillo y sólido aunque haya pocas unidades.
2. **Modelo mixto** (`nlme::lme`):
   - fórmula `y ~ grupo * tiempo`, unidad aleatoria y autocorrelación
     `corCAR1`;
   - solo con 4 o más unidades por grupo. Con 2 o 3, las varianzas no se
     estiman y los grados de libertad de `nlme` dan p demasiado pequeñas;
   - por debajo de ese mínimo se mantiene el bloqueo, con la explicación y
     la ruta del «Valor de cada unidad».

**Riesgo.** Es la fase con más riesgo de dar p optimistas. El mínimo de
unidades lo decide la simulación, no la costumbre. Si con el n habitual del
laboratorio no aguanta, la fase se queda en la entrega 1.

**Simulación.**
- **Escenarios:**
  - 2 a 6 unidades por grupo;
  - 5 a 10 tiempos;
  - ρ ∈ {0,3; 0,7};
  - pendiente por unidad.
- **Objetivos:** error de tipo I del efecto del grupo y de la interacción, y
  cobertura.

---

## Decisiones tuyas antes de empezar

1. **Fase A, ¿p o no p?** Mi propuesta es dar el IC y la p con la etiqueta
   «Solo describe este reactor». La alternativa es dar solo el IC, sin p, que
   es más prudente pero menos útil para un artículo.
2. **Fase A, mínimo de muestreos por etapa.** Lo fijará la simulación, pero
   dime cuántos muestreos EE sueles tener por etapa: así la simulación cubre
   tu caso.
3. **Fase B, bloques.** ¿Tus repeticiones con inóculos distintos suelen ser 2,
   3 o más? Decide si el bloque aleatorio merece la pena.
4. **Orden.** Propongo A → B → C → D. Si los ensayos con dosis te corren más
   prisa que los reactores, C puede ir antes que B.

## Cómo se trabajará cada fase

1. Simulación primero: un script en `tests/simulation/` que pruebe el método
   (y sus alternativas) con las funciones que usará la app.
2. Motor, detección del diseño y pruebas.
3. Interfaz, textos, informe y exportación.
4. Ejemplo, guía, CHANGELOG y README.
5. Suite completa y simulación de la fase en `results/`, y subir la versión.
