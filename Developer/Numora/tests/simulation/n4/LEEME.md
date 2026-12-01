# N4: el IC del tamaño del efecto de cada par, con el ajuste de su comparación (Numora 2.4.0)

Simulación con la que se comprobó el arreglo de pendiente N4. Se
ejecuta desde la raíz del repositorio y reparte las réplicas entre 24 núcleos
(reparto dinámico: el escenario con bootstrap cuesta diez veces más):

```
Rscript Developer/Numora/tests/simulation/n4/n4_sim.R   # ~9 min
```

Salida: `n4_sim_out.txt`.

## Qué cambió

| Método de los pares | Antes (hasta N3) | Ahora |
|---|---|---|
| Games-Howell (medias) | d_av con IC individual del 95 % | d_av invirtiendo la t no central al nivel individual 1 − 2·pt(−q, gl), con q = qtukey(0,95; k; gl)/√2 y los gl de Welch del par: **simultáneo al 95 %** |
| Welch con Holm (frente al control) | d_av al nivel de Bonferroni | igual (ya estaba bien) |
| Yuen con Holm | d robusta de AKP, bootstrap del 95 % | bootstrap al nivel de Bonferroni 1 − α/m |
| Mann-Whitney con Holm | probabilidad de superioridad, Newcombe del 95 % | Newcombe al nivel de Bonferroni 1 − α/m |

Con Games-Howell el par es significativo exactamente cuando |t| > q, y la
t central pone t por encima de q exactamente cuando el límite inferior de la
no centralidad al nivel 1 − 2·pt(−q, gl) es positivo: el IC de d_av excluye
el 0 **exactamente** cuando el par es significativo (y cuando lo excluye el IC
simultáneo de la diferencia). El nivel individual equivalente va de 0,972
(3 grupos, 2 gl) a 0,995 (6 grupos, 30 gl); la tabla muestra el de familia:
«(IC 95 % simultáneo)».

Holm no tiene intervalos simultáneos propios (Strassburger y Bretz, 2008), así
que en sus familias el IC del tamaño del efecto va al nivel de Bonferroni,
el mismo que el de la diferencia, y la tabla lo dice: «(IC 98,3 % Bonferroni)».
Excluir el 0 implica que el par es significativo por Holm, pero no al revés.
La d robusta (bootstrap percentil) y la probabilidad de superioridad
(Newcombe) no son la inversión de la prueba, así que cerca del límite pueden
no coincidir con ella; los métodos del informe lo dicen.

De paso, `ncp_t_ci()` ya no pasa a una aproximación normal con |t| > 30 (con
2 gl y t = 31 daba −6,2 en lugar de 2,64 como límite inferior al nivel de
Games-Howell de 5 grupos), y `pt_nc()` integra la representación exacta de la
t no central donde `pt()` de R pierde precisión (no centralidad > 37,6).

## Escenarios y resultados (`n4_sim_out.txt`)

Datos normales; el primer grupo en 0, el segundo en δ y los demás en δ/2 (en
DE). «Antes» son las mismas funciones de la app al 95 % individual; «ahora»,
lo que devuelve `posthoc_for()`. Réplicas: 4800 en los cuatro escenarios de
la lista de pendientes, 2400 en los demás. Se cuentan pares.

- **ES sin 0, n.s.**: el IC del tamaño del efecto excluye el 0 y el par no es
  significativo (p ajustada ≥ 0,05).
- **ES con 0, sig.**: el par es significativo y el IC incluye el 0.
- **Cob. simultánea**: todos los IC de la réplica cubren su valor verdadero
  a la vez (d_av verdadera; para la probabilidad de superioridad, Φ(δ/√2)).

| Pares | k × n | δ | DE | Pares sig. | ES sin 0, n.s. antes → ahora | ES con 0, sig. antes → ahora | Cob. simultánea antes → ahora | Cob. por par antes → ahora |
|---|---|---|---|---|---|---|---|---|
| Games-Howell, d_av | 3 × 3 | 1,5 | 1 | 956 / 14 400 | **916 → 0** | 0 → 0 | 0,902 → 0,957 | 0,963 → 0,984 |
| Games-Howell, d_av | 3 × 3 | 2,5 | 1 | 2245 / 14 400 | **1742 → 0** | 0 → 0 | 0,897 → 0,951 | 0,961 → 0,982 |
| Games-Howell, d_av | 4 × 4 | 1,5 | 1 | 1503 / 28 800 | **2887 → 0** | 0 → 0 | 0,817 → 0,951 | 0,958 → 0,990 |
| Games-Howell, d_av | 5 × 6 | 1 | 1 | 1303 / 48 000 | **4181 → 0** | 0 → 0 | 0,717 → 0,946 | 0,953 → 0,993 |
| Games-Howell, d_av | 4 × 3 | 2,5 | 1 | 1101 / 14 400 | 1833 → 0 | 0 → 0 | 0,832 → 0,942 | 0,964 → 0,989 |
| Games-Howell, d_av | 4 × 4 | 0 | 1 | 146 / 14 400 | 405 → 0 | 0 → 0 | 0,836 → 0,952 | 0,962 → 0,990 |
| Games-Howell, d_av | 4 × 4 | 1,5 | 1, 1, 2, 2 | 666 / 14 400 | 1208 → 0 | 0 → 0 | 0,798 → 0,935 | 0,950 → 0,987 |
| Games-Howell, d_av | 4 × 10 | 1 | 1 | 1356 / 14 400 | 1846 → 0 | 0 → 0 | 0,781 → 0,944 | 0,947 → 0,989 |
| Frente al control (Welch-Holm), d_av | 4 × 4 | 1,5 | 1 | 705 / 7200 | 0 → 0 | 90 → 90 | 0,965 → 0,965 | 0,987 → 0,987 |
| Mann-Whitney (Holm), prob. de superioridad | 4 × 6 | 1,5 | 1 | 1051 / 14 400 | 2287 → 0 | 0 → 177 | 0,819 → 0,947 | 0,960 → 0,990 |
| Mann-Whitney (Holm), prob. de superioridad | 3 × 10 | 1 | 1 | 1246 / 7200 | 950 → 0 | 0 → 110 | 0,877 → 0,953 | 0,951 → 0,982 |
| Yuen (Holm), d robusta de AKP | 3 × 10 | 1 | 1 | 1018 / 7200 | 1201 → 499 | 49 → 182 | 0,894 → 0,956 | 0,958 → 0,984 |

Lectura:

- **Games-Howell**: ni una discrepancia después, en ningún sentido, y la
  cobertura simultánea de d_av pasa de 0,72-0,90 a 0,94-0,96. El 0,935 con
  varianzas distintas y grupos de 4 no se ha separado aquí de la propia
  aproximación de Games-Howell (gl de Welch con 3 unidades por grupo); queda
  por comprobar con la cobertura del IC simultáneo de la diferencia.
- **Frente al control**: no cambia; los 90 pares «sig. con 0» son los que
  Holm declara significativos y el IC de Bonferroni (el de la diferencia y el
  de d_av, idénticos en su decisión) no; la columna `dif_con0_s` de la salida
  da el mismo 90.
- **Mann-Whitney**: los pares con el IC de la probabilidad de superioridad
  sin el 0 y p de Holm ≥ 0,05 desaparecen; quedan los de Holm frente a
  Bonferroni, los mismos 177 y 110 que en el IC de Hodges-Lehmann de la
  diferencia.
- **Yuen**: el bootstrap percentil de la d robusta es más estrecho que la
  prueba de Yuen y sigue excluyendo el 0 en 499 pares no significativos (de
  1201); por eso la ayuda y los métodos avisan de que puede no coincidir con
  la prueba cerca del límite. Su cobertura simultánea, 0,956.

## Pruebas

`Developer/Numora/tests/testthat/test-es-adjust.R`: el ejemplo de la lista de pendientes
calculado a mano (gl de Welch, q de Games-Howell, nivel individual, t no
central con `uniroot`); concordancia exacta de d_av con Games-Howell en 120
conjuntos de datos (3 a 5 grupos, varianzas distintas); con 2 grupos, el IC
individual de siempre; la t no central con |t| > 30; los niveles de
Bonferroni de Yuen, Mann-Whitney y el control; el nivel en la tabla en ES y
EN; y los textos (razón de d_av, ayuda y métodos).
