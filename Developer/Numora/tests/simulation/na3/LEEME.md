# NA-3: los pares de varias respuestas de una familia, corregidos también entre respuestas (Numora 1.2.1)

Simulación con la que se decidió NA-3
(auditoría del 04-10-2026) el 05-10-2026. Se
ejecuta desde la raíz del repositorio y reparte las réplicas entre los
núcleos que haya:

```
Rscript Developer/Numora/tests/simulation/na3/na3_sim.R            # 2000 réplicas; ~50 min con 10 núcleos
Rscript Developer/Numora/tests/simulation/na3/na3_sim.R 500 4      # réplicas y núcleos
```

Salida: `na3_sim_out.txt`. Cada réplica fija su semilla (20261005 + réplica).

## Qué se eligió

Con tres grupos o más y varias respuestas en una familia corregida con Holm
(o Bonferroni):

| Versión | Pares de cada respuesta |
|---|---|
| 1.1.0 | solo la corrección de su método dentro de la respuesta (Games-Howell; Yuen o Mann-Whitney con Holm) |
| 1.2.0 | esa corrección y, además, el p por m (Bonferroni entre las m respuestas); intervalos a 1 − α/m |
| **1.2.1, medias** | **lo de la 1.2.0**: Games-Howell (Welch con Holm frente al control) a α/m, con sus intervalos simultáneos a 1 − α/m |
| **1.2.1, medias recortadas y rangos** | cada par con su propia prueba (Yuen, Mann-Whitney), su p sin ajustar, y Holm sobre los M pares de todas las respuestas de la familia a la vez; intervalos de Bonferroni a 1 − α/M |

Primero se propuso Holm sobre todos los pares para los tres estimandos, con
la t de Welch para cada par de medias («Holm 18» en la tabla). Holm, paso a
paso, controla el error de familia en sentido fuerte y nunca es menos
potente que Bonferroni sobre los mismos pares, pero con medias resultó menos
potente que Games-Howell a α/m: Games-Howell usa la correlación entre los
pares de una misma respuesta (el rango estudentizado) y Holm, no. Por eso,
para medias, se mantiene la corrección de la 1.2.0 (decisión del 05-10-2026,
opción B). Con medias recortadas y rangos las dos dan lo mismo, y queda Holm
sobre todos los pares.

## Escenarios y resultados (`na3_sim_out.txt`, 2000 réplicas)

Tres respuestas principales (familia con Holm), cuatro grupos de 5 unidades,
datos normales con DE 1. Medias de A, B, C y D en cada respuesta:

- **H0**: las tres respuestas sin efecto.
- **S1**: y1 = (0, 0, 0, 2); y2 e y3 sin efecto.
- **S2**: las tres respuestas (0, 0, 0, 2).
- **S3**: y1 = (0, 1, 2, 3); y2 e y3 sin efecto.

«1.2.1» es lo que devuelve `analyse_family()` (lo elegido); las demás
columnas se calculan en el script con `posthoc_for()`. «Holm 18» es Holm
sobre los 18 p sin ajustar (t de Welch para medias); «Bonferroni 18», cada p
sin ajustar por 18. Error de Monte Carlo: 0,005 cerca de 0,05 y 0,011 como
máximo.

| Escenario | Estimando | Medida | 1.1.0 | 1.2.0 | Holm 18 | Bonferroni 18 | **1.2.1 (elegido)** |
|---|---|---|---|---|---|---|---|
| H0 | medias | P(algún par significativo) | 0,154 | 0,045 | 0,032 | 0,032 | **0,045** (= 1.2.0) |
| H0 | recortadas | P(algún par significativo) | 0,110 | 0,038 | 0,038 | 0,038 | **0,038** (= Holm 18) |
| H0 | rangos | P(algún par significativo) | 0,122 | 0 | 0 | 0 | **0** |
| S1 | medias | potencia de D − A en y1 | 0,466 | 0,252 | 0,206 | 0,202 | **0,252** |
| S1 | recortadas | potencia de D − A en y1 | 0,136 | 0,056 | 0,054 | 0,054 | **0,054** |
| S1 | rangos | potencia de D − A en y1 | 0,370 | 0 | 0 | 0 | **0** |
| S2 | medias | potencia de D − A en y1 | 0,466 | 0,252 | 0,216 | 0,202 | **0,252** |
| S2 | recortadas | potencia de D − A en y1 | 0,136 | 0,056 | 0,056 | 0,054 | **0,056** |
| S3 | medias | potencia de D − A en y1 | 0,867 | 0,642 | 0,562 | 0,556 | **0,642** |
| S3 | medias | pares de y1 detectados (de 6) | 0,353 | 0,214 | 0,180 | 0,175 | **0,214** |
| S3 | recortadas | pares de y1 detectados (de 6) | 0,134 | 0,051 | 0,049 | 0,047 | **0,049** |

P(algún par nulo significativo) con efecto (S1-S3), en la 1.2.1: de 0,025 a
0,038 con medias, de 0,024 a 0,034 con medias recortadas y 0 con rangos.

Lectura:

- **El error de familia queda controlado** con lo elegido: bajo H0,
  P(algún par significativo) es 0,045 con medias, 0,038 con medias
  recortadas y 0 con rangos (≤ 0,05).
- **Con medias, Games-Howell a α/m es más potente que Holm sobre los 18
  pares**: 0,252 frente a 0,206 (S1), 0,642 frente a 0,562 (S3). Con cuatro
  grupos, el primer paso de Holm (α/18) es algo más exigente que
  Games-Howell a α/3, y el paso a paso de Holm solo lo compensa cuando
  muchos pares de varias respuestas tienen efecto a la vez (S2: 0,216 frente
  a 0,202 de Bonferroni 18, aún por debajo de 0,252).
- **Con medias recortadas** Holm sobre los 18 pares da lo mismo que α/m
  (0,054 frente a 0,056 en S1, dentro del error de Monte Carlo), y **con
  rangos** y cinco unidades por grupo ningún par llega a α en ningún caso
  (se dice el p más pequeño alcanzable).

## Pruebas

`Developer/Numora/tests/testthat/test-decisiones.R`: con medias, el p de
cada par es el de Games-Howell por 3 y el intervalo, el simultáneo a
1 − α/3 (también con Bonferroni en la familia y frente al control, con la
equivalencia); con medias recortadas y rangos, `p.adjust(…, "holm")` sobre
los p de Yuen o Mann-Whitney de los 18 pares, el intervalo de Yuen a
1 − α/18, nunca más que Bonferroni sobre 18, una familia con Bonferroni y
una respuesta con dos grupos que cuenta su contraste; los textos de la
tabla, la tarjeta, la nota y los métodos; y una simulación pequeña (600
réplicas, semilla fija) que comprueba P(algún par significativo) < 0,05 bajo
H0 con Holm sobre los 18 pares de Yuen. `test-guion-r.R` comprueba que el
guion R reproduce los dos casos.
