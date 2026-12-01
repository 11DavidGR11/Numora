# NA-14: frente al control, un intervalo que siempre coincide con la decisión (Numora 2.0.0)

Simulación con la que se eligió el método de NA-14
(auditoría del 04-10-2026; decisión del
05-10-2026). Se ejecuta desde la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/na14/na14_sim.R           # 2000 réplicas, 6 núcleos; ~6 min
Rscript Developer/Numora/tests/simulation/na14/na14_sim.R 500 4     # réplicas y núcleos
```

Salida: `na14_sim_out.txt`. Cada réplica fija su semilla (20261005 +
réplica). El bootstrap de la simulación usa 4000 remuestras para que dure
minutos; la app usa 20 000.

## El problema

Con medias y cada tratamiento frente al control, la 1.2.1 daba p de Holm e
intervalos de Bonferroni. Holm es más potente que esos intervalos: un
tratamiento podía salir distinto del control con el cero dentro de su
intervalo. Con cuatro tratamientos de 8 unidades, todos desplazados, pasaba
en un tercio de los ensayos (0,335).

## Qué se eligió

El **máximo de las |t| de Dunnett** (1955), en un solo paso, con los errores
típicos y grados de libertad de Welch (la versión con varianzas distintas
de Hasler y Hothorn, 2008), **en forma equilibrada**: cada |t| se lleva a la
escala de su propia t de Welch, es decir, se usa el **mínimo de los p**
(Westfall y Young, 1993). Su distribución sin diferencias se obtiene por
bootstrap paramétrico con las varianzas observadas (medias normales,
varianzas χ², los gl de Welch de cada réplica), 20 000 réplicas con la
semilla del análisis. Con c el nivel crítico de la familia (el cuantil α del
mínimo):

- p ajustado = (1 + #{mínimo* ≤ p de Welch})/(B + 1);
- intervalo = el de Welch al nivel 1 − c; el de d_av y el de Fieller del
  cambio porcentual, al mismo nivel.

Así un intervalo excluye el cero **exactamente** cuando su p ajustado es
menor que α (se comprueba en las pruebas con 25 conjuntos de datos y en la
simulación: 0 discordancias). Con un solo tratamiento es la t de Welch.

La equivalencia (TOST) sigue con Holm: da una decisión y un p, sin
intervalo, así que no puede contradecir ninguno.

## Lo que se descartó

- **Holm con los intervalos compatibles de Strassburger y Bretz (2008)**
  (`sb`): coinciden con la decisión, pero un tratamiento rechazado tiene el
  intervalo acotado en 0 (hasta el 70 % de ellos), que no dice nada del
  tamaño del efecto.
- **Bonferroni** (`bonf`): coincide, pero es lo menos potente.
- **El máximo de las |t| sin equilibrar** (`dunnett`): un solo valor
  crítico para todos; la comparación con menos gl lo fija y a un tratamiento
  con muchas unidades le puede tocar un p ajustado por encima del de
  Bonferroni. Controla el error igual de bien.
- **El mínimo de los p sobre el bootstrap de cada |t|** (`dun_eq`): con
  varianzas distintas el error de familia sube a 0,073 (la t de Welch sola,
  0,066), porque las varianzas observadas se toman como verdaderas.

## Escenarios y resultados (`na14_sim_out.txt`, 2000 réplicas)

Control y m tratamientos (m = 2, 3, 4) de n unidades (3, 5, 8), normales.
Error de Monte Carlo: 0,005 cerca de 0,05.

| Escenario | Medida | Holm + Bonferroni (1.2.1) | Dunnett sin equilibrar | **Elegido** (`dun_w`) |
|---|---|---|---|---|
| H0 (DE 1) | P(algún tratamiento significativo) | 0,024–0,039 | 0,024–0,043 | **0,028–0,044** |
| HV (tratamientos con DE 3) | ídem | 0,050–0,066 | 0,041–0,064 | **0,049–0,064** |
| HV2 (DE 0,5; 3; 1; 2) | ídem | 0,031–0,051 | 0,029–0,052 | **0,038–0,052** |
| ONE, ALL, STEP, HET | P(algún IC que no coincide con su decisión) | hasta 0,335 | 0 | **0** |
| ONE (uno con +2) | potencia, m = 2, n = 3 | 0,188 | 0,245 | **0,247** |
| ONE | potencia, m = 4, n = 5 | 0,469 | 0,531 | **0,530** |
| ALL (todos con +1,5) | proporción detectada, m = 4, n = 8 | 0,662 | 0,597 | **0,599** |
| ALL | ídem, m = 2, n = 3 | 0,120 | 0,133 | **0,137** |
| STEP (0,75 a 3) | ídem, m = 4, n = 8 | 0,719 | 0,662 | **0,664** |
| HET (+1,5; DE distintas) | ídem, m = 4, n = 5 | 0,228 | 0,209 | **0,205** |
| ONE, ALL, STEP | anchura del IC / la de Bonferroni | 1 | 0,856–0,979 | **0,883–0,974** |

(«Holm + Bonferroni» es la columna `holm_bonf`; con `bonf`, el mismo
intervalo y menos potencia: 0,555 en ALL con m = 4, n = 8.)

Lectura:

- **Nunca más un intervalo que contradiga la decisión**: de hasta un 33,5 %
  de los ensayos a 0.
- **El error de familia queda donde lo deja la t de Welch**: ≤ 0,044 con
  varianzas iguales; con varianzas distintas y 5 unidades sube a 0,064
  como con Holm (0,066), por la aproximación de Welch, no por la
  corrección.
- **Potencia**: más que Holm cuando solo algunos tratamientos difieren
  (ONE: 0,247 frente a 0,188); algo menos cuando todos difieren (ALL, m = 4,
  n = 8: 0,599 frente a 0,662), porque Holm es paso a paso y este, de un solo
  paso. Los intervalos son entre un 3 y un 12 % más estrechos que los de
  Bonferroni.

## Pruebas

`Developer/Numora/tests/testthat/test-comparaciones.R`: en 25 conjuntos de
datos con varianzas y tamaños distintos, el intervalo (y el de d_av)
excluye el cero exactamente cuando el p ajustado es menor que α; el p
ajustado nunca baja del de Welch; todos los intervalos son los de Welch al
nivel 1 − c; reproducible, sin tocar la semilla global; con un tratamiento,
`t.test()`; las columnas de `control_comparisons()` (nivel de la familia,
nivel individual, método); y el guion R, que da los mismos p e intervalos.
`test-control.R`, `test-decisiones.R` y `test-auditoria.R` (familias de
respuestas a α/m, intervalos a 1 − α/m).
