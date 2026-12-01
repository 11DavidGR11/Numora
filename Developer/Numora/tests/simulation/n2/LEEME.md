# N2: la prueba de dos factores (Numora 2.4.0)

Simulaciones con las que se eligió la prueba de los efectos principales y la
interacción del modelo de dos factores, que sustituye al tipo II con errores
HC3 de la 2.3.0 (pendiente N2). Se ejecutan desde la raíz del
repositorio y reparten las réplicas entre 24 núcleos:

```
Rscript Developer/Numora/tests/simulation/n2/n2_candidatas.R   # ~1 min
Rscript Developer/Numora/tests/simulation/n2/n2_app.R          # ~2,5 min
```

| Guion | Qué mide | Salida |
|---|---|---|
| `n2_candidatas.R` | Cinco pruebas sobre los mismos datos (sin código de Numora): F clásica de tipo II, tipo II con HC3 (la 2.3.0), tipo III con suma cero y HC3, Welch-James (Johansen, 1980) y el estadístico de tipo ANOVA con la aproximación de Box (Brunner, Dette y Munk, 1997) | `n2_candidatas_out.txt` |
| `n2_app.R` | `two_way_anova()` de la 2.4.0 tal cual, con la F clásica al lado | `n2_app_out.txt` |

Datos normales, 4000 réplicas por escenario (de 0,043 a 0,057 es compatible
con 0,05), α = 0,05. «DE3»: una celda con el triple de desviación típica.

## Error de tipo I (A / B / A×B), sin ningún efecto

| Diseño | HC3 (2.3.0) | F clásica | Welch-James (2.4.0) |
|---|---|---|---|
| 2×2, 2 por celda | 0,10 / 0,10 / 0,02 | 0,05 / 0,05 / 0,05 | 0,02 / 0,02 / 0,02 → la app usa la clásica |
| 2×2, 3 | 0,07 / 0,07 / 0,02 | 0,05 / 0,05 / 0,05 | 0,04 / 0,04 / 0,03 |
| 2×2, 2-3-4-6 | 0,09 / 0,09 / 0,03 | 0,05 / 0,05 / 0,05 | 0,05 / 0,04 / 0,05 |
| 2×3, 3 | 0,10 / 0,14 / 0,04 | 0,05 / 0,06 / 0,05 | 0,04 / 0,03 / 0,03 |
| 2×3, 4 | 0,08 / 0,10 / 0,04 | 0,05 / 0,05 / 0,05 | 0,04 / 0,04 / 0,04 |
| 3×3, 3 | 0,18 / 0,19 / 0,05 | 0,04 / 0,05 / 0,05 | 0,03 / 0,03 / 0,03 |
| 3×3, 5 | 0,11 / 0,10 / 0,05 | 0,05 / 0,05 / 0,05 | 0,05 / 0,04 / 0,04 |
| 2×2, 10 | 0,06 / 0,05 / 0,04 | 0,05 / 0,05 / 0,05 | 0,05 / 0,05 / 0,05 |
| 2×2, 3, DE3 | 0,09 / 0,08 / 0,04 | 0,09 / 0,08 / 0,08 | 0,06 / 0,06 / 0,05 |
| 2×2, 6, DE3 | 0,06 / 0,05 / 0,05 | 0,07 / 0,06 / 0,07 | 0,05 / 0,05 / 0,05 |
| 2×3, 3, DE3 | 0,10 / 0,14 / 0,05 | 0,08 / 0,09 / 0,09 | 0,05 / 0,05 / 0,04 |
| 3×3, 3, DE3 | 0,18 / 0,19 / 0,07 | 0,08 / 0,08 / 0,10 | 0,04 / 0,05 / 0,05 |
| 2×2, 2-3-4-6, DE3 en la de 6 | 0,09 / 0,08 / 0,03 | 0,03 / 0,02 / 0,01 | 0,04 / 0,04 / 0,04 |
| 2×2, 2-3-4-6, DE3 en la de 2 | 0,10 / 0,13 / 0,10 | 0,12 / 0,16 / 0,22 | 0,09 / 0,10 / 0,10 |
| 2×2, 2, DE3 | 0,11 / 0,11 / 0,04 | 0,08 / 0,08 / 0,09 | 0,03 / 0,03 / 0,03 → la app usa la clásica |
| 2×3, 2 | 0,16 / 0,22 / 0,03 | 0,05 / 0,05 / 0,05 | 0,02 / 0,01 / 0,01 → la app usa la clásica |
| 3×3, 2 | 0,33 / 0,33 / 0,08 | 0,05 / 0,05 / 0,05 | 0,01 / 0,01 / 0,02 → la app usa la clásica |

Con un efecto cruzado puro (sin efectos principales en las medias sin
ponderar), HC3 declaraba efectos principales el 25-33 % de las veces;
Welch-James, el 3-4 %.

## Potencia de la interacción

| Escenario | HC3 (2.3.0) | F clásica | Welch-James | ATS (Box) |
|---|---|---|---|---|
| 2×2, 3, efecto 1,5 | 0,12 | 0,21 | 0,16 | 0,16 |
| 2×3, 3, efecto 1,5 | 0,13 | 0,19 | 0,12 | 0,13 |
| 2×2, 5, efecto 1,2 | 0,18 | 0,24 | 0,22 | 0,22 |
| 3×3, 3, efecto 1,5 | 0,17 | 0,19 | 0,12 | 0,11 |
| 2×2, 3, cruce 2 | 0,74 | 0,87 | 0,80 | 0,80 |
| 2×3, 3, cruce 2 | 0,66 | 0,79 | 0,64 | 0,69 |
| 2×2, 2, efecto 1,5 | 0,05 | 0,13 | 0,04 | 0,04 |

## Decisión

- **Welch-James** por defecto. Es la única que mantiene el error de tipo I
  en el 5 % o por debajo en todos los diseños con varianzas iguales y la que
  más se acerca con varianzas distintas (0,04-0,06 salvo con la DE triple en
  una celda de 2, donde ninguna aguanta y la clásica llega a 0,22). Con un
  factor es exactamente el Welch de un factor, y un término de 1 gl es la t
  de Welch de su contraste: la p de la interacción en un 2×2 coincide con la
  del contraste de interacción de la tarjeta.
- Frente al ATS: el mismo error de tipo I y una potencia casi igual (en 2×3
  y 3×3 el ATS gana hasta 5 puntos en algunos términos y pierde en otros; en
  2×2 son idénticos); se eligió Welch-James
  por coherencia con el Welch de un factor y con los contrastes.
- El precio: menos potencia que la F clásica con 3 unidades por celda (la
  interacción, 0,16 frente a 0,21 en 2×2). La clásica la consigue suponiendo
  varianzas iguales, y con una celda más variable da 0,08-0,10.
- **Con todas las celdas de 2**, Welch-James no detecta casi nada (1-2 % de
  falsos positivos, interacción real el 4 % de las veces frente al 12-13 %
  de la clásica). La app usa entonces la F clásica, que mantiene el 5 % con
  varianzas iguales, y un aviso dice que con 2 por celda eso no se puede
  comprobar y que con una celda muy variable puede llegar al 9 %. Con alguna
  celda de 2 entre otras mayores sigue Welch-James, con un aviso.
- Con una celda de una sola observación (o una varianza nula) Welch-James no
  se puede calcular: F clásica, y se dice.
- El tipo III con suma cero y HC3 se queda corto (0,01-0,04) y pierde
  potencia; HC2 era aún peor que HC3 (evaluación del 28-09, `v7_out.txt`).

Comprobación de la implementación (`test-twoway.R`): con un factor da el F,
los gl y la p de `oneway.test(var.equal = FALSE)`, y en un 2×3 desequilibrado
coincide con la fórmula general de Johansen escrita aparte (trazas con las
matrices Q_j y contrastes de Helmert). WRS2 y welchADF no están instalados.
