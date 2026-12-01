# Fase C: dosis–respuesta y correlación (Numora 2.9.0)

Simulación con la que se eligieron los métodos de «dosis numérica» y
«Correlación entre respuestas» (`Numora/R/stats_dose.R`). Plan:
`Developer/Numora/PLAN_AMPLIACION.md`.

## Los datos

**A. Dosis.**
- **Diseño:** 4 dosis (0, 1, 2, 4) o 5 (0; 0,5; 1; 2; 4), con 2, 3 o 5
  unidades por dosis.
- **Dispersión:** la DE es constante, crece con la dosis (×5 en la mayor) o
  se triplica solo en la dosis 0.
- **Relación:** nula, lineal (pendiente 0,5) o saturante, 2·(1 − e^−dosis).

**B. Correlación.**
- **Diseño:** de 5 a 20 unidades, con ρ = 0 o 0,5.
- **Datos:** normales o lognormales.

## Ficheros

| Fichero | Qué |
|---|---|
| `fase_c_sim.R`, `fase_c_ronda1.*` | Ronda 1, 5000 réplicas: MCO, HC2, HC3 y recta de las medias para la pendiente; F clásica y Wald HC3 para la falta de ajuste; Pearson y Spearman para la correlación. |
| `fase_c_ronda2.*` | Ronda 2, parte A (`--part=A`): se añaden la pendiente de Welch sobre las medias por dosis y la falta de ajuste de Welch-James, con `welch_james_test()` de la app. |
| `fase_c_app.R`, `fase_c_app.*` | Validación con `dose_analysis()` y `correlation_analysis()` tal cual, 5000 réplicas. |

## Resultado

**Pendiente: error de tipo I en el peor escenario (objetivo 0,05)**

| Método | DE igual | DE ×5 con la dosis | Dosis 0 más variable |
|---|---|---|---|
| MCO | 0,053 | 0,180 | 0,081 |
| MCO con HC2 | 0,083 | 0,167 | 0,076 |
| MCO con HC3 | 0,052 | 0,114 | 0,049 |
| Recta de las medias (MCO) | 0,054 | 0,161 | 0,046 |
| **Welch sobre las medias** | **0,051** | **0,081** | **0,052** |

**Se elige Welch sobre las medias:**
- **El método:** la pendiente de las medias por dosis como contraste lineal,
  con la varianza de cada dosis y los gl de Satterthwaite. Es lo que da
  `welch_james_test()` con una fila.
- **Su error:** el más bajo en cada situación, y la cobertura no baja de 0,92.
- **El caso extremo** (DE ×5 con 2 o 3 unidades por dosis, entre 0,06 y 0,08)
  lo avisa la app cuando la DE de una dosis es más de 5 veces la de otra.
- **Su precio** es la potencia con 2 unidades por dosis. Con un efecto de
  0,5 por unidad y DE igual detecta el 17–23 % de las veces, frente al
  42–49 % del MCO, que no aguanta varianzas distintas.

**Falta de ajuste: error de tipo I (relación lineal)**
- La F clásica con error puro llegó a 0,097 con la dosis 0 más variable.
- El Wald con HC3 llegó a 0,126.
- **Welch-James** (k − 2 contrastes ortogonales a la recta) no pasó de 0,054.
  Es el elegido.

**Correlación**
- **Spearman** (z de Fisher con la varianza de Fieller, Hartley y Pearson,
  1957) cubrió 0,95 desde 8 unidades, con datos normales o lognormales; con
  5 unidades, 0,92, y su prueba exacta es conservadora (0,015).
- **Pearson** cubrió 0,95 con datos normales, pero solo 0,84 con lognormales
  y ρ = 0,5.
- Por eso Spearman encabeza y Pearson va al lado.

## Validación con la app

`dose_analysis()` y `correlation_analysis()` reproducen la ronda 2:
- **Pendiente:** error de tipo I ≤ 0,051 con DE igual o una dosis más
  variable, y ≤ 0,081 con la DE ×5. Cobertura ≥ 0,92.
- **Falta de ajuste:** ≤ 0,054.
- **Spearman:** error de tipo I entre 0,015 (n = 5) y 0,057, y cobertura
  ≥ 0,92.
