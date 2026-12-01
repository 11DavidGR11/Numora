# Fase B: tratamientos por bloques (Numora 2.8.0)

Simulación con la que se eligió el método del **Bloque** (`Numora/R/stats_block.R`).
Plan: `Developer/Numora/PLAN_AMPLIACION.md`.

## Los datos

- **Diseño:** 3 tratamientos (el primero, el control) en `b` bloques, con
  `r` unidades por tratamiento y bloque.
- **Modelo:** y = tratamiento + bloque + error.
- **Escenarios:**
  - 2, 3 y 4 bloques;
  - 1, 2 y 3 unidades por celda;
  - efecto de bloque aleatorio con DE de 0, 1 y 3 (en DE del error);
  - el error con la misma DE en todo, el triple en un tratamiento o el triple
    en un bloque;
  - sin efecto, y con 1 DE en dos tratamientos (potencia).

## Ficheros

| Fichero | Qué |
|---|---|
| `fase_b_sim.R`, `fase_b_out.csv`, `fase_b_out.txt` | 2000 réplicas por escenario. Compara seis métodos: Welch ignorando el bloque, MCO aditivo, MCO aditivo con errores HC3, GLS aditivo con una varianza por tratamiento, GLS con una varianza por celda y bloque aleatorio (`nlme::lme`). |
| `fase_b_app.R`, `fase_b_app.csv`, `fase_b_app_out.txt` | 2000 réplicas: `block_analysis()` tal cual, con todos los pares o frente al control, Holm. |

## Resultado (peor escenario sin efecto)

| Método | Tipo I (T2 − T1) | Error por familia, Holm (3 pares) |
|---|---|---|
| Welch ignorando el bloque | 0,056 | 0,048 |
| MCO aditivo | 0,058 | **0,078** con un tratamiento más variable |
| **MCO aditivo con errores HC3** | **0,042** | **0,038** |
| GLS, varianza por tratamiento | **0,15** con 1 unidad por celda | 0,23 |
| GLS, varianza por celda | 0,39 | 0,58 |
| Bloque aleatorio | 0,056 | 0,076 |

**Se elige el MCO aditivo con errores HC3**, el equivalente de Welch:
- es el único que no pasa de 0,05 en ningún escenario;
- ignorar el bloque también mantiene el error, pero pierde la potencia en
  cuanto los bloques difieren: con bloques de 3 DE detectó un efecto de 1 DE
  entre el 1 y el 8 % de las veces, frente al 4–61 % del HC3.

Con una sola unidad por celda, el HC3 es conservador y detecta poco (potencia
del 4–9 % sin corregir). La app lo dice en un aviso.

## Validación con la app

`block_analysis()` en 117 escenarios con 2000 réplicas:
- **En los 108 sin efecto:**
  - error de tipo I del primer contraste, ya corregido, ≤ 0,028;
  - error por familia ≤ 0,044;
  - cobertura simultánea de los intervalos ≥ 0,956;
  - siempre hay p.
- **Potencia con 1 DE** (primer contraste, corregido): de 0,02 con 2 bloques
  y una unidad por celda a 0,43 con 4 bloques y 3 unidades.
