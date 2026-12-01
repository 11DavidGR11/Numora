# Fase D, entrega 1: las mismas unidades antes y después (Numora 3.0.0)

Simulación con la que se eligieron los métodos del diseño pareado
(`Numora/R/stats_paired.R`). Plan: `Developer/Numora/PLAN_AMPLIACION.md`.

## Los datos

- **Diseño:** de 3 a 15 unidades, en 2 o 3 condiciones. Cada unidad tiene su
  nivel, y en cada condición distinta de la primera un cambio propio d_i.
- **Distribución del cambio** (DE 1):
  - normal;
  - t con 3 gl;
  - asimétrica moderada (`asim05`, lognormal σ = 0,5, centrada; solo en la
    validación de la app);
  - asimétrica fuerte (`asim`, lognormal σ = 1, centrada);
  - contaminada (10 % con DE 5).
- **Cambio medio:** 0 (error de tipo I) o 1 DE (potencia).

## Ficheros

| Fichero | Qué |
|---|---|
| `fase_d_sim.R`, `fase_d_out.*` | Ronda de elección, 10 000 réplicas: t pareado, Wilcoxon exacto con Hodges-Lehmann, media recortada al 20 % de las diferencias, Welch ingenuo y Holm con tres condiciones. |
| `fase_d_app.R`, `fase_d_app.csv`, `fase_d_app_out.txt` | Validación con `paired_analysis()` y `paired_issues()` tal cual, 5000 réplicas por escenario. |
| `fase_d_log.R`, `fase_d_log.csv`, `fase_d_log_out.txt` | Escala log (3.1.0), 10 000 réplicas: t sobre las diferencias, t y Wilcoxon sobre log(después / antes). |

## Resultado (validación de la app)

**Error de tipo I con cambios simétricos** (normal, t₃, contaminada; objetivo 0,05):

| Estimando | 3–5 pares | 6–15 pares |
|---|---|---|
| Media (t pareado) | 0,033–0,054 | 0,030–0,054 |
| Rangos (Wilcoxon) | 0 (no puede dar p < 0,05; se avisa) | 0,028–0,054 |
| Media recortada | la t (0,035–0,055) | 0,042–0,061 |
| Holm con 3 condiciones (media) | 0,027–0,052 | 0,021–0,052 |

**Cobertura del intervalo de su propio estimando:** media 0,946–0,970 con
cambios simétricos; rangos 0,95–0,97 desde 6 pares; recortada 0,92–0,96 en
todos los escenarios.
- Con 3, 4 y 5 pares, el intervalo de Wilcoxon no alcanza el 95 %: es el rango
  de las diferencias, y la app da su nivel real (75 %, 87,5 %, 93,75 %), que
  es lo que cubre (0,75; 0,87; 0,94).
- Con cambios asimétricos, los rangos y la media recortada «rechazan» más
  (0,10–0,40) porque su estimando (la pseudomediana, la media recortada) no
  vale 0 aunque la media sí: no es error de tipo I, y su cobertura se
  mantiene.

**El límite: cambios muy asimétricos y la media.**
- Con σ = 1 la t rechaza 0,15–0,18, y con σ = 0,5 0,07–0,09, cubriendo
  0,82–0,85 y 0,91–0,93.
- El aviso de asimetría (Shapiro sobre las diferencias) sale en el 8–33 % de
  los casos con 3–6 pares y en el 50–82 % con 8–15. Con pocos pares no puede
  proteger: sin aviso, la t sigue en 0,17–0,23 (σ = 1).
- Por eso la app enseña siempre el otro estimando al lado, y avisa cuando los
  dos no coinciden.
- Para cambios proporcionales, la escala logarítmica (3.1.0, abajo).

**Potencia con un cambio de 1 DE** (normal):

| Pares | Media | Rangos | Recortada | Como grupos (Welch) |
|---|---|---|---|---|
| 3 | 0,18 | 0 | 0,18 | 0,02 |
| 6 | 0,51 | 0,35 | 0,37 | 0,02 |
| 10 | 0,80 | 0,78 | 0,66 | 0,03 |
| 15 | 0,95 | 0,94 | 0,88 | 0,07 |

Comparar las mismas unidades como grupos independientes (con las unidades
muy distintas entre sí) casi nunca encuentra el cambio. Por eso se enseña,
plegada, junto al resultado pareado.

**Decisiones que salen de aquí:**
- p solo desde 3 pares;
- media recortada desde 6 pares;
- con rangos, aviso cuando los pares no bastan para una p ajustada
  significativa: la p exacta mínima es 2/2ⁿ, multiplicada por el tamaño de
  la familia con Holm o Bonferroni.

## Escala logarítmica (3.1.0)

Unidades con un tamaño propio (lognormal, σ = 0,3 parecidas o σ = 1 muy
distintas), cambio proporcional θ (cociente 1 o 1,15) con ruido en log normal,
t₃ o asimétrico.

- **Error de tipo I y cobertura de la t en log** (cociente 1): 0,038–0,054 y
  0,946–0,962 con cambio normal o t₃, de 3 a 15 pares.
- **Potencia con un 15 %** (normal): con unidades muy distintas, la t en log
  da 0,16 / 0,26 / 0,47 con 4 / 6 / 10 pares; la t sobre las diferencias,
  0,05 / 0,10 / 0,23. Con unidades parecidas, las dos casi igual.
- **Límite:** si el cambio es asimétrico también en log, la t en log rechaza
  0,08–0,11 (cobertura 0,89–0,92). El logaritmo no arregla esa asimetría.

**Decisión:** escala log como opción explícita, no por defecto, con aviso
cuando la unidad mayor es ≥ 3 veces la menor.

# Fase D, entrega 2: curvas de varias unidades por condición (Numora 1.0.1)

Varios reactores o botellas por condición, cada uno muestreado varias veces:
cada unidad es una curva. Simulación con la que se eligió el modelo
(`Numora/R/stats_curves.R`).

| Fichero | Qué |
|---|---|
| `fase_d_mixto.R`, `fase_d_mixto_out.txt` | Ronda de elección, 2000 réplicas, 64 escenarios: 2, 3, 4 y 6 unidades por grupo, 5 y 8 muestreos, correlación AR(1) 0,3 y 0,7, con y sin variación de pendientes entre unidades. |
| `fase_d_mixto_app.R`, `fase_d_mixto_app_out.txt` | Validación con `curves_analysis()` tal cual, 2000 réplicas, 24 escenarios: 3, 4 y 6 unidades por condición, tres condiciones, curvas rectas y de saturación, 0 % y 20 % de muestreos perdidos. |

## Ronda de elección

| Método | Grupo (nivel) | Grupo × tiempo (tendencia) |
|---|---|---|
| Solo nivel aleatorio + CAR1 | 0,024–0,058 | **0,055–0,22** (no usar) |
| Nivel y pendiente aleatorios + CAR1, gl de nlme | 0,037–0,060 | 0,038–0,126 (liberal) |
| El mismo, gl de las unidades (N unidades − N grupos) | 0,037–0,060 | 2 unidades: 0,001–0,023 (sin potencia); 3: ≤ 0,047; 4 y 6: 0,021–0,055 |
| Valor de cada unidad (media y pendiente por unidad, Welch) | 0,020–0,049 | 0,017–0,060 |

**Decisión:** nivel y pendiente aleatorios por unidad con CAR1, y las dos
pruebas con los grados de libertad de las unidades. Mínimo 3 unidades por
condición: con 2 se bloquea y se propone el valor de cada unidad. La potencia
es igual o algo mayor que la del valor de cada unidad, que se enseña al lado
y responde si el modelo no converge (no convergió en ≤ 5,8 % de las réplicas).

## Validación con la app

**Primera pasada:** con curvas rectas el modelo aguantó (error por familia,
Holm con tres pares, 0,034–0,051) y ganó potencia; con curvas de saturación
no detectó nada: error 0 y potencia 0–3 %, frente al 47–60 % del valor de
cada unidad. La recta deja un desajuste largo y correlacionado que la CAR1
toma por ruido, y los intervalos se hacen enormes.

**De ahí la comprobación de curvatura** (`curves_bend_p()`): el coeficiente
cuadrático de cada unidad, con una t frente a cero entre unidades. Con
p < 0,05 las curvas se doblan y la app responde con el valor de cada unidad
(y lo avisa). Se dispara en el 3–6 % de las réplicas con rectas y en el
99,9–100 % con saturación.

**Con la regla, lo que responde la app:**

| Curvas | Muestreos perdidos | Error (nivel) | Error (tendencia) | Potencia (3 / 4 / 6 unidades, tendencia) |
|---|---|---|---|---|
| Rectas | 0 % | 0,034–0,045 | 0,034–0,037 | 0,14 / 0,21 / 0,36 |
| Rectas | 20 % | 0,043–0,050 | 0,038–0,040 | 0,13 / 0,20 / 0,35 |
| Saturación | 0 % | 0,034–0,040 | 0,030–0,034 | 0,16 / 0,32 / 0,60 |
| Saturación | 20 % | 0,030–0,039 | 0,021–0,024 | 0,07 / 0,13 / 0,24 |

El modelo no dejó de converger en ninguna réplica; sin la CAR1, en el 0–1,3 %.
