# Fase A: las etapas de un solo reactor (Numora 2.7.0)

Simulación con la que se eligió el método de «Un solo reactor: describir sus
etapas» (`Numora/R/stats_reactor.R`). Plan: `Developer/Numora/PLAN_AMPLIACION.md`.

## Las series

Un reactor, etapas seguidas, muestreos en estado estacionario:
- **Muestreos:** cada 3 días, o con separación al azar entre 1 y 5 días.
- **Transición:** 10 días sin muestrear entre etapas.
- **Ruido:** autocorrelación de tiempo continuo, con ρ = la correlación entre
  dos muestreos separados 3 días.
- **Escenarios:**
  - ρ = 0; 0,3; 0,6 y 0,8;
  - 4 a 20 muestreos por etapa;
  - dos y tres etapas;
  - la misma varianza o el doble de DE en una etapa;
  - sin efecto, con 1 DE de efecto o con una deriva lenta sin efecto.

## Las tres rondas

| Fichero | Qué |
|---|---|
| `fase_a_sim.R`, `fase_a_ronda1.csv` | **Ronda 1**, 1000 réplicas: t ingenuo (muestreos como réplicas), GLS con la autocorrelación estimada (CAR1, varianza por etapa), el mismo con una varianza, con los grados de libertad del n efectivo, medias por lotes y Newey-West. `fase_a_resumen.R` saca las tablas. |
| `fase_a_perfil.R`, `fase_a_perfil.csv`, `fase_a_perfil_out.txt` | **Ronda 3**, 1000 réplicas, con las funciones de la app: el GLS con la autocorrelación fijada en el límite superior de su intervalo de verosimilitud perfilada al 50, 75 y 90 %. |
| `fase_a_app.R`, `fase_a_app.csv`, `fase_a_app_out.txt` | **Validación final**, 500 réplicas: `reactor_analysis()` tal cual, con sus reglas (mínimo de 6 muestreos por etapa, sin p si ρ > 0,95, Holm en la familia). |
| `fase_a_pocos.R`, `fase_a_pocos2.R` (`.csv`, `_out.txt`) | **Pocos muestreos** (04-11-2026), 400 réplicas: el mínimo bajado a 3, 4 y 5 (y 6 para comparar), con muestreos cada 1 a 5 días o cada 1 a 2. |
| `fase_a_pocos_app.R` (`.csv`, `_out.txt`) | **Validación del mínimo de 3**, 1000 réplicas: la app tal cual. |

La ronda 2 (el límite superior con `nlme::intervals()`) se paró: ese
intervalo no existe cuando la autocorrelación estimada es 0, y el perfil de la
ronda 3 la sustituye.

## Resultado

**Error de tipo I con dos etapas (objetivo 0,05), peor escenario**

| Método | ρ = 0 | ρ = 0,3 | ρ = 0,6 | ρ = 0,8 |
|---|---|---|---|---|
| t ingenuo | 0,05 | 0,18 | 0,36 | 0,56 |
| Newey-West | 0,21 | 0,34 | 0,44 | 0,56 |
| GLS, autocorrelación estimada | 0,05 | 0,10 | 0,16 | 0,26 |
| GLS, n efectivo | 0,05 | 0,08 | 0,13 | 0,20 |
| Medias por lotes | 0,05 | 0,07 | 0,10 | 0,17 |
| GLS, límite superior al 50 % | 0,04 | 0,05 | 0,07 | 0,09 |
| **GLS, límite superior al 75 %** | **0,03** | **0,03** | **0,04** | **0,047** |
| GLS, límite superior al 90 % | 0,01 | 0,01 | 0,02 | 0,03 |

(Ronda 1 con 4 a 20 muestreos; ronda 3 con 6 a 20.)

**Se elige el límite superior al 75 %**, desde 6 muestreos por etapa:
- **Dos etapas:** error de tipo I ≤ 0,047.
- **Tres etapas con Holm:** error por familia ≤ 0,043.
- **Cobertura del IC del 95 %:** ≥ 0,94.

**Potencia** con 1 DE de diferencia: entre 0,08 (6 muestreos, ρ = 0,6) y 0,39
(20 muestreos, ρ = 0,3). Con un solo reactor, una diferencia de una DE es
difícil de separar de la autocorrelación, y la app lo dice en los intervalos,
no lo esconde.

**Ningún método separa la etapa de una deriva lenta:** con la deriva sin
efecto de la etapa, todos dan «significativo» a veces. Por eso la app avisa
siempre de que la etapa va unida a su periodo de tiempo y mide la tendencia
dentro de cada etapa.

## Validación con la app (`fase_a_app_out.txt`)

`reactor_analysis()` tal cual: 76 escenarios con 500 réplicas, dos y tres
etapas, de 6 a 20 muestreos, ρ de 0 a 0,8 y la misma o el doble de DE en una
etapa.
- **Error de tipo I:** entre 0,004 y 0,058. 66 de los 68 escenarios sin
  efecto quedan en ≤ 0,05; los otros dos (0,052 y 0,058, ρ = 0,8 con 12
  muestreos) están dentro del error de Monte Carlo de 500 réplicas (±0,02).
- **Error por familia con tres etapas:** ≤ 0,03.
- **Cobertura de los intervalos que se dan:** ≥ 0,93.
- **Sin p** porque la correlación estimada pasa de 0,95, o porque el modelo
  no converge: casi nunca con ρ ≤ 0,3 y 12 muestreos o más, y entre el 14 y el
  29 % de las veces con ρ = 0,8 y 6 a 12 muestreos.
- **Potencia con 1 DE:** de 0,06 a 0,37.

## Pocos muestreos por etapa (04-11-2026)

Los estados estacionarios cortos se quedaban sin p (boceto de BioTracker
`BOCETOS_NUMORA_POCOS_MUESTREOS_04-11-2026.html`, decisión 1b). El mínimo de 6
salía de que la ronda 3 empezaba en 6. Las series, como arriba; la separación
«dense» (cada 1 a 2 días) es la de un reactor muestreado cada día o día y medio.

**Dos etapas, sin efecto, el peor de 16 escenarios** (`fase_a_pocos.R`, 400
réplicas, el mínimo bajado al de cada escenario):

| Muestreos | Tipo I | Cobertura | Sin p (media) | Potencia 1 DE | Potencia 2 DE |
|---|---|---|---|---|---|
| 3 | 0,030 | 0,965 | 17 % | 0,00–0,02 | 0,03–0,06 |
| 4 | 0,045 | 0,936 | 20 % | 0,04 | 0,09–0,12 |
| 5 | 0,065 | 0,909 | 18 % | 0,05–0,10 | 0,15–0,18 |
| 6 | 0,063 | 0,907 | 15 % | 0,06–0,07 | 0,16–0,18 |
| 8 | — | — | — | 0,07–0,08 | 0,24–0,27 |

Con menos muestreos el límite superior de la autocorrelación sube y el método
se vuelve más prudente. Lo más alto (5 y 6) sale con correlación 0,8 y
muestreos cada 1 a 2 días, que la ronda 3 no probó. El t ingenuo, en los
mismos escenarios: hasta 0,38–0,59.

**Se elige el mínimo de 3.** Validación con la app tal cual
(`fase_a_pocos_app.R`, 1000 réplicas, 57 escenarios):
- **Dos etapas:** error de tipo I ≤ 0,036 con 3 muestreos, ≤ 0,041 con 4 y
  ≤ 0,065 con 5; cobertura ≥ 0,954 con 3 y ≥ 0,940 con 4.
- **Tres etapas (Holm):** error por familia ≤ 0,032 con 3 en cada etapa;
  ≤ 0,077 con 3, 6 y 8, y ≤ 0,063 con 5, 4 y 7 (correlación 0,8).

**Límite conocido:** con tres etapas, muestreos cada 1 a 2 días y
correlación 0,8, el error por familia llega a 0,06–0,08, también con 6 y 8
muestreos (`fase_a_pocos2.R`: 0,075 con 6 y 0,065 con 8). Cada contraste por
separado, ≤ 0,043. Está en el README, en «¿Por qué?» y en el párrafo de
métodos.
