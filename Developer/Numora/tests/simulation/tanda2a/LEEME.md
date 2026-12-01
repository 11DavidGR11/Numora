# Tanda 2a: recuentos, categorías y curvas no lineales (N17 y N18)

Simulaciones de calibración de `Numora/R/stats_categorical.R` y
`Numora/R/stats_nonlinear.R`. Todas llaman a las funciones de la app tal cual
(`sim_comun.R` carga Numora en cada proceso) y reparten los escenarios entre
núcleos con `parallel::makeCluster` (`--cores=N`, por defecto todos menos 2).

```
Rscript Developer/Numora/tests/simulation/tanda2a/sim_glm.R [--reps=3000] [--cores=N]
Rscript Developer/Numora/tests/simulation/tanda2a/sim_categorical.R [--reps=4000]
Rscript Developer/Numora/tests/simulation/tanda2a/sim_nonlinear.R [--reps=1000]
```

`Developer/Numora/herramientas/make_examples_t2a.R` rehace los tres CSV de
ejemplo de la tanda (`Numora/ejemplos/`).

## Ficheros

| Fichero | Qué |
|---|---|
| `sim_glm.R`, `sim_glm_out.txt`, `sim_glm.csv` | Modelos binomial y de Poisson: elección de la regla de dispersión (`GLM_DISPERSION_RULE`). |
| `sim_categorical.R`, `sim_categorical_out.txt`, `sim_categorical.csv`, `sim_categorical_cobertura.csv` | Tablas de contingencia (χ² o Fisher) y cobertura de los IC de proporciones. |
| `sim_nonlinear.R`, `sim_nonlinear_out.txt`, `sim_nonlinear_*.csv` | 4PL, Monod y Gompertz en dos etapas. |

## Resultados

### Regla de dispersión (`sim_glm.R`, 3000 réplicas, error MC 0,004)

Tres condiciones con 3, 4 o 6 unidades; datos binomiales (20 ensayos) o
beta-binomiales (ρ = 0,05 y 0,2), de Poisson o binomiales negativos (size 20
y 5). Bajo la nula:

| Regla | Error global máx. | Cobertura IC 95 % mín. |
|---|---|---|
| `none` (modelo sin dispersión) | 0,554 | 0,612 |
| `test` (cuasi solo si la prueba de Pearson da p < 0,05) | 0,150 | 0,904 |
| **`floor`** (cuasi siempre, dispersión ≥ 1) | **0,055** | **0,948** |

Se eligió `floor`: el error global queda en 0,004–0,055 y el FWER de los
pares (Holm) ≤ 0,035 en los 18 escenarios. Precio: es conservadora cuando
los datos son de verdad binomiales o de Poisson con 3–4 unidades por
condición (error global 0,004–0,017).

### Tablas de contingencia (`sim_categorical.R`, 4000 réplicas, error MC 0,0034)

- Error de tipo I global (χ², o Fisher si alguna esperada < 5): ≤ 0,059
  (n = 40, p = 0,5, dos categorías, solo χ²: ligeramente liberal, como se
  conoce del χ²); con pocas unidades Fisher responde casi siempre y es
  conservador (0,001–0,04). FWER de los pares ≤ 0,053.
- Cobertura del IC 95 % de la diferencia de proporciones: Newcombe ≥ 0,939
  en todos los escenarios; Wald, como referencia, baja a 0,80 con n = 5.
  Wilson de una proporción ≥ 0,91 (n = 5, p = 0,1; su conocida oscilación);
  razón de riesgos (Katz) y de odds (Woolf con Haldane) ≥ 0,95.

### Curvas no lineales (`sim_nonlinear.R`, 1000 réplicas, error MC 0,007)

- **4PL** (7 dosis de 0 a 16, 2 o 3 réplicas, EC50 = 2, pendiente 1 o 2,
  ruido 3 u 8): convergencia ≥ 0,987; cobertura del IC 95 % de la EC50
  0,945–0,965; error de tipo I de la prueba F de EC50 iguales 0,040–0,057;
  cobertura del IC de la razón de EC50 0,944–0,988. Con pendiente 1 y ruido
  alto el plateau inferior no se alcanza en las dosis ensayadas y el perfil
  deja abierto el extremo superior en el 16–34 % de los casos: esos
  intervalos se muestran abiertos («[1,8; ∞)») y se avisa. Contarlos como
  fallos (primera versión de la simulación) daba una cobertura falsa de
  0,64.
- **Monod** (7 sustratos, μmax = 0,8, Ks = 2): convergencia 1; cobertura
  0,950–0,954; tipo I de la prueba F de μmax iguales 0,055–0,058.
- **Gompertz** (3, 4 o 6 botellas por condición, 9 muestreos): todas las
  botellas ajustadas; error de tipo I de cada contraste (P, Rm, λ, Welch)
  0,021–0,057.

## Decisiones

- `GLM_DISPERSION_RULE = "floor"` (arriba).
- En Gompertz cada parámetro (P, Rm, λ) es su propia pregunta y su propia
  familia, como el nivel y la tendencia de las curvas lineales: el error de
  cada contraste está en 0,02–0,06, pero la probabilidad de que alguno de los
  tres salga significativo sin diferencia real llega a 0,08–0,14. Queda
  dicho aquí y en el borrador del CHANGELOG; corregir entre los tres es una
  decisión pendiente.
