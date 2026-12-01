# Tanda 2b (N19): calibración de ANCOVA, regresión múltiple y tres factores

Tres simulaciones, una por análisis. Cada una llama a la función de la app
tal cual (`ancova_analysis()`, `regression_analysis()`, `threeway_anova()`).
Se hacen 4000 réplicas por escenario, repartidas en 8 trozos por escenario
con `parallel::makeCluster(24)`. Se ejecutan desde la raíz del repositorio:

    Rscript Developer/Numora/tests/simulation/tanda2b/sim_ancova.R      # 1,6 min
    Rscript Developer/Numora/tests/simulation/tanda2b/sim_regression.R  # 0,4 min
    Rscript Developer/Numora/tests/simulation/tanda2b/sim_threeway.R    # 1,2 min

Las salidas completas están en `*_out.txt`. Con 4000 réplicas, una tasa entre
0,043 y 0,057 es compatible con 0,05.

## ANCOVA (`sim_ancova_out.txt`)

Los datos son normales y no hay efecto del grupo; la covariable tiene
pendiente común.

| Escenario | F tipo II (app) | F con HC3 | FWER (Holm) | Cobertura simultánea | Paralelismo |
|---|---|---|---|---|---|
| n = 4, 6 o 10 iguales | 0,047–0,050 | 0,039–0,043 | 0,038–0,040 | 0,960–0,962 | 0,049–0,052 |
| Covariable desequilibrada (1 DE) | 0,051 | 0,043 | 0,043 | 0,957 | 0,044 |
| n 4-6-10, varianzas iguales | 0,050 | 0,053 | 0,039 | 0,961 | 0,049 |
| n = 6, DE 3 en un grupo | 0,071 | 0,042 | 0,059 | 0,941 | 0,085 |
| n 4-6-10, DE 3 en el de 4 | **0,179** | 0,072 | **0,167** | **0,833** | 0,222 |
| n 4-6-10, DE 3 en el de 10 | 0,026 | 0,041 | 0,018 | 0,982 | 0,019 |
| Dos covariables | 0,051 | 0,036 | 0,043 | 0,957 | 0,041 |
| Dos factores 3×2 | 0,051 | **0,096** | 0,044 | 0,956 | 0,051 |
| Potencia, efecto de 1 DE, n = 6 / 10 | 0,32 / 0,56 | 0,27 / 0,51 | 0,29 / 0,52 | 0,96 / 0,95 | 0,05 |

- Con varianzas iguales, la F clásica de tipo II está calibrada. HC3 es
  conservador con grupos iguales y se infla con dos factores (0,096), como ya
  vio la simulación n2. Por eso la app usa la F clásica.
- El caso malo conocido es que el grupo pequeño sea el más variable (como en
  el ANOVA clásico): 0,18. La app avisa con `t2b_anc_hetero` (Levene p < α
  o cociente de varianzas > 4); en ese escenario el cociente esperado es 9.
  Queda como pendiente (abajo).
- La prueba de paralelismo está calibrada con varianzas iguales.

## Regresión múltiple (`sim_regression_out.txt`)

| Escenario | Tipo I de x2 | Ajustada (Holm, 3 términos) | Cobertura x1 (app) | Cobertura x1, IC 95 % | Cobertura estandarizada | VIF > 5 |
|---|---|---|---|---|---|---|
| n = 12, 20, 40, independientes | 0,048–0,051 | 0,030–0,043 | 0,984–0,987 | 0,946–0,953 | 0,993–0,996 | 0,000–0,002 |
| n = 20, ρ = 0,8 | 0,053 | 0,029 | 0,980 | 0,946 | 0,984 | 0,445 |
| n = 20 / 40, ρ = 0,95 | 0,050 / 0,054 | 0,018 / 0,021 | 0,982 / 0,983 | 0,950 / 0,952 | 0,983 / 0,984 | 1,000 |
| n = 18, con un factor de 3 niveles | 0,051 | 0,020 | 0,988 | 0,953 | 0,994 | 0,000 |
| n = 20 / 40, heterocedástico | 0,053 / 0,046 | 0,029 / 0,035 | 0,910 / 0,899 | 0,824 / 0,824 | 0,960 / 0,958 | 0,000 |

- La prueba t/F de cada término está calibrada, también con colinealidad
  fuerte. La colinealidad no infla el error, sino que ensancha los
  intervalos; el VIF lo señala.
- Los intervalos de la app (nivel de Bonferroni de la familia) cubren al menos
  1 − α/m. Los estandarizados se condicionan a las DE de la muestra y son
  aproximados (conservadores).
- Con heterocedasticidad (DE proporcional a x1), la cobertura de x1 cae. La
  app lo avisa con la prueba de Cook-Weisberg (`t2b_reg_hetero`).

## Tres factores (`sim_threeway_out.txt`)

Los datos son normales y no hay ningún efecto. Para cada escenario se da el
intervalo del error de tipo I en los siete términos.

| Escenario | Prueba | App | F clásica | FWER de A | Cobertura de A |
|---|---|---|---|---|---|
| 2×2×2 con 3 / 5 por celda | WJ 100 % | 0,034–0,041 / 0,039–0,052 | 0,046–0,054 / 0,041–0,057 | 0,036 / 0,048 | 0,964 / 0,952 |
| 3×2×2 y 3×3×2, 3 por celda | WJ 100 % | 0,028–0,047 | 0,045–0,053 | 0,027–0,030 | 0,970–0,973 |
| 2×2×2, 2 por celda | F clásica | 0,044–0,056 | igual | 0,019 | 0,981 |
| 2×2×2 y 3×2×2, 1 por celda (sin la triple) | F clásica | 0,045–0,058 | igual | 0,036–0,046 | 0,954–0,964 |
| 2×2×2, 2–5 desequilibrado | WJ 100 % | 0,037–0,048 | 0,046–0,055 | 0,041 | 0,959 |
| 2×2×2, 3 o 6 por celda, DE 3 en una celda | WJ 100 % | 0,043–0,052 | **0,054–0,072** | 0,043–0,045 | 0,955–0,957 |
| 3×2×2, 3 por celda, DE 3 en una celda | WJ 100 % | 0,035–0,049 | **0,062–0,070** | 0,030 | 0,970 |

- Welch-James controla el error cuando una celda es más variable (la F
  clásica llega a 0,07), a costa de ser algo conservador con 3 por celda.
- La F clásica, que la app usa cuando hay celdas de 1 o 2 unidades, está
  calibrada con varianzas iguales.
- Las comparaciones de medias marginales (Holm dentro del factor, IC de
  Bonferroni) mantienen el FWER ≤ 0,05 y la cobertura ≥ 0,95.

## Pendiente

ANCOVA con varianzas desiguales y grupos desiguales: si el grupo pequeño es
el más variable, la F clásica da falsos positivos y HC3 se queda en 0,07. La
app avisa, pero no corrige. Hay dos opciones:

- una ANCOVA de Welch-James con covariable;
- errores HC4 o de arranque salvaje, que habría que calibrar aquí antes de
  adoptarlos.
