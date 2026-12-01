# N7: el coste de Welch y la diferencia mínima detectable (Numora 2.4.0)

Simulación con la que se comprobó el arreglo de pendiente N7. Se
ejecuta desde cualquier carpeta (12 núcleos, unos 10 s):

```
Rscript Developer/Numora/tests/simulation/n7/n7_sim.R
```

Salida: `n7_sim_out.txt` (20 000 réplicas por fila; dos grupos de n con la
misma DE, α = 0,05 con m = 1 o α/3 con m = 3).

## Qué cambió

- La tabla de planificación calculaba la diferencia mínima detectable con la
  t no central y los grados de libertad esperados, 2 (n − 1): es la potencia
  de la t de Student. Welch estima sus grados de libertad de las varianzas
  (con 3 + 3, entre 2 y 4) y, a esa diferencia, su potencia real es menor:
  0,696 con 3 + 3 (0,620 con α/3), 0,753 con 4 + 4, 0,794 con 10 + 10.
- Ahora se usa la potencia exacta de Welch con grupos iguales y la misma DE
  (`welch_power_equal()`, `stats_control.R`): la t es una t no central con
  2 (n − 1) gl y los gl de Welch dependen solo de B = W₁/(W₁ + W₂) ~
  Beta((n − 1)/2, (n − 1)/2), independiente del denominador; la potencia es
  una integral en B. La columna `pow_exact_formula_at_plugin` coincide con la
  simulación, y a la diferencia nueva (`mde_exact`) Welch llega al 0,80
  (`pow_welch_at_exact`, 0,796–0,803).
- Con 3 + 3 la diferencia pasa de 3,07 a 3,51 DE (un 14 % más); con α/3, de
  4,18 a 5,24. Desde 8 por grupo apenas cambia.
- Con dos grupos, la planificación usa además el α de la familia de
  respuestas (Bonferroni, α/m; también con Benjamini-Hochberg, cuyo nivel en
  el ensayo siguiente nunca baja de α/m).
- El texto de la prueba global (`explain.R`, «global_test») ya no dice que
  Welch «pierde muy poca eficiencia»: da el coste (S17 y S18 de
  `results/validate_engine_1000reps.txt`: 0,254 frente a 0,377 y 0,749
  frente a 0,913) y por qué sigue por defecto (S04: la t de Student rechaza
  una H0 cierta el 19,2 % de las veces; Welch, el 3,6 %).

Pruebas: `Developer/Numora/tests/testthat/test-welch-power.R`.
