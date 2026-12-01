# N13: Welch y Games-Howell con un grupo muy pequeño (Numora 2.6.0)

Simulación con la que se decidió cuándo avisar de pendiente N13.
La validación de la 2.4.0 (S21, S22) vio un error de tipo I de 0,07–0,08 con
n 3/5/8/12, también con varianzas iguales. Se ejecuta desde la raíz del
repositorio (usa `parallel`):

```
Rscript Developer/Numora/tests/simulation/n13/n13_sim.R
```

Salida: `n13_sim_out.txt`. Datos normales, sin efecto, 20 000 réplicas por
diseño (error de Monte Carlo 0,0015: de 0,047 a 0,053 es compatible con 0,05).
Dos patrones de DE: iguales, y el grupo pequeño con el doble de DE (el de S22).
Columnas:

- `global`: la prueba global de la app (`oneway.test(var.equal = FALSE)`, o
  la t de Welch con dos grupos);
- `gh_fwer`: el error de familia de Games-Howell con todos los pares;
- `ctl_fwer`: Welch + Holm frente al primer grupo (familia de control).

## Resultado (α = 0,05)

| Diseño | DE iguales | Grupo pequeño con más DE |
|---|---|---|
| 3/3/3, 3/4/4, 3/5/5 | 0,040–0,049 | 0,044–0,065 |
| 3/3/6, 3/6/6, 3/6/6/6 (razón 2) | 0,047–0,060 (GH hasta 0,063) | 0,057–0,072 |
| 3/8/8, 3/6/9, 3/12/12, 3/5/8/12, 3/3/12/12 | 0,059–0,075 (GH hasta 0,088) | 0,071–0,083 (GH hasta 0,090) |
| 2/6/6 | 0,086 | 0,114 |
| Dos grupos 3/6 | 0,053 | 0,066 |
| Dos grupos 3/12 | 0,068 | 0,073 |
| Grupo menor de 4 o 5 (4/4/8 … 5/10/15) | 0,052–0,057 | 0,059–0,064 |
| Welch + Holm frente al control | ≤ 0,063 | ≤ 0,064 (2/6/6: 0,10) |

El exceso viene de la aproximación de Welch (los grados de libertad con un
grupo de 2–3 valores), no del código: sube con la razón entre el grupo mayor y
el menor y con la DE del grupo pequeño, y casi desaparece cuando el grupo
menor tiene 4 o más valores.

## Decisión

Aviso (nota en Resultados, frase en métodos y motivo de confianza «moderada»),
sin cambiar la prueba, cuando se comparan **medias** (Welch, Games-Howell) y

- el grupo menor tiene **2 o 3** valores, y
- el mayor es **al menos el doble** (con 3 o más grupos) o **al menos el
  cuádruple** (con dos grupos: 3/6 queda en 0,053).

Código: `WELCH_SMALL_N` y `welch_small_group_risk()` en
`Numora/R/stats_design.R`; nota `note_welch_small_group`. Pruebas:
`tests/testthat/test-v26.R`.
