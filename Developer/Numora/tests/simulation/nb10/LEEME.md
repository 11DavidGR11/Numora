# NB-10: un reactor con correlación alta entre muestreos (0,85–0,95)

Simulación de NB-10 (auditoría del 04-10-2026),
05-10-2026, cierre de Numora 2.0.0. Se ejecuta desde la raíz del repositorio:

```
Rscript Developer/Numora/tests/simulation/nb10/nb10_sim.R 1000 6   # 1000 réplicas; ~20 min con 6 núcleos
Rscript Developer/Numora/tests/simulation/nb10/nb10_sim.R          # 500 réplicas por defecto
```

Salidas: `nb10_sim_out.txt` y `nb10_sim.csv` (vuelta 2, la que vale);
`nb10_sim_r1_out.txt` es la vuelta 1, sin las reglas rU85/rU90 (mismas
semillas, mismos números en las columnas comunes). Semilla de cada
escenario: 20261005 + 7919 × escenario.

## El problema

La fase A (`../fase_a/`) validó el GLS con CAR1 y la correlación fijada en
el límite superior de su perfil al 75 % con una correlación entre muestreos
seguidos de 0 a 0,8. La app da p hasta 0,95 (`REACTOR_RHO_MAX`); entre 0,85
y 0,95 no estaba comprobado. La propuesta era pasar al perfil del 90 %
cuando la correlación estimada fuera ≥ 0,85.

## Escenarios

Dos etapas de 6, 8, 12 o 20 muestreos, cada 3 días o irregulares (1 a 5
días), AR(1) en tiempo continuo con correlación de 0,6, 0,8, 0,85, 0,9 y
0,95 entre muestreos separados 3 días; sin efecto, y con 1 DE de diferencia
para la potencia. Se comparan, con `reactor_analysis()`:

- **p75**: el perfil del 75 % siempre (lo que hay);
- **p90**: el del 90 % siempre;
- **regla**: el 90 % si la correlación estimada es ≥ 0,85 (la propuesta);
- **rU85 / rU90**: el 90 % si la correlación usada con el 75 % (el límite
  superior de su perfil) es ≥ 0,85 / 0,90.

Un contraste sin p (correlación estimada > 0,95, sin convergencia) cuenta
como «no rechaza».

## Resultados (1000 réplicas; de 0,036 a 0,064 es compatible con 0,05)

| | p75 | p90 | regla | rU85 | rU90 |
|---|---|---|---|---|---|
| Tipo I, correlación 0,6–0,8 | 0,025–0,049 | 0,008–0,022 | 0,025–0,049 | 0,023–0,048 | 0,023–0,049 |
| Tipo I, correlación 0,85–0,95 | 0,032–0,062 | 0,011–0,033 | 0,032–0,062 | 0,029–0,060 | 0,032–0,061 |
| Potencia (1 DE), 12–20 muestreos | 0,112–0,210 | 0,053–0,139 | 0,112–0,208 | 0,102–0,201 | 0,109–0,202 |

Cobertura del IC (sobre las réplicas con p) con p75: 0,90–0,96 de 0,85 a
0,95 (0,93–0,98 hasta 0,8). Sin p: del 13 al 41 % de las réplicas de 0,85 a
0,95.

## Qué se eligió

**Se mantiene el perfil del 75 % en todo el rango** y no se añade la regla:

- La regla da exactamente lo mismo que p75 (máximo 0,062 en los dos). Los
  rechazos de más vienen de las muestras en que la correlación se
  subestima (< 0,85), justo las que una regla sobre la estimación no ve; con
  la correlación usada (rU85/rU90) tampoco se gana nada apreciable.
- El 90 % siempre baja el tipo I a 0,011–0,033 pero vuelve a quitar casi la
  mitad de la potencia (p. ej., 0,137 → 0,075 con 12 muestreos y 0,85).
- Con p75 el error de tipo I de 0,85 a 0,95 queda en 0,032–0,062, dentro del
  error de Monte Carlo de 0,05 con 1000 réplicas (3 de 20 escenarios por
  encima de 0,055, todos con 8 o 12 muestreos).

El rango validado pasa a ser de 0 a 0,95 (el texto de métodos,
`rx_meth_model`, lo dice). El argumento `phi_level` de `reactor_analysis()`
y la columna `Phi_level` de la tabla del modelo quedan para las
simulaciones y para dejar constancia del nivel usado.

## Lo que queda

- Con 0,95 la cobertura de los IC baja a 0,90–0,93: los intervalos de un
  reactor muy autocorrelacionado son algo optimistas.
- Solo se probaron dos etapas.
