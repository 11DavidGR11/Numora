# N8, parte estadística (Numora 2.4.0)

Simulación con la que se decidieron y comprobaron los arreglos estadísticos de
pendiente N8 (los textos de N8 son de otro bloque:
`test-n8-textos.R`). Se ejecuta desde la raíz del repositorio con 12 núcleos:

```
Rscript Developer/Numora/tests/simulation/n8/n8_sim.R   # ~1 min
```

Salida: `n8_sim_out.txt`. El «antes» es el código anterior a N8, copiado tal
cual en `antes/` (`stats_robust`, `stats_effectsize`, `stats_assumptions`) y
cargado en un entorno aparte; el «ahora» es `Numora/R`. Pruebas:
`tests/testthat/test-n8-estadistica.R`.

## A. IC de Hodges-Lehmann con empates

**Antes.** El IC eran los estadísticos de orden de Bauer para datos sin
empates, cerrados, y la p era la de la prueba con empates. Con empates los dos
no casaban: con 11 + 11 valores enteros el IC [0; 3] y p = 0,017 («incluye el
cero» con p < α); con 200 + 150, [0; 1] y p = 0,0008. La cobertura era 0,99–1,00
en lugar de 0,95.

**Ahora.** Con empates, el IC es el conjunto de desplazamientos δ que la
**misma prueba** que da la p (exacta con empates por debajo de 50 unidades por
grupo, normal con corrección por empates desde ahí) no rechaza. p(δ) es
escalonada: cambia en las diferencias por pares y es constante entre ellas.
Por eso un límite puede quedar **abierto**: «(0; 3]» contiene todo lo que hay
por encima de 0 hasta 3, pero no el 0. En δ = 0 se usa la p ya informada, de
modo que el IC excluye el 0 exactamente cuando p < α. El nivel es el pedido,
y la cobertura es al menos ese nivel (la prueba es exacta condicionada a los
empates). Sin empates no cambia nada.

Cuando hay muchos empates y las formas difieren, la prueba puede rechazar
**todos** los desplazamientos, también el cero. Entonces no se da IC y una
nota lo explica (`note_hl_ties_empty`). Pasa en el 4,85 % de las réplicas con
0:2 y 200 + 150: son justo las réplicas con p < 0,05.

| Escenario (2000 réplicas) | cobertura antes | IC y p discrepan, antes | cobertura ahora | discrepan, ahora |
|---|---|---|---|---|
| 0:4, 8+8, δ=0 | 0,992 | 3,0 % | 0,962 | 0 |
| 0:4, 11+11, δ=0 | 0,995 | 4,6 % | 0,950 | 0 |
| 0:4, 11+11, δ=1 | 0,995 | 19,3 % | 0,950 | 0 |
| 0:2, 10+12, δ=0 | 0,998 | 2,9 % | 0,969 | 0 |
| 0:2, 15+15, δ=1 | 0,999 | 49,5 % | 0,956 | 0 |
| normal redondeada, 12+12, δ=0 | 0,996 | 3,7 % | 0,959 | 0 |
| normal redondeada, 12+12, δ=1 | 0,996 | 28,4 % | 0,959 | 0 |
| 0:4, 60+60, δ=0 (asintótico) | 1,000 | 4,7 % | 0,953 | 0 |
| 0:2, 200+150, δ=0 (asintótico) | 1,000 | 4,9 % | 0,952 (4,9 % sin IC) | 0 |

Los IC de ahora son a la vez más cortos (o iguales) y coherentes con la p. La
tabla escribe los límites abiertos con paréntesis; la frase de interpretación
y los pares los leen como excluidos, y lo dicen.

## B. ε² de rangos

**Antes.** H/(N − 1) tiene sesgo al alza: sin efecto, E[H] = k − 1, así que
su media es (k − 1)/(N − 1), 0,25 con tres grupos de tres. La etiqueta de
magnitud (umbrales de η²) lo llamaba «grande» el 64 % de las veces.

**Ahora.** ε² = (H − (k − 1))/(N − k), la versión en rangos del R² ajustado
(el ε² de Kelley sobre los rangos), truncada en 0 como ω². Sin truncar es
insesgado sin efecto; truncado deja un pequeño sesgo positivo cerca de cero.
Ya **no lleva etiqueta de magnitud**: con tan pocas unidades nada permite
llamarlo pequeño o grande.

| k = 3, n por grupo, δ (4000 réplicas) | media antes | «grande» antes | media ahora | media sin truncar |
|---|---|---|---|---|
| 3, sin efecto | 0,250 | 63,7 % | 0,111 | 0,000 |
| 5, sin efecto | 0,146 | 39,7 % | 0,061 | 0,004 |
| 10, sin efecto | 0,070 | 13,2 % | 0,027 | 0,001 |
| 3, δ = 1,5 | 0,489 | 92,2 % | 0,346 | 0,318 |
| 10, δ = 1 | 0,232 | 73,0 % | 0,179 | 0,176 |

## C. Probabilidad de superioridad con muy pocas unidades

**Antes.** Con 3 + 3 y sin efecto, el IC de Newcombe cubría 0,5 solo el 90 %
de las veces. La separación completa (PS = 0 o 1) sale el 10 % de las veces, y
su IC excluye 0,5 aunque la prueba exacta no puede rechazar: su p mínima es 0,1.

**Ahora.** Si la prueba de Mann-Whitney que da la p no rechaza, el IC se
amplía hasta 0,5, y una nota lo dice (`note_ps_widened`). El IC nunca afirma
un sentido que la prueba no respalda. Contiene el de Newcombe, así que no
cubre menos en ningún sitio. En 0,5 cubre al menos el nivel pedido, porque la
prueba es exacta. Desde unas 6 + 6 unidades casi nunca cambia nada. Se
descartó un IC exacto por permutación porque solo corrige el problema en 0,5
y es mucho más caro.

| n, θ (10000 réplicas) | cobertura antes | cobertura ahora |
|---|---|---|
| 3+3, 0,5 | 0,899 | 1,000 |
| 3+4, 0,5 | 0,943 | 1,000 |
| 4+4, 0,5 | 0,944 | 0,971 |
| 5+5, 0,5 | 0,945 | 0,968 |
| 6+6, 0,5 | 0,958 | 0,958 |
| 10+10, 0,5 | 0,951 | 0,959 |
| 3+3, 0,76 | 0,940 | 0,940 |
| 3+3, 0,98 | 0,969 | 0,969 |
| 5+5, 0,86 | 0,949 | 0,949 |

## D. Shapiro-Wilk y Q-Q de los residuos

**Antes.** Shapiro-Wilk se hacía sobre los residuos brutos agrupados. Con
grupos normales de DE distintas, la mezcla no es normal: con DE 1/3/5 rechazaba
el 34 % (10 por grupo) y el 63 % (20 por grupo). Con 3 por grupo rechazaba
menos del 5 %, porque tres residuos de un grupo suman cero.

**Ahora.** Se usan los residuos **estandarizados dentro de cada grupo**:
(y − media)/DE del grupo, sin los grupos de menos de 3 o sin variación. Esos
residuos no son independientes, así que su W no sigue la tabla de Shapiro-Wilk
cuando los grupos son pequeños (con 3 por grupo, la p usual rechazaba el 16 %).
Por eso:

- si algún grupo tiene menos de 10 unidades, la p sale de Monte Carlo: 1999
  simulaciones normales con los mismos tamaños de grupo, con la semilla fija
  y en caché por tamaños. Es exacta, porque los residuos estandarizados no
  dependen de las medias ni de las DE.
- desde 10 por grupo se usa la p usual.

El Q-Q muestra esos mismos residuos. Se descartó estudentizar externamente y
pasar a la escala normal: rechazaba del 8 al 11 %.

| n por grupo × grupos, DE (3000 réplicas) | rechazos antes | rechazos ahora |
|---|---|---|
| 3 × 3, 1/1/1 | 2,5 % | 4,7 % |
| 3 × 3, 1/3/5 | 2,4 % | 4,7 % |
| 4 × 3, 1/3/5 | 10,5 % | 4,3 % |
| 5 × 3, 1/3/5 | 15,0 % | 5,4 % |
| 6 × 3, 1/3/5 | 18,6 % | 4,6 % |
| 10 × 3, 1/1/1 | 4,6 % | 5,0 % |
| 10 × 3, 1/3/5 | 34,1 % | 5,0 % |
| 20 × 3, 1/3/5 | 63,1 % | 3,3 % |
| 3 × 2, 1/10 | 0,0 % | 4,8 % |
| 3 × 6, 1/1/1 | 2,3 % | 5,3 % |
| potencia, lognormal 5 × 3 | 55,7 % | 44,6 % |
| potencia, lognormal 10 × 3 | 94,7 % | 93,3 % |
| potencia, lognormal 10 × 3, DE 1/3/5 | 92,5 % | 93,3 % |

Con 5 por grupo se pierde algo de potencia: es el precio de no confundir DE
distintas con falta de normalidad. Shapiro-Wilk sigue siendo informativo; no
elige la prueba.

## E. Valores censurados (< LD) con un límite común

**Antes.** Un valor censurado bloqueaba su columna, salvo que el usuario lo
declarase ausente. Pero son los valores más bajos: al quitarlos, las pruebas
pierden casi toda la información que llevan.

**Ahora.** Hay una opción en el paso 2 para analizarlos por rangos como un
**empate por debajo de todos los valores medidos** (Helsel, 2012, cap. 9). Es
exacto para Mann-Whitney y Kruskal-Wallis, la probabilidad de superioridad y
ε², porque solo usan el orden. Las condiciones son:

- un LD común a toda la columna;
- ningún valor medido por debajo del LD;
- el estimando «Rangos»;
- un valor por unidad (sin promediar réplicas);
- ningún modelo de dos factores.

«< LD» y «n.d.», sin límite escrito, se aceptan con un aviso: se supone un
límite común. Con LD distintos, valores «>» o una mezcla de límites escritos y
no escritos, la columna sigue bloqueada y el mensaje dice por qué. Kaplan-Meier
y ROS quedan fuera: hacen falta paquetes que Numora no tiene.

Lo que necesita el valor queda en blanco con una nota:

- el desplazamiento de Hodges-Lehmann y su IC en los contrastes con grupos que
  tienen censurados;
- las medias, las DE y los mínimos de esos grupos;
- la mediana si la mitad o más de los valores del grupo son censurados;
- el análisis robusto, los diagnósticos y la planificación.

Los gráficos dibujan esos valores en el límite, y la nota lo dice.

| n por grupo, cuantil del LD, δ (3000 réplicas) | p < 0,05 declarándolos ausentes (antes) | como empate (ahora) |
|---|---|---|
| 8, 0,3, sin efecto | 4,0 % | 5,1 % |
| 8, 0,5, sin efecto | 2,3 % | 4,3 % |
| 15, 0,3, sin efecto | 5,0 % | 5,6 % |
| 8, 0,3, δ = 1,2 | 31,2 % | 55,1 % |
| 8, 0,5, δ = 1,2 | 17,7 % | 53,1 % |
| 15, 0,3, δ = 1 | 43,5 % | 71,7 % |

El error de tipo I se mantiene en el nivel, y la potencia llega a triplicarse.

## Lo que queda

- Los escenarios de sensibilidad se recalculan con los valores sustituidos. Sus
  p de rangos valen, pero la columna de estimaciones de Hodges-Lehmann de esos
  escenarios no se deja en blanco.
- El diagnóstico de independencia serial también se calcula con los valores
  sustituidos.
