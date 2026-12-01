# N5: con dos grupos y varias respuestas, el IC con el mismo ajuste que la p (Numora 2.4.0)

Simulación con la que se comprobó el arreglo de pendiente N5. Se
ejecuta desde la raíz del repositorio y reparte las réplicas entre 24 núcleos:

```
Rscript Developer/Numora/tests/simulation/n5/n5_sim.R   # ~6 min
```

Salida: `n5_sim_out.txt`.

## Qué cambió

Con dos grupos, la diferencia es la respuesta que la familia corrige. Hasta
N4 su p se corregía (Holm en las familias primaria y secundaria,
Benjamini-Hochberg en la exploratoria) pero su IC, y el de d_av, eran los
individuales del 95 %. La frase de interpretación leía ese IC y las letras,
la p corregida: con los datos de demostración, `measurement_1` daba 7,3
[1,4; 13,2], p = 0,017, corregida 0,051 (Holm, m = 3), «el IC excluye el
cero» y letras «a a».

| Corrección de la familia | IC de la diferencia y del tamaño del efecto |
|---|---|
| Holm | nivel de Bonferroni 1 − α/m |
| Bonferroni | nivel de Bonferroni 1 − α/m |
| Benjamini-Hochberg | ajustado a la FCR (Benjamini y Yekutieli, 2005): 1 − R·α/m, con R respuestas seleccionadas (Bonferroni si no se selecciona ninguna) |
| familia de una, o «sin corrección» | 95 % |

- Con Bonferroni y con Benjamini-Hochberg el IC excluye el 0 **exactamente**
  cuando la p corregida es < α (con Welch y Yuen, que invierten la prueba):
  BH selecciona justo las respuestas con p ≤ R·α/m.
- Holm no tiene IC propio (Strassburger y Bretz, 2008). Un IC de Bonferroni
  sin el 0 implica p de Holm < α; lo contrario no: una respuesta puede salir
  significativa por Holm con el 0 dentro. La frase de interpretación lo avisa
  en ese caso; las letras siguen a la p corregida.
- La tabla global y la tarjeta dicen el nivel: «7,3 [−0,02; 14,6] (IC 98,3 %
  Bonferroni)». Un límite que redondea a cero conserva su signo (antes
  «−0,0»).
- Frente al control con dos grupos: el cambio porcentual y la diferencia van
  al mismo nivel, con la p de la familia.
- Con tres grupos o más no cambia nada: la familia corrige la prueba global;
  los pares llevan la corrección de su método dentro de la respuesta y no se
  ajustan entre respuestas (con «Solo si la prueba global es significativa»,
  la p corregida de la global hace de filtro). Lo dicen la ayuda y los
  métodos.

## Escenarios y resultados (`n5_sim_out.txt`)

Tres respuestas, dos grupos de n, datos normales con DE 1; δ = diferencia
verdadera de cada respuesta. 2400 réplicas por escenario (7200 respuestas).
«Antes» = t de Welch y d_av al 95 %; «ahora» = `analyse_family()`.

- **IC sin 0, n.s.**: el IC excluye el 0 y la p corregida ≥ 0,05 (lo que
  pedía N5).
- **Sig. con 0**: p corregida < 0,05 y el IC incluye el 0 (solo posible con
  Holm).
- **Cob. simultánea**: las tres respuestas cubren su δ a la vez.
- **FCR**: proporción media de IC que no cubren entre las respuestas cuyo IC
  excluye el 0 (Benjamini y Yekutieli; debe quedar ≤ 0,05 con BH).

| n | δ | Familia | Sig. | IC sin 0, n.s. antes → ahora | IC de d_av sin 0, n.s. antes → ahora | Sig. con 0 ahora | Cob. simultánea antes → ahora | FCR antes → ahora |
|---|---|---|---|---|---|---|---|---|
| 3 + 3 | 1,5 / 1 / 0 | Holm | 304 | **560 de 864 (65 %) → 0** | 560 → 0 | 8 | 0,889 → 0,969 | 0,073 → 0,020 |
| 3 + 3 | 0 / 0 / 0 | Holm | 74 | 197 de 271 → 0 | 197 → 0 | 0 | 0,889 → 0,969 | 0,111 → 0,031 |
| 27 + 27 | 0,6 / 0,3 / 0 | Holm | 1359 | **673 de 2032 (33 %) → 0** | 673 → 0 | 72 | 0,861 → 0,950 | 0,075 → 0,031 |
| 27 + 27 | 0 / 0 / 0 | Holm | 121 | 232 de 353 → 0 | 232 → 0 | 2 | 0,861 → 0,950 | 0,139 → 0,050 |
| 3 + 3 | 1,5 / 1 / 0 | BH | 346 | 518 de 864 → 0 | 518 → 0 | 0 | 0,889 → 0,965 | 0,073 → 0,020 |
| 27 + 27 | 0,6 / 0,3 / 0 | BH | 1440 | 592 de 2032 → 0 | 592 → 0 | 0 | 0,861 → 0,932 | 0,075 → 0,039 |

En los seis escenarios, ni una frase que diga «excluye el cero» con la p
corregida ≥ 0,05, ni una respuesta significativa con el 0 dentro sin aviso,
y las letras coinciden siempre con la p corregida.

Lectura:

- Antes, con 3 + 3, dos de cada tres IC que excluían el 0 tenían la p
  corregida ≥ 0,05 (la lista de pendientes daba el 59 % con otro reparto de efectos);
  con 27 + 27, uno de cada tres. Ahora, ninguno.
- Los «sig. con 0» (8, 72 y 2) son la diferencia entre Holm y Bonferroni:
  la segunda y la tercera hipótesis de Holm usan α/2 y α en lugar de α/3.
  Con BH, 0.
- Con Holm la cobertura simultánea pasa de 0,86-0,89 a 0,95-0,97. Con BH los
  IC no pretenden ser simultáneos (0,93-0,97); su criterio es la FCR, que
  queda en 0,020-0,039.

## Pruebas

`Developer/Numora/tests/testthat/test-family-ci.R`: el ejemplo de la
demostración (nivel, IC frente a `t.test` al 98,3 %, d_av, frase, letras
«a a», tabla y tarjeta en ES y EN); un caso significativo por Holm con el 0
dentro del IC de Bonferroni (frase con aviso, letras «b a») y que lo
contrario no pasa; la correspondencia exacta con Bonferroni y BH en 60
conjuntos de datos; familia de una y tres grupos sin cambios; medias
recortadas, rangos y el bloque frente al control; razón, métodos, ayuda,
referencias y registro de trazabilidad.
