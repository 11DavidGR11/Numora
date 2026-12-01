# N3: d_av y g de Hedges, la J solo en la estimación (Numora 2.4.0)

Simulaciones con las que se corrigió el intervalo de d_av y de la g de Hedges
(pendiente N3) y se eligieron los grados de libertad de la J de
d_av. Se ejecutan desde la raíz del repositorio y reparten las réplicas entre
24 núcleos:

```
Rscript Developer/Numora/tests/simulation/n3/n3_candidatas.R   # ~5 s
Rscript Developer/Numora/tests/simulation/n3/n3_app.R          # ~20 s
```

| Guion | Qué mide | Salida |
|---|---|---|
| `n3_candidatas.R` | Sin código de Numora: sesgo de d_av sin corregir y con J a varios gl (n₁ + n₂ − 2, Welch, Satterthwaite de la media de las varianzas, el mismo con las varianzas verdaderas, y Satterthwaite con los momentos estimados sin sesgo, con y sin tope); cobertura del IC de d_av y de g con y sin J en los límites | `n3_candidatas_out.txt` |
| `n3_app.R` | `d_av_ci()` y `hedges_g_ci()` de la 2.4.0 frente a las de la 2.3.0 (copiadas en el guion) | `n3_app_out.txt` |

Datos normales, 24 000 réplicas por escenario (con 0,95 de cobertura
verdadera, de 0,947 a 0,953 es compatible), IC del 95 %. δ es la d_av
verdadera: (μ₂ − μ₁) / √((σ₁² + σ₂²)/2). Sesgo = media de la estimación / δ − 1.

## d_av: antes y ahora (`n3_app_out.txt`)

| n | DE | δ | Sesgo 2.3.0 | Sesgo 2.4.0 | Cobertura 2.3.0 | Cobertura 2.4.0 |
|---|---|---|---|---|---|---|
| 3 + 3 | 1, 1 | 0,5 | −10,4 % | −3,0 % | 0,953 | 0,965 |
| 3 + 3 | 1, 1 | 1 | −8,6 % | −1,0 % | 0,923 | 0,964 |
| 3 + 3 | 1, 1 | 2 | −9,3 % | −1,7 % | 0,861 | 0,963 |
| 3 + 3 | 1, 1 | 3 | −8,8 % | −1,1 % | 0,843 | 0,965 |
| 4 + 4 | 1, 1 | 2 | −3,8 % | −0,2 % | 0,920 | 0,960 |
| 6 + 3 | 1, 2 | 1 | −6,4 % | +5,0 % | 0,875 | 0,935 |
| 10 + 10 | 1, 1 | 1 | −0,4 % | 0,0 % | 0,948 | 0,951 |
| 3 + 3 | 1, 1 | 0 | (media −0,004) | (−0,004) | 0,963 | 0,963 |
| 3 + 6 | 1, 2 | 1 | −3,9 % | −0,7 % | 0,943 | 0,957 |
| 3 + 3 | 1, 2 | 2 | −6,8 % | +0,7 % | 0,828 | 0,956 |
| 3 + 3 | 1, 3 | 1 | −1,2 % | +6,1 % | 0,884 | 0,948 |
| 4 + 4 | 1, 3 | 2 | −1,1 % | +1,8 % | 0,872 | 0,942 |
| 8 + 4 | 2, 1 | 1 | −1,4 % | 0,0 % | 0,946 | 0,953 |
| 5 + 5 | 1, 1 | 1 | −1,8 % | +0,3 % | 0,946 | 0,957 |
| 10 + 10 | 1, 2 | 2 | +0,1 % | +0,5 % | 0,932 | 0,944 |

## g de Hedges: cobertura antes y ahora

δ aquí es la diferencia en DE combinada verdadera. La J (n₁ + n₂ − 2 gl) no
cambia de gl; solo pasa a la forma exacta, así que el sesgo apenas se mueve.

| n | DE | δ (de d_av) | Cobertura 2.3.0 | Cobertura 2.4.0 |
|---|---|---|---|---|
| 3 + 3 | 1, 1 | 1 | 0,937 | 0,951 |
| 3 + 3 | 1, 1 | 2 | 0,902 | 0,951 |
| 3 + 3 | 1, 1 | 3 | 0,884 | 0,950 |
| 4 + 4 | 1, 1 | 2 | 0,928 | 0,951 |
| 10 + 10 | 1, 1 | 1 | 0,947 | 0,949 |

Con varianzas distintas la g (que supone una sola varianza) cubre
entre 0,88 y 0,98 también sin la J en los límites: por eso la app da d_av. La g de
Hedges ya no sale en las tablas; `hedges_g_ci()` se conserva como
referencia y para las pruebas.

## Los gl de la J de d_av (`n3_candidatas_out.txt`)

Sesgo de d_av con J a distintos gl:

| n | DE | δ | Sin J | n₁+n₂−2 | Welch (2.3.0) | Satterthwaite | S. insesgada con tope | **S. insesgada (2.4.0)** |
|---|---|---|---|---|---|---|---|---|
| 3 + 3 | 1, 1 | 1 | +26 % | +0,7 % | −8,9 % | −8,9 % | −4,3 % | **−0,8 %** |
| 3 + 3 | 1, 1 | 2 | +26 % | +0,4 % | −9,2 % | −9,2 % | −4,6 % | **−1,1 %** |
| 3 + 3 | 1, 1 | 3 | +26 % | +0,6 % | −8,9 % | −8,9 % | −4,3 % | **−0,7 %** |
| 4 + 4 | 1, 1 | 2 | +15 % | −0,2 % | −4,3 % | −4,3 % | −2,3 % | **−0,6 %** |
| 6 + 3 | 1, 2 | 1 | +26 % | +11,9 % | −7,7 % | −1,9 % | +3,5 % | **+4,2 %** |
| 3 + 6 | 1, 2 | 1 | +14 % | +1,2 % | −2,5 % | −1,4 % | −0,2 % | **+0,8 %** |
| 3 + 3 | 1, 3 | 1 | +42 % | +13,0 % | −3,2 % | −3,2 % | +2,3 % | **+4,6 %** |
| 5 + 5 | 1, 2 | 1 | +15 % | +4,2 % | −0,1 % | −0,1 % | +1,4 % | **+1,9 %** |
| 10 + 10 | 1, 1 | 1 | +4,6 % | +0,2 % | −0,3 % | −0,3 % | 0,0 % | **+0,2 %** |

- **n₁ + n₂ − 2** (los de la DE combinada) es exacta con varianzas iguales,
  pero con varianzas distintas corrige de menos (+12-13 %): el denominador de
  d_av tiene entonces menos información que n₁ + n₂ − 2 gl.
- **Welch** son los gl del error típico de la diferencia, no los del
  denominador; con tamaños iguales coinciden con los de Satterthwaite de
  s₁² + s₂², pero no con tamaños distintos.
- **Satterthwaite** (1946) de la media de las dos varianzas, con las
  varianzas observadas, es lo que proponen Delacre et al. (2021) para su
  g*ₛ. Con 3 + 3 esos gl van de 2 a 4 y salen cortos (dos muestras de tres
  difieren por azar aunque las varianzas sean iguales): J corrige de más,
  −9 %.
- **Satterthwaite con los momentos estimados sin sesgo** (la de la 2.4.0,
  `d_av_df()`): ν = 2 E[S]² / Var[S] con S = s₁² + s₂²; Var[S] =
  2σ₁⁴/(n₁−1) + 2σ₂⁴/(n₂−1) se estima sin sesgo por 2D, D = s₁⁴/(n₁+1) +
  s₂⁴/(n₂+1), y E[S]² por S² − 2D, así que ν = S²/D − 2. Se acota solo por
  debajo (min(n) − 1, lo menos que puede valer, y 2, donde J aún existe);
  con tope en n₁ + n₂ − 2 vuelve a corregir de más con varianzas iguales
  (−4 a −5 %). El sesgo queda por debajo del 5 % en todos los escenarios
  (+6 % en una tanda de `n3_app.R`, con 3 + 3 y DE 1 y 3; el
  oráculo, con las varianzas verdaderas, llega a −8 %: la aproximación de
  Satterthwaite tampoco es exacta para E[1/s]). Es una variante propia,
  elegida por esta simulación; no está publicada tal cual.

## El IC

El IC de d_av es la t no central en la t y los gl de Welch, reescalada por
se / s_av (Cumming y Finch, 2001); el de g, la t no central de la t de
varianza combinada, reescalada por √(1/n₁ + 1/n₂). Ninguno lleva J: los
límites del parámetro de no centralidad ya son límites del efecto
poblacional, y multiplicarlos por J (< 1) los acercaba al cero. Sin la J,
d_av cubre 0,95-0,97 con varianzas iguales (algo conservador con 3 + 3) y
0,935-0,96 con varianzas distintas; lo que queda por debajo de 0,95 (6 + 3
con DE 1 y 2: 0,935) es de la aproximación de Welch, no de la J.
