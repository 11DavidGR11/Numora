# Guía rápida de Numora: cómo actualizarla

La guía que se comparte con la app es `Numora/manuales/Guia rapida Numora.html`. Es un solo fichero con las imágenes dentro, y funciona sin internet. Esta carpeta tiene lo necesario para rehacerla cuando cambie la interfaz. Sigue el mismo esquema que la de BioTracker (`Developer/BioTracker/guia/`).

| Fichero | Para qué |
|---|---|
| `plantilla.html` | Textos y diseño. Las marcas `{{01_intro}}`, `{{logo}}`, `{{fecha}}`… se sustituyen al construir. El `.gitignore` de `Developer/Numora` ignora `*.html` (los informes que alguien guarde ahí); esta tiene una excepción. Hasta el 28-09 no estaba en el repositorio y se reconstruyó a partir de la guía construida. |
| `build.py` | Construye la guía. Mete `img/*.webp` y el logo (`Numora/www/logo-64.png`; si no está, `logo.svg`) como datos y escribe en `Numora/manuales/`. La fecha del pie está arriba, en `FECHA`. |
| `capturas/*.json` | Los pasos de cada captura: qué se pulsa, qué se oculta y qué recorte se guarda. |
| `shot.mjs` | Hace las capturas con Chrome sin ventana (Node 22 o posterior, todo local). |
| `conv.mjs` | Convierte PNG a WebP (ancho máximo 1600 px, calidad 0,86). |
| `preparar.R` | Arranca Numora para las capturas (puerto 7842 por defecto). No hay datos que preparar: se usan los ejemplos sintéticos de `Numora/ejemplos`. |
| `img/` | Las capturas actuales en WebP. |

`shot.mjs` y `conv.mjs` buscan Chrome en las rutas habituales de Windows y Linux. Si está en otro sitio, pon su ruta en la variable `CHROME`.

## Solo cambiar textos

1. Edita `plantilla.html`. Usa las etiquetas exactas de la app (en español): si cambian en `Numora/R/i18n*.R`, cámbialas aquí también.
2. Desde la raíz del repositorio, ejecuta:

   ```
   python Developer/Numora/guia/build.py
   ```

## Rehacer las capturas

1. Arranca Numora para la guía y deja esa ventana abierta:

   ```
   Rscript Developer/Numora/guia/preparar.R
   ```

   Espera a que responda `http://127.0.0.1:7842`. Las capturas usan el puerto que pone `url`, arriba de cada `capturas/*.json`: si arrancas en otro puerto (`preparar.R 7850`), cambia ese `url` en los ocho ficheros.
2. Ejecuta los ocho ficheros de pasos:

   ```
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/1_recorrido.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/2_errores_y_biotracker.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/3_sensibilidad.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/4_reactor.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/5_bloque.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/6_dosis.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/7_pareado.json
   node Developer/Numora/guia/shot.mjs Developer/Numora/guia/capturas/8_curvas.json
   ```

   - El 1 abre el ejemplo `biotracker_bmp.xlsx` (un Excel para Numora) y recorre los seis pasos: `01_intro` a `09_informe`. El informe se descarga desde la página y se abre en la misma pestaña.
   - El 2 hace `10_filtro` (`biotracker_botellas.xlsx` en Depuración, con el filtro de estabilidad como «Valor de cada unidad») y `11_unidad` (`bottles_6x5.csv` con `botella` como identificador).
   - El 8 hace `17_curvas` con `reactores_curvas.csv`, `reactor` como identificador y «Curvas».
   - El 7 hace `16_pareado` con `reactores_antes_despues.csv`, `reactor` como identificador y «Las mismas unidades en cada condición (pareado)».
   - El 6 hace `15_dosis` con `botellas_metanol_dosis.csv`, «dosis numérica» y la correlación.
   - El 5 hace `14_bloque` con `bmp_tres_inoculos.csv` e `inoculo` como Bloque.
   - El 4 hace `13_reactor` con `continuous_reactor.csv` y «Un solo reactor: describir sus etapas» (CH4 y pH).
   - El 3 hace `12_sensibilidad` con `bmp_codigestion.csv` (seis botellas por mezcla: la pestaña «Sensibilidad» solo sale con 5 unidades o más por grupo).
   - Cada paso escribe lo que ha hecho. Si alguno dice «sin …» o `ERROR`, el script acaba con error: casi siempre es que ha cambiado una etiqueta o un id de la app. Los pasos buscan los botones por su texto («Empezar el análisis», «Abrir el ejemplo», «Continuar», «Aplicar y continuar», «Analizar», «Descargar informe (HTML)»), así que ese fallo también avisa de que hay que revisar los textos de la guía.
   - Antes de las capturas de Datos, Exportar y el informe, un paso oculta cualquier ruta del PC que aparezca en pantalla y dice cuántas ha ocultado.
3. Pasa las capturas a WebP y construye la guía:

   ```
   node Developer/Numora/guia/conv.mjs Developer/Numora/guia/img 01_intro.png 02_datos.png 03_variables.png 04_depuracion.png 05_analisis.png 06_resultados.png 07_porque.png 08_exportar.png 09_informe.png 10_filtro.png 11_unidad.png 12_sensibilidad.png 13_reactor.png 14_bloque.png 15_dosis.png 16_pareado.png 17_curvas.png
   python Developer/Numora/guia/build.py
   ```

4. Al acabar:
   - cierra la ventana de `preparar.R` (o `Ctrl+C`);
   - borra los PNG de `img/`, que no hacen falta.

## Revisar

Antes de compartirla, ábrela en el navegador a 1280 px y en móvil (390 px). Comprueba:
- que ninguna imagen sale rota;
- que no aparece ninguna ruta del PC ni ningún dato real;
- que los nombres de botones y pestañas que cita el texto siguen siendo los de la app.
