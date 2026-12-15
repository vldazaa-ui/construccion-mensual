# Construcción mensual

Automatiza en R dos productos mensuales de construcción (Bogotá y Total nacional) con fuentes del DANE, en **un único script**: `construccion_mensual.R`.

1. **Base de datos** `base_construccion_bogota.xlsx`: serie mensual desde 2005-01, Bogotá primero y luego Total nacional, con las 70 columnas (A–BR) de la plantilla.
2. **Informe estadístico** en Excel (26 hojas, siempre la misma estructura): toma el informe del mes anterior como modelo, lo conecta con la base y lo avanza al último mes disponible (títulos, tablas, gráficos, resaltado y ejes).

## Requisitos

- R 4.2 o superior con los paquetes `readxl`, `dplyr`, `writexl` y `openxlsx` (el script instala los que falten).

## Carpetas

Se crean junto a `construccion_mensual.R` (las rutas son relativas y se pueden cambiar en la configuración del inicio del script):

```
construccion_mensual.R   el script (configuración al inicio)
datos_crudos/            archivos del DANE + plantilla bd_construccion*.xlsx   (no se sube a GitHub)
base_final/              base generada                                        (no se sube a GitHub)
informe/                 informe modelo y informe nuevo                       (no se sube a GitHub)
salidas/                 resumen y registro de cada corrida                   (no se sube a GitHub)
```

## Uso mensual

1. Copia en `datos_crudos/`: `elic.xlsx`, `empleo.xlsx`, `ICOCED.xlsx`, `ECG.xlsx`, `Impo.xlsx`, `EC.xlsx`, `galeria.xlsx` y la plantilla `bd_construccion*.xlsx` (aporta la historia anterior a los crudos).
2. Copia en `informe/` el informe modelo `informe_cons_no_178.xlsx` (el original, con vínculos a la BD).
3. Abre `construccion_mensual.R` en RStudio y pulsa **Source**. Genera primero la base y luego el informe; si la base falla, no sigue.
4. Revisa `salidas/base_FECHA/resumen_ejecucion.txt` y `salidas/informe_FECHA/resumen_ejecucion.txt`.
5. Abre `informe/informe_cons_prueba.xlsx` (nombre configurable en `archivo_nuevo`). Excel recalcula al abrir.

Al inicio del script, `ejecutar_la_base` y `ejecutar_el_informe` permiten correr solo una parte. El mes de corte del informe es automático (último mes con datos en todas las series de Bogotá); se puede fijar con `mes_corte` y `anio_corte`.

## Controles y resumen de cada corrida

Cada corrida crea una carpeta en `salidas/` con `resumen_ejecucion.txt`, `registro_ejecucion.txt`, `controles.csv` y `sesion_R.txt`.

- **CRÍTICO**: detiene el proceso y no escribe archivos de salida (meses faltantes, filas repetidas, orden Bogotá/Total nacional, 70 columnas; en el informe, un corte anterior al del modelo).
- **ADVERTENCIA**: avisa y continúa (diferencias en los chequeos de las fuentes, series sin dato reciente, series que no llegan al mismo mes).
- Los errores indican qué pasó y qué hacer. Si el Excel de salida está abierto, el script se detiene antes de procesar.

## Limitaciones conocidas

- **Cambio de año (enero):** hay que agregar a mano la columna del año nuevo en las matrices, los encabezados de años de las hojas Resumen y mover el resaltado; el script lo avisa.
- Si una fuente se atrasa, el corte automático se limita a ese mes (queda como ADVERTENCIA con la lista de series).
- El informe modelo debe ser el original con vínculos a la BD, no uno ya generado por el script.

## Historial

La versión anterior, dividida en módulos (`R/`, `ejecutar_base.R`, `ejecutar_informe.R` y los `.bat`), sigue disponible en el historial de commits.
