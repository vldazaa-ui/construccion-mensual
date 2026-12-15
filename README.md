# Construcción mensual

Proyecto **Construcción mensual** (Bogotá y Total nacional). Automatiza en R dos productos mensuales con fuentes del DANE:

1. **Base de datos** `base_construccion_bogota.xlsx`: serie mensual desde 2005-01, Bogotá primero y luego Total nacional, con las 70 columnas (A–BR) de la plantilla.
2. **Informe estadístico** en Excel (26 hojas, siempre la misma estructura): toma el informe del mes anterior como modelo, lo conecta con la base y lo avanza al último mes disponible (títulos, tablas, gráficos, resaltado y ejes).

## Versión en un solo archivo

`construccion_mensual.R` reúne todo el código (base + informe) en un único script. Ábrelo en RStudio y pulsa *Source*: genera primero la base y luego el informe (si la base falla, no sigue). Los interruptores `ejecutar_la_base` y `ejecutar_el_informe` del inicio permiten correr solo una parte. Usa las mismas carpetas y deja los mismos resúmenes en `salidas/`.

## Requisitos

- Windows con **R 4.2 o superior** ya instalado (no hace falta instalar nada más).
- Paquetes: `readxl`, `dplyr`, `writexl`, `openxlsx`. Los scripts solo instalan los que falten.

## Estructura

```
EJECUTAR_BASE.bat        doble clic: genera la base
EJECUTAR_INFORME.bat     doble clic: genera el informe
ejecutar_base.R          script de entrada de la base (CONFIGURACIÓN al inicio)
ejecutar_informe.R       script de entrada del informe (CONFIGURACIÓN al inicio)
R/00_utilidades.R        controles, errores explicados, resumen de cada corrida
R/base_01 … base_10      un módulo por fuente (ELIC, empleo, ICOCED, ECG, Impo, EC, galería), historia y exportación
R/informe_01 … 06        un módulo por etapa del informe
datos_crudos/            archivos del DANE + plantilla bd_construccion*.xlsx   (no se sube a GitHub)
base_final/              aquí queda la base generada                            (no se sube a GitHub)
informe/                 informe modelo y informe generado                      (no se sube a GitHub)
salidas/                 resumen y registro de cada corrida                     (no se sube a GitHub)
```

Las rutas son relativas a la carpeta del proyecto; se pueden cambiar en el bloque CONFIGURACIÓN de cada script.

## Uso mensual

1. Copia en `datos_crudos/` los archivos del mes con estos nombres: `elic.xlsx`, `empleo.xlsx`, `ICOCED.xlsx`, `ECG.xlsx`, `Impo.xlsx`, `EC.xlsx`, `galeria.xlsx`, y la plantilla `bd_construccion*.xlsx` (aporta la historia anterior a los crudos).
2. Ejecuta la **base**: doble clic en `EJECUTAR_BASE.bat`, o abre `ejecutar_base.R` en RStudio y pulsa *Source*.
3. Revisa `salidas/base_FECHA/resumen_ejecucion.txt`. Si el estado es TERMINADO (SIN PROBLEMAS o CON ADVERTENCIAS), la base quedó en `base_final/`.
4. Pon en `informe/` el informe modelo (`informe_cons_no_178.xlsx`, el original con vínculos a la BD).
5. Ejecuta el **informe** (`EJECUTAR_INFORME.bat` o `ejecutar_informe.R`). El mes de corte es automático: el último mes con dato en todas las series de Bogotá. Se puede fijar con `mes_corte` y `anio_corte`.
6. Abre `informe/informe_cons_prueba.xlsx` (nombre configurable en `archivo_nuevo`). Excel recalcula al abrir.

Si no tienes `Rscript` en el PATH, el `.bat` avisa y se detiene sin hacer nada: usa RStudio y *Source*.

## Controles y resumen de cada corrida

Cada corrida crea `salidas/base_FECHA/` o `salidas/informe_FECHA/` con `resumen_ejecucion.txt`, `registro_ejecucion.txt`, `controles.csv` y `sesion_R.txt`.

- **CRÍTICO**: detiene el proceso y no escribe archivos de salida (meses faltantes, filas repetidas, orden Bogotá/Total nacional, 70 columnas; en el informe, un corte anterior al del modelo).
- **ADVERTENCIA**: avisa y continúa (diferencias en los chequeos de las fuentes, series sin dato reciente, series que no llegan al mismo mes).
- Los errores indican **qué pasó** y **qué hacer**. Si el Excel de salida está abierto, el script lo detecta y se detiene.

## Limitaciones conocidas

- **Cambio de año (enero):** hay que agregar a mano la nueva columna del año en las matrices, los encabezados de años de las hojas Resumen y mover el resaltado; el script lo avisa.
- Si una fuente se atrasa, el corte automático se limita a ese mes (queda como ADVERTENCIA con la lista de series).
- El informe modelo debe ser el original con vínculos a la BD, no uno ya generado.

## Publicar en GitHub

Recomendado: repositorio **privado**. Los datos y los informes están excluidos por `.gitignore`.

```
git init
git add .
git commit -m "Proyecto base e informe de construcción"
git branch -M main
git remote add origin https://github.com/<usuario>/<repositorio>.git
git push -u origin main
```
