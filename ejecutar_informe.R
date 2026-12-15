# ============================================================
# EJECUTAR EL INFORME ESTADÍSTICO DE CONSTRUCCIÓN - Bogotá
# Se corre con EJECUTAR_INFORME.bat (doble clic) o abriendo este archivo en RStudio.
# Usa el informe del mes anterior como MODELO (carpeta informe), lo conecta con
# base_final/base_construccion_bogota.xlsx, lo avanza al último mes disponible y
# guarda el informe nuevo. Cada corrida deja su resumen en salidas/.
# ============================================================

# ---- CONFIGURACIÓN ------------------------------------------------------
# Las rutas son relativas a la carpeta de este proyecto (o escriba una ruta completa).
carpeta_base    <- "base_final"                    # donde EJECUTAR_BASE.bat deja la base
archivo_base    <- "base_construccion_bogota.xlsx"
carpeta_informe <- "informe"                       # aquí va el informe modelo y se guarda el nuevo
archivo_modelo  <- "informe_cons_no_178.xlsx"      # informe modelo (con vínculos a la BD)
archivo_nuevo   <- "informe_cons_prueba.xlsx"      # informe que se genera
carpeta_salidas_corrida <- "salidas"               # resumen_ejecucion.txt, registro, controles de cada corrida

hoja_bd         <- "BD construccion mensual"       # hoja interna con la base (sin tilde, a propósito)
mes_corte       <- NULL      # NULL = automático: último mes con datos en TODAS las fuentes (Bogotá). O fije un mes 1-12
anio_corte      <- NULL      # idem para el año
fecha_publicacion <- format(Sys.Date(), "%Y-%m")   # "AAAA-MM" para el texto 'Fecha de Publicación'
ocultar_auxiliar <- TRUE     # TRUE = oculta (sin borrar) las columnas auxiliares y la hoja Fechas Mensual
hojas_a_generar <- NULL      # NULL = todas las hojas del modelo; o c("Despachos cemento", ...) para probar algunas

# ---- NO EDITAR DESDE AQUÍ -----------------------------------------------
options(width = 200)
.raiz <- if (exists("raiz_proyecto")) raiz_proyecto else {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) normalizePath(dirname(f[1]), winslash = "/") else {
    of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
    if (!is.null(of)) normalizePath(dirname(of), winslash = "/") else
      if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable() && nzchar(rstudioapi::getSourceEditorContext()$path))
        normalizePath(dirname(rstudioapi::getSourceEditorContext()$path), winslash = "/") else normalizePath(getwd(), winslash = "/") } }
source(file.path(.raiz, "R", "00_utilidades.R"), encoding = "UTF-8")
carpeta_base    <- ruta_proyecto(.raiz, carpeta_base)
carpeta_informe <- ruta_proyecto(.raiz, carpeta_informe)
dir.create(carpeta_informe, showWarnings = FALSE, recursive = TRUE)
iniciar_corrida("informe", ruta_proyecto(.raiz, carpeta_salidas_corrida))
archivos_generados <- character()
estado_final <- ejecutar_protegido(function() {
  instalar_paquetes(c("readxl", "openxlsx"))
  cat("Carpeta del proyecto:", .raiz, "\n")
  verificar_cerrado(file.path(carpeta_informe, archivo_nuevo))      # antes de procesar nada
  for (m in sort(list.files(file.path(.raiz, "R"), pattern = "^informe_.*[.]R$", full.names = TRUE)))
    source(m, encoding = "UTF-8")
  control("Informe nuevo guardado", file.exists(ruta_nuevo), "CRITICO")
  archivos_generados <<- ruta_nuevo
}, salidas = quote(archivos_generados))
if (!interactive() && estado_final == "FALLIDO") quit(status = 1)
