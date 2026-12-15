# ============================================================
# EJECUTAR LA BASE MENSUAL DE CONSTRUCCIÓN - Bogotá y Total nacional
# Se corre con EJECUTAR_BASE.bat (doble clic) o abriendo este archivo en RStudio.
# Lee los archivos crudos del DANE (carpeta datos_crudos) y genera
# base_final/base_construccion_bogota.xlsx. Cada corrida deja su resumen en salidas/.
# ============================================================

# ---- CONFIGURACIÓN ------------------------------------------------------
# Las rutas son relativas a la carpeta de este proyecto (o escriba una ruta completa).
carpeta_crudos <- "datos_crudos"          # aquí van elic, empleo, ICOCED, ECG, Impo, EC, galería y la plantilla bd_construccion*.xlsx
carpeta_salida <- "base_final"
carpeta_salidas_corrida <- "salidas"      # resumen_ejecucion.txt, registro, controles de cada corrida
archivo_salida <- "base_construccion_bogota.xlsx"
archivos_crudos <- c(elic = "elic.xlsx", empleo = "empleo.xlsx", icoced = "ICOCED.xlsx",
                     ecg = "ECG.xlsx", impo = "Impo.xlsx", ec = "EC.xlsx", galeria = "galeria.xlsx")
inicio_serie   <- as.Date("2005-01-01")

# ELIC (criterios validados contra el Excel)
codigo_bogota           <- 11      # cod_depto de Bogotá; el resto es Total nacional
nacional_incluye_bogota <- TRUE    # Total nacional = Bogotá + resto del país
vis_incluye_vip         <- TRUE    # VIS = códigos 1 (VIS) + 3 (VIP)
coberturas_nacional     <- c("77", "88", "302", "1000+")

# Empleo
factor_miles   <- 1000             # la hoja trae las cifras en miles de personas
limitar_a_elic <- FALSE            # TRUE: corta la base en el último mes de ELIC

# ICOCED
icoced_desde  <- as.Date("2022-01-01")
anexos_icoced <- c(ico_tot = "Anexo 1", ico_res = "Anexo 2.1", ico_nores = "Anexo 2.2",
                   ico_vis = "Anexo 4.1", ico_novis = "Anexo 4.2")
nombres_icoced <- c(ico_tot   = "ICOCED total",
                    ico_res   = "ICOCED edificaciones residenciales",
                    ico_nores = "ICOCED edificaciones no residenciales",
                    ico_vis   = "ICOCED vivienda VIS",
                    ico_novis = "ICOCED vivienda no VIS")

# ECG y EC
ecg_desde <- as.Date("2009-04-01")
ec_desde  <- as.Date("2022-01-01")   # EC (concreto premezclado) empieza en enero de 2022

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
carpeta_crudos <- ruta_proyecto(.raiz, carpeta_crudos)
carpeta_salida <- ruta_proyecto(.raiz, carpeta_salida)
dir.create(carpeta_salida, showWarnings = FALSE, recursive = TRUE)
dir.create(carpeta_crudos, showWarnings = FALSE, recursive = TRUE)
iniciar_corrida("base", ruta_proyecto(.raiz, carpeta_salidas_corrida))
archivos_generados <- character()
estado_final <- ejecutar_protegido(function() {
  instalar_paquetes(c("readxl", "dplyr", "writexl"))
  cat("Carpeta del proyecto:", .raiz, "\n")
  for (m in sort(list.files(file.path(.raiz, "R"), pattern = "^base_.*[.]R$", full.names = TRUE)))
    source(m, encoding = "UTF-8")
}, salidas = quote(archivos_generados))
if (!interactive() && estado_final == "FALLIDO") quit(status = 1)
