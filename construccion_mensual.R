# ============================================================
# CONSTRUCCIÓN MENSUAL - Bogotá y Total nacional   (script único)
# Genera (1) la base base_construccion_bogota.xlsx y (2) el informe estadístico.
# Uso: abrir en RStudio y pulsar Source, o: Rscript construccion_mensual.R
# Rutas relativas a la carpeta de este archivo:
#   datos_crudos/  archivos del DANE + plantilla bd_construccion*.xlsx
#   base_final/    base generada            informe/  informe modelo y nuevo
#   salidas/       resumen y registro de cada corrida
# ============================================================

# ---- QUÉ EJECUTAR ---------------------------------------------------------
ejecutar_la_base    <- TRUE    # FALSE = no regenerar la base
ejecutar_el_informe <- TRUE    # FALSE = solo la base

# ---- CONFIGURACIÓN DE LA BASE -------------------------------------------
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

# ---- CONFIGURACIÓN DEL INFORME ------------------------------------------
# Las rutas son relativas a la carpeta de este proyecto (o escriba una ruta completa).
carpeta_base    <- "base_final"                    # donde construccion_mensual.R deja la base
archivo_base    <- "base_construccion_bogota.xlsx"
carpeta_informe <- "informe"                       # aquí va el informe modelo y se guarda el nuevo
archivo_modelo  <- "informe_cons_no_178.xlsx"      # informe modelo (con vínculos a la BD)
archivo_nuevo   <- "informe_cons_prueba.xlsx"      # informe que se genera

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

# ===== utilidades (controles, errores explicados, resumen de cada corrida) =====
#  - verificación de archivo abierto
#  - registro, resumen_ejecucion.txt y sesion_R.txt de cada corrida
# ============================================================

instalar_paquetes <- function(paquetes) {
  faltan <- setdiff(paquetes, rownames(installed.packages()))
  if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")
  invisible(lapply(paquetes, library, character.only = TRUE))
}

# Carpeta del proyecto = carpeta donde está el script ejecutar_*.R (Rscript, source() o RStudio)
detectar_raiz <- function() {
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f) > 0) return(normalizePath(dirname(f[1]), winslash = "/"))
  of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(of)) return(normalizePath(dirname(of), winslash = "/"))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) return(normalizePath(dirname(p), winslash = "/"))
  }
  normalizePath(getwd(), winslash = "/")
}

# Una ruta de la configuración puede ser relativa (a la carpeta del proyecto) o absoluta
ruta_proyecto <- function(raiz, x) {
  if (grepl("^([A-Za-z]:|[\\\\/]{2}|/)", x)) x else file.path(raiz, x)
}

# ---- Estado de la corrida -----------------------------------------------
.corrida <- new.env()
.corrida$controles <- data.frame(nivel = character(), control = character(), detalle = character(), stringsAsFactors = FALSE)
.corrida$inicio <- Sys.time()

registrar <- function(nivel, control, detalle = "") {
  detalle <- gsub("\n+$", "", paste(detalle, collapse = " "))
  .corrida$controles[nrow(.corrida$controles) + 1, ] <- list(nivel, control, detalle)
  if (nivel != "OK") cat(sprintf("  [%s] %s%s\n", nivel, control, if (nzchar(detalle)) paste0(": ", detalle) else ""))
  invisible(NULL)
}
advertir <- function(...) registrar("ADVERTENCIA", "Aviso", paste(..., collapse = " "))

# control(): ok = TRUE pasa; si no, se registra con su nivel. Un CRITICO NO detiene al instante:
# se acumulan y cerrar_criticos() detiene antes de escribir cualquier archivo de salida.
control <- function(nombre, ok, nivel = c("ADVERTENCIA", "CRITICO"), detalle = "") {
  nivel <- match.arg(nivel)
  if (isTRUE(ok)) registrar("OK", nombre) else registrar(nivel, nombre, detalle)
  invisible(isTRUE(ok))
}
n_nivel <- function(nivel) sum(.corrida$controles$nivel == nivel)

cerrar_criticos <- function() {
  if (n_nivel("CRITICO") > 0)
    parar(paste0("Hay ", n_nivel("CRITICO"), " control(es) CRITICO(s) sin cumplir; no se escribió ningún archivo de salida."),
          "Revise la lista [CRITICO] más arriba (o en resumen_ejecucion.txt), corrija el dato de origen y vuelva a ejecutar.")
}

# Error explicado: qué pasó y qué hacer
parar <- function(que_paso, que_hacer = "") {
  cond <- structure(class = c("error_explicado", "error", "condition"),
                    list(message = que_paso, call = NULL, que_hacer = que_hacer))
  stop(cond)
}

# Si el archivo de salida está abierto en Excel, Windows no deja sobrescribirlo
verificar_cerrado <- function(ruta) {
  if (!file.exists(ruta)) return(invisible(TRUE))
  ok <- suppressWarnings(tryCatch({ con <- file(ruta, open = "ab"); close(con); TRUE }, error = function(e) FALSE))
  if (!ok) parar(paste0("El archivo está abierto o bloqueado: ", ruta),
                 "Ciérrelo en Excel (o cambie el nombre de salida en la configuración) y vuelva a ejecutar.")
  invisible(TRUE)
}

exigir_archivo <- function(ruta, descripcion) {
  if (!file.exists(ruta)) parar(paste0("Falta el archivo de ", descripcion, ": ", ruta),
                                paste0("Copie ese archivo en la carpeta datos_crudos con ese nombre (o ajuste la configuración)."))
  invisible(ruta)
}

# ---- Ciclo de vida de la corrida ------------------------------------------
iniciar_corrida <- function(proceso, carpeta_salidas) {
  .corrida$proceso <- proceso
  .corrida$controles <- .corrida$controles[0, ]
  .corrida$inicio  <- Sys.time()
  .corrida$carpeta <- file.path(carpeta_salidas, paste0(proceso, "_", format(.corrida$inicio, "%Y%m%d_%H%M%S")))
  dir.create(.corrida$carpeta, recursive = TRUE, showWarnings = FALSE)
  .corrida$log <- file.path(.corrida$carpeta, "registro_ejecucion.txt")
  sink(.corrida$log, split = TRUE)
  .corrida$sink <- TRUE
  cat("Proceso:", proceso, "| inicio:", format(.corrida$inicio, "%Y-%m-%d %H:%M:%S"), "\n")
  invisible(.corrida$carpeta)
}

# Ejecuta el cuerpo; las advertencias de R se registran como ADVERTENCIA y los errores terminan la corrida como FALLIDO
ejecutar_protegido <- function(cuerpo, salidas = character()) {
  estado <- "TERMINADO SIN PROBLEMAS"; error_msg <- NULL; que_hacer <- NULL
  withCallingHandlers(
    tryCatch(cuerpo(),
      error = function(e) {
        estado <<- "FALLIDO"; error_msg <<- conditionMessage(e)
        que_hacer <<- if (inherits(e, "error_explicado")) e$que_hacer else
          "Error no previsto: revise registro_ejecucion.txt (y sesion_R.txt) y envíelos a quien mantiene el script."
        cat("\n[ERROR]", error_msg, "\n")
        if (nzchar(que_hacer)) cat("[QUE HACER]", que_hacer, "\n")
      }),
    warning = function(w) {
      # Aviso inofensivo de R: paquete compilado con una versión de R un poco más nueva
      if (!grepl("was built under R version", conditionMessage(w), fixed = TRUE)) registrar("ADVERTENCIA", "R", conditionMessage(w))
      invokeRestart("muffleWarning") })
  if (estado != "FALLIDO" && n_nivel("ADVERTENCIA") > 0) estado <- "TERMINADO CON ADVERTENCIAS"
  if (is.language(salidas)) salidas <- eval(salidas, globalenv())
  cerrar_corrida(estado, error_msg, que_hacer, salidas)
  invisible(estado)
}

cerrar_corrida <- function(estado, error_msg = NULL, que_hacer = NULL, salidas = character()) {
  fin <- Sys.time(); k <- .corrida$controles
  l <- c(sprintf("RESUMEN DE EJECUCION - %s", toupper(.corrida$proceso)),
         sprintf("Estado: %s", estado),
         sprintf("Inicio: %s | Fin: %s | Duracion: %.1f min", format(.corrida$inicio, "%Y-%m-%d %H:%M:%S"), format(fin, "%Y-%m-%d %H:%M:%S"), as.numeric(difftime(fin, .corrida$inicio, units = "mins"))),
         sprintf("Controles: %d OK | %d ADVERTENCIA | %d CRITICO", sum(k$nivel == "OK"), sum(k$nivel == "ADVERTENCIA"), sum(k$nivel == "CRITICO")))
  if (!is.null(error_msg)) l <- c(l, "", paste("Que paso:", error_msg), paste("Que hacer:", que_hacer))
  if (any(k$nivel %in% c("CRITICO", "ADVERTENCIA")))
    l <- c(l, "", "Controles que requieren revision:", sprintf("  [%s] %s%s", k$nivel[k$nivel != "OK"], k$control[k$nivel != "OK"],
                                                          ifelse(nzchar(k$detalle[k$nivel != "OK"]), paste0(": ", k$detalle[k$nivel != "OK"]), "")))
  if (estado != "FALLIDO" && length(salidas) > 0) l <- c(l, "", "Archivos generados:", paste0("  ", salidas))
  l <- c(l, "", paste("Carpeta de esta corrida:", .corrida$carpeta))
  writeLines(l, file.path(.corrida$carpeta, "resumen_ejecucion.txt"), useBytes = FALSE)
  if (nrow(k) > 0) write.csv(k, file.path(.corrida$carpeta, "controles.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  try(writeLines(capture.output(sessionInfo()), file.path(.corrida$carpeta, "sesion_R.txt")), silent = TRUE)
  while (sink.number() > 0) sink()
  cat(paste(l, collapse = "\n"), "\n")
  invisible(estado)
}

# Ejecuta un bloque de código en el entorno global (así lo creado en un paso lo ve el siguiente)
en_global <- function(expr) eval(substitute(expr), globalenv())

carpeta_crudos  <- ruta_proyecto(.raiz, carpeta_crudos)
carpeta_salida  <- ruta_proyecto(.raiz, carpeta_salida)
carpeta_base    <- ruta_proyecto(.raiz, carpeta_base)
carpeta_informe <- ruta_proyecto(.raiz, carpeta_informe)
for (d in c(carpeta_crudos, carpeta_salida, carpeta_informe)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
archivos_generados <- character()
estado_base <- "NO EJECUTADA"; estado_informe <- "NO EJECUTADO"

# ===================== PASO 1: BASE =====================
if (ejecutar_la_base) {
  iniciar_corrida("base", ruta_proyecto(.raiz, carpeta_salidas_corrida))
  archivos_generados <- character()
  estado_base <- ejecutar_protegido(function() {
    instalar_paquetes(c("readxl", "dplyr", "writexl"))
    cat("Carpeta del proyecto:", .raiz, "\n")
    en_global({
# ---- módulo: base_01_generales.R ----
# ---- 2. FUNCIONES GENERALES --------------------------------------------
validar_continuidad <- function(d) {
  n_faltantes <- 0
  for (ciu in unique(d$ciudad)) {
    x <- d[d$ciudad == ciu, ]
    esperado  <- seq(inicio_serie, max(x$fecha), by = "month")
    faltantes <- esperado[!esperado %in% x$fecha]
    n_faltantes <- n_faltantes + length(faltantes)
    cat(ciu, ":", format(min(x$fecha), "%Y-%m"), "a", format(max(x$fecha), "%Y-%m"),
        "| filas:", nrow(x), "| esperadas:", length(esperado), "\n")
    if (length(faltantes) > 0) cat("  Meses faltantes:", format(faltantes, "%Y-%m"), "\n")
  }
  invisible(n_faltantes)
}

# ---- módulo: base_02_elic.R ----
# ---- 3. MÓDULO ELIC (Licencias de construcción) ------------------------
resumir_elic <- function(d) {
  suma <- function(x, cond) sum(x[cond], na.rm = TRUE)
  vis  <- if (vis_incluye_vip) c(1, 3) else 1
  d |>
    group_by(anio, mes) |>
    summarise(
      area_total         = sum(area, na.rm = TRUE),
      area_vivienda      = suma(area, destino == 1),
      area_vis           = suma(area, destino == 1 & VIS_NVIS %in% vis),
      area_no_vis        = suma(area, destino == 1 & VIS_NVIS == 2),
      uni_vivienda       = suma(unidades, destino == 1),
      uni_vis            = suma(unidades, destino == 1 & VIS_NVIS %in% vis),
      uni_no_vis         = suma(unidades, destino == 1 & VIS_NVIS == 2),
      area_otros         = suma(area, destino != 1),
      dest_industria     = suma(area, destino == 2),
      dest_oficinas      = suma(area, destino == 3),
      dest_bodegas       = suma(area, destino == 4),
      dest_comercio      = suma(area, destino == 5),
      dest_hoteles       = suma(area, destino == 6),    # alojamiento
      dest_educacion     = suma(area, destino == 7),
      dest_hospitales    = suma(area, destino == 8),    # salud-asistencial
      dest_admin_publica = suma(area, destino == 9),
      dest_religioso     = suma(area, destino == 10),
      dest_social        = suma(area, destino == 11),   # social-recreacional
      dest_otro_no_res   = suma(area, destino == 12),   # otros
      .groups = "drop")
}

validar_elic <- function(d, tol = 1) {
  chequeos <- c(
    "Duplicados (fecha-ciudad)"           = sum(duplicated(d[c("fecha", "ciudad")])),
    "Vivienda != VIS + no VIS (area)"     = sum(abs(d$area_vivienda - d$area_vis - d$area_no_vis) > tol),
    "Vivienda != VIS + no VIS (unidades)" = sum(abs(d$uni_vivienda - d$uni_vis - d$uni_no_vis) > tol),
    "Otros destinos != suma de destinos"  = sum(abs(d$area_otros - rowSums(d[grep("^dest_", names(d))])) > tol)
  )
  if (nacional_incluye_bogota) {
    m <- merge(d[d$ciudad == "Bogotá", c("fecha", "area_total")],
               d[d$ciudad == "Total nacional", c("fecha", "area_total")],
               by = "fecha", suffixes = c("_bog", "_nac"))
    chequeos <- c(chequeos, "Meses con Bogotá > Total nacional" = sum(m$area_total_bog > m$area_total_nac))
  }
  cat("\nChequeos ELIC (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("ELIC: hay diferencias en la validación, revísalas.")
}

leer_elic <- function(ruta, hoja = "elic") {
  d <- read_excel(ruta, sheet = hoja)

  col_anio <- which(tolower(names(d)) %in% c("año", "ano", "anio"))[1]
  if (is.na(col_anio)) col_anio <- 1                     # el año es la primera columna
  names(d)[col_anio] <- "anio"

  requeridas <- c("anio", "mes", "cod_depto", "destino", "VIS_NVIS", "area", "unidades", "cobertura")
  falta <- setdiff(requeridas, names(d))
  if (length(falta) > 0) {
    cat("Columnas que faltan en la hoja", hoja, ":", paste(falta, collapse = ", "), "\n")
    cat("Columnas del archivo:\n"); print(names(d))
    stop("Revisa los nombres de columnas de ELIC.")
  }

  d <- d |> mutate(es_bogota = suppressWarnings(as.integer(cod_depto)) == codigo_bogota,
                   cobertura = as.character(cobertura))
  if (anyNA(d$es_bogota)) stop("Hay valores de cod_depto que no son numéricos.")

  out <- bind_rows(
    d |> filter(es_bogota) |> resumir_elic() |> mutate(ciudad = "Bogotá"),
    d |> filter(cobertura %in% coberturas_nacional, nacional_incluye_bogota | !es_bogota) |>
      resumir_elic() |> mutate(ciudad = "Total nacional")
  ) |>
    mutate(fecha = as.Date(sprintf("%04d-%02d-01", as.integer(anio), as.integer(mes)))) |>
    select(fecha, ciudad, everything(), -anio, -mes)

  validar_elic(out)
  out
}

# ---- módulo: base_03_empleo.R ----
# ---- 4. MÓDULO EMPLEO (GEIH) -------------------------------------------
# Trimestres móviles (Ene-Mar, Feb-Abr, ...): cada columna va en el último mes de su ventana.
# Total 13 ciudades y áreas metropolitanas = "Total nacional"; BOGOTÁ D.C. = "Bogotá".
leer_empleo <- function(ruta, patron_hoja = "23 ciudades.*rama.*trim") {
  hojas <- excel_sheets(ruta)
  hoja  <- hojas[grepl(patron_hoja, hojas, ignore.case = TRUE)]
  if (length(hoja) != 1) {
    cat("Hojas del archivo:\n"); print(hojas)
    stop("Esperaba exactamente una hoja que coincida con '", patron_hoja,
         "' y encontré ", length(hoja), ".")
  }
  crudo <- suppressMessages(read_excel(ruta, sheet = hoja, col_names = FALSE))
  col1  <- trimws(as.character(crudo[[1]]))
  n_col <- ncol(crudo)

  fila_conc <- which(tolower(col1) == "concepto")[1]
  if (is.na(fila_conc)) stop("No encontré la fila 'Concepto' en la hoja ", hoja)
  anios_fila <- suppressWarnings(as.numeric(unlist(crudo[fila_conc, ])))
  ventanas   <- tolower(as.character(unlist(crudo[fila_conc + 1, ])))
  abrev      <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")

  fechas      <- rep(as.Date(NA), n_col)
  anio_bloque <- NA_real_
  for (j in 2:n_col) {
    if (!is.na(anios_fila[j])) anio_bloque <- anios_fila[j]
    v <- ventanas[j]
    if (is.na(v)) next
    mm <- regmatches(v, gregexpr("ene|feb|mar|abr|may|jun|jul|ago|sep|oct|nov|dic", v))[[1]]
    if (length(mm) == 0) next
    fin  <- match(tail(mm, 1), abrev)
    aa   <- regmatches(v, gregexpr("\\b[0-9]{2}\\b", v, perl = TRUE))[[1]]
    anio <- if (length(aa) > 0) 2000 + as.integer(tail(aa, 1)) else anio_bloque
    fechas[j] <- as.Date(sprintf("%04d-%02d-01", as.integer(anio), fin))
  }
  cols <- which(!is.na(fechas))
  idx  <- as.integer(format(fechas[cols], "%Y")) * 12 + as.integer(format(fechas[cols], "%m"))
  if (length(cols) == 0 || any(diff(idx) != 1))
    stop("Las ventanas de la fila de periodos no son meses consecutivos; revisa los encabezados.")

  bloque <- function(patron_titulo, ciudad) {
    t <- which(grepl(patron_titulo, col1, ignore.case = TRUE))[1]
    if (is.na(t)) stop("No encontré el cuadro '", patron_titulo, "' en la hoja ", hoja)
    fila_de <- function(patron) {
      r <- which(grepl(patron, col1, ignore.case = TRUE) & seq_along(col1) > t)[1]
      if (is.na(r)) stop("No encontré '", patron, "' dentro del cuadro de ", ciudad)
      r
    }
    filas <- c(ocu_construccion  = fila_de("^construcci"),
               ocu_inmobiliarias = fila_de("^actividades inmobiliarias"),
               ocu_total         = fila_de("^poblaci.n ocupada"))
    vals <- lapply(filas, function(r) as.numeric(unlist(crudo[r, cols])) * factor_miles)
    bind_cols(tibble(fecha = fechas[cols], ciudad = ciudad), as_tibble(vals))
  }

  out <- bind_rows(bloque("^total 13 ciudades", "Total nacional"),
                   bloque("^bogot", "Bogotá"))

  chequeos <- c(
    "Celdas vacías"                        = sum(is.na(out[c("ocu_construccion", "ocu_inmobiliarias", "ocu_total")])),
    "Construcción + inmobiliarias > total" = sum(out$ocu_construccion + out$ocu_inmobiliarias > out$ocu_total, na.rm = TRUE),
    "Duplicados (fecha-ciudad)"            = sum(duplicated(out[c("fecha", "ciudad")]))
  )
  cat("\nEMPLEO:", format(min(out$fecha), "%Y-%m"), "a", format(max(out$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(out$ciudad == "Bogotá"), "\n")
  cat("Chequeos EMPLEO (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("EMPLEO: hay diferencias en la validación, revísalas.")
  out
}

# ---- módulo: base_04_icoced.R ----
# ---- 5. MÓDULO ICOCED (Índice de costos de la construcción) -------------
# De cada anexo: Número índice y variación Mensual, Año corrido y Anual de
# "Total" (= Total nacional) y "Bogotá_Cundinamarca AR*" (= Bogotá).
validar_icoced <- function(d, tol = 0.05) {
  prefijos <- names(anexos_icoced)
  esperado <- seq(icoced_desde, max(d$fecha), by = "month")
  faltan_m <- sum(!esperado %in% d$fecha[d$ciudad == "Bogotá"]) +
              sum(!esperado %in% d$fecha[d$ciudad == "Total nacional"])

  desajustes <- function(p, ciu) {
    x    <- d[d$ciudad == ciu, ]
    x    <- x[order(x$fecha), ]
    ind  <- x[[paste0(p, "_indice")]]
    anio <- as.integer(format(x$fecha, "%Y")); mes <- as.integer(format(x$fecha, "%m"))
    dic  <- setNames(ind[mes == 12], anio[mes == 12])
    base_ac <- unname(dic[as.character(anio - 1)])
    base_ac[anio == min(anio)] <- 100
    previo <- c(100, head(ind, -1))
    sum(abs(x[[paste0(p, "_var_acum")]]    - (ind / base_ac - 1) * 100) > tol, na.rm = TRUE) +
    sum(abs(x[[paste0(p, "_var_mensual")]] - (ind / previo  - 1) * 100) > tol, na.rm = TRUE)
  }
  fallas <- sum(sapply(prefijos, function(p) sapply(c("Total nacional", "Bogotá"), function(ciu) desajustes(p, ciu))))

  chequeos <- c(
    "Meses faltantes desde 2022-01"            = faltan_m,
    "Duplicados (fecha-ciudad)"                = sum(duplicated(d[c("fecha", "ciudad")])),
    "Números índice vacíos"                    = sum(is.na(d[paste0(prefijos, "_indice")])),
    "Variaciones que no cuadran con el índice" = fallas
  )
  cat("\nICOCED:", format(min(d$fecha), "%Y-%m"), "a", format(max(d$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(d$ciudad == "Bogotá"), "\n")
  cat("Chequeos ICOCED (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("ICOCED: hay diferencias en la validación, revísalas.")
}

leer_icoced <- function(ruta) {
  hojas     <- excel_sheets(ruta)
  meses_txt <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto",
                 "septiembre", "octubre", "noviembre", "diciembre")

  leer_anexo <- function(prefijo, nombre_hoja) {
    hoja <- hojas[trimws(hojas) == nombre_hoja]
    if (length(hoja) != 1) {
      cat("Hojas del archivo:\n"); print(hojas)
      stop("No encontré la hoja '", nombre_hoja, "'.")
    }
    crudo <- suppressMessages(read_excel(ruta, sheet = hoja, col_names = FALSE, col_types = "text"))
    texto     <- function(x) trimws(as.character(x))
    es_indice <- function(x) grepl("^n.mero .ndice", texto(x), ignore.case = TRUE)
    col1 <- texto(crudo[[1]])

    fila_ano <- which(tolower(col1) == "año")[1]
    if (is.na(fila_ano)) stop("No encontré la fila 'Año' en ", hoja)
    filas_idx <- which(apply(crudo, 1, function(f) any(es_indice(f))))
    fila_idx  <- filas_idx[filas_idx > fila_ano][1]
    if (is.na(fila_idx)) stop("No encontré la fila 'Número índice' en ", hoja)

    fila_dom <- texto(unlist(crudo[fila_ano + 1, ]))
    pos_dom  <- which(!is.na(fila_dom) & fila_dom != "")
    dominio_de <- function(col) {
      previas <- pos_dom[pos_dom <= col]
      if (length(previas) == 0) "Total" else fila_dom[max(previas)]
    }
    cols_idx  <- which(es_indice(unlist(crudo[fila_idx, ])))
    dominios  <- vapply(cols_idx, dominio_de, character(1))
    col_total <- cols_idx[dominios == "Total"]
    col_bog   <- cols_idx[grepl("^bogot", dominios, ignore.case = TRUE)]
    if (length(col_total) != 1 || length(col_bog) != 1)
      stop("En ", hoja, " no pude ubicar una sola columna para Total y para Bogotá_Cundinamarca.")

    for (col in c(col_total, col_bog)) {
      etiq <- tolower(texto(unlist(crudo[fila_idx + 1, col + 1:3])))
      if (!identical(unname(etiq), c("mensual", "año corrido", "anual")))
        stop("En ", hoja, " las columnas a la derecha del número índice no son Mensual / Año corrido / Anual.")
    }

    anio <- suppressWarnings(as.integer(col1))
    mes  <- match(tolower(texto(crudo[[2]])), meses_txt)
    fecha <- rep(as.Date(NA), nrow(crudo))
    anio_actual <- NA_integer_
    for (i in seq(fila_idx + 1, nrow(crudo))) {
      if (!is.na(anio[i])) anio_actual <- anio[i]
      if (!is.na(mes[i]))  fecha[i] <- as.Date(sprintf("%04d-%02d-01", anio_actual, mes[i]))
    }

    extraer <- function(col, ciudad) {
      v <- lapply(col + 0:3, function(j) suppressWarnings(as.numeric(texto(crudo[[j]]))))
      out <- tibble(fecha = fecha, ciudad = ciudad, v1 = v[[1]], v2 = v[[2]], v3 = v[[3]], v4 = v[[4]])
      names(out)[3:6] <- paste0(prefijo, c("_indice", "_var_mensual", "_var_acum", "_var_anual"))
      out[!is.na(out$fecha) & out$fecha >= icoced_desde, ]
    }
    bind_rows(extraer(col_total, "Total nacional"), extraer(col_bog, "Bogotá"))
  }

  partes <- lapply(names(anexos_icoced), function(p) leer_anexo(p, anexos_icoced[[p]]))
  out <- Reduce(function(x, y) full_join(x, y, by = c("fecha", "ciudad")), partes) |>
    arrange(fecha, ciudad)
  validar_icoced(out)
  out
}

# ---- módulo: base_05_ecg.R ----
# ---- 6. MÓDULO ECG (Estadísticas de cemento gris) -----------------------
# Anexo 1: despachos nacionales (toneladas)                 -> "Total nacional"
# Anexo 6: total (granel + empacado) de BOGOTÁ, D.C.         -> "Bogotá"
# Nota DANE: el área de Bogotá incluye Soacha, Funza, Chía y Mosquera.
leer_ecg <- function(ruta, desde = ecg_desde) {
  hojas <- excel_sheets(ruta)
  abrev <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")
  texto <- function(x) trimws(as.character(x))

  hoja_de <- function(nombre) {
    h <- hojas[trimws(hojas) == nombre]
    if (length(h) != 1) { print(hojas); stop("No encontré la hoja '", nombre, "' en ECG.") }
    suppressMessages(read_excel(ruta, sheet = h, col_names = FALSE, col_types = "text"))
  }
  # El año puede aparecer solo en el primer mes de cada año: se arrastra hacia abajo
  fechas_de <- function(anio, mes) {
    anio <- suppressWarnings(as.integer(anio))
    m    <- match(substr(tolower(texto(mes)), 1, 3), abrev)
    for (i in seq_along(anio)) if (is.na(anio[i]) && i > 1) anio[i] <- anio[i - 1]
    f  <- rep(as.Date(NA), length(anio))
    ok <- !is.na(anio) & !is.na(m)
    f[ok] <- as.Date(sprintf("%04d-%02d-01", anio[ok], m[ok]))
    f
  }

  # Anexo 1: Año | (vacía) | Mes | Producción | Despachos Nacionales | ...
  a1 <- hoja_de("Anexo 1")
  nac <- tibble(fecha = fechas_de(a1[[1]], a1[[3]]),
                ecg_despachos = suppressWarnings(as.numeric(a1[[5]]))) |>
    filter(!is.na(fecha), !is.na(ecg_despachos), fecha >= desde) |>
    mutate(ciudad = "Total nacional")

  # Anexo 6: Año | Mes | Departamento | Granel | Empacado | Total
  a6 <- hoja_de("Anexo 6")
  d6 <- tibble(fecha = fechas_de(a6[[1]], a6[[2]]),
               depto = toupper(texto(a6[[3]])),
               total = suppressWarnings(as.numeric(a6[[6]]))) |>
    filter(!is.na(fecha), !is.na(total), fecha >= desde)
  bog <- d6 |> filter(grepl("^BOGOT", depto)) |>
    transmute(fecha, ciudad = "Bogotá", ecg_despachos = total)

  suma_deptos <- d6 |> group_by(fecha) |> summarise(s = sum(total), .groups = "drop")
  cruce <- inner_join(nac, suma_deptos, by = "fecha")
  bn    <- merge(bog, nac, by = "fecha")

  out <- bind_rows(bog, nac[c("fecha", "ciudad", "ecg_despachos")]) |> arrange(fecha, ciudad)

  esperado <- seq(desde, max(out$fecha), by = "month")
  chequeos <- c(
    "Meses faltantes (Bogotá)"            = sum(!esperado %in% out$fecha[out$ciudad == "Bogotá"]),
    "Meses faltantes (Total nacional)"    = sum(!esperado %in% out$fecha[out$ciudad == "Total nacional"]),
    "Duplicados (fecha-ciudad)"           = sum(duplicated(out[c("fecha", "ciudad")])),
    "Suma deptos != despachos nacionales" = sum(abs(cruce$s - cruce$ecg_despachos) > 1),
    "Bogotá > Total nacional"             = sum(bn$ecg_despachos.x > bn$ecg_despachos.y)
  )
  cat("\nECG:", format(min(out$fecha), "%Y-%m"), "a", format(max(out$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(out$ciudad == "Bogotá"), "\n")
  cat("Chequeos ECG (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("ECG: hay diferencias en la validación, revísalas.")
  out
}

# ---- módulo: base_06_impo.R ----
# ---- 6b. MÓDULO IMPO (Importaciones de insumos de construcción) ---------
# Hoja Subpartidas_anio: se suma valor_importado por sector -> serie de Bogotá
#   (Edificaciones, Obras civiles y Total importaciones).
# Hoja Colombia: serie valor_importado -> Total nacional (solo total).
# Solo hay datos en los meses disponibles en el archivo; los demás quedan vacíos.
leer_impo <- function(ruta, hoja_sub = "Subpartidas_anio", hoja_nal = "Colombia",
                      hoja_bog = "Bogota1") {
  hojas <- excel_sheets(ruta)
  hoja_de <- function(n) {
    h <- hojas[trimws(hojas) == n]
    if (length(h) != 1) { print(hojas); stop("No encontré la hoja '", n, "' en Impo.") }
    h
  }
  leer <- function(n) {
    d <- read_excel(ruta, sheet = hoja_de(n))
    falta <- setdiff(c("anio", "mes", "valor_importado"), names(d))
    if (length(falta) > 0) { print(names(d)); stop("En la hoja '", n, "' faltan: ", paste(falta, collapse = ", ")) }
    d$fecha <- as.Date(sprintf("%04d-%02d-01", as.integer(d$anio), as.integer(d$mes)))
    d$valor_importado <- suppressWarnings(as.numeric(d$valor_importado))
    d
  }

  sub <- leer(hoja_sub)
  if (!"Sector" %in% names(sub)) { print(names(sub)); stop("La hoja '", hoja_sub, "' no tiene la columna Sector.") }
  sub$Sector <- trimws(as.character(sub$Sector))
  raros <- setdiff(unique(sub$Sector), c("Edificaciones", "Obras civiles"))
  if (length(raros) > 0) stop("Sectores no esperados en Subpartidas_anio: ", paste(raros, collapse = ", "))

  bog <- sub |>
    group_by(fecha) |>
    summarise(imp_edificaciones = sum(valor_importado[Sector == "Edificaciones"], na.rm = TRUE),
              imp_obras_civiles = sum(valor_importado[Sector == "Obras civiles"], na.rm = TRUE),
              imp_total         = sum(valor_importado, na.rm = TRUE),
              .groups = "drop") |>
    mutate(ciudad = "Bogotá")

  nal <- leer(hoja_nal) |>
    transmute(fecha, ciudad = "Total nacional", imp_total = valor_importado)

  out <- bind_rows(bog, nal) |> arrange(fecha, ciudad)

  chequeos <- c(
    "Duplicados (fecha-ciudad)"         = sum(duplicated(out[c("fecha", "ciudad")])),
    "Valores vacíos en imp_total"       = sum(is.na(out$imp_total)),
    "Bogotá > Total nacional"           = {
      m <- merge(bog, nal, by = "fecha"); sum(m$imp_total.x > m$imp_total.y) },
    "Total Bogotá != hoja Bogota1"      = if (any(trimws(hojas) == hoja_bog)) {
      b1 <- leer(hoja_bog); m <- merge(bog, b1, by = "fecha")
      sum(abs(m$imp_total - m$valor_importado) > 1) } else NA_integer_
  )
  cat("\nIMPO:", format(min(out$fecha), "%Y-%m"), "a", format(max(out$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(out$ciudad == "Bogotá"), "\n")
  cat("Chequeos IMPO (todos deberían ser 0; NA = hoja de contraste ausente):\n"); print(chequeos)
  if (any(chequeos > 0, na.rm = TRUE)) warning("IMPO: hay diferencias en la validación, revísalas.")
  out
}

# ---- módulo: base_07_ec.R ----
# ---- 6c. MÓDULO EC (Estadísticas de concreto premezclado, m³) -----------
# Anexo 2 (A2.1, producción según destino) -> "Total nacional":
#   col 15 Total | col 5 Vivienda (Total) | col 12 Obras civiles (Total) | col 13 Edificaciones | col 14 Otros*
# Anexo 4 (departamento "Bogotá, D.C.1")    -> "Bogotá":
#   col 8 Total | col 4 Vivienda | col 5 Obras civiles | col 6 Edificaciones | col 7 Otros*
# Nota DANE: Bogotá incluye Bogotá, Soacha, Funza, Chía y Mosquera.
leer_ec <- function(ruta, desde = ec_desde) {
  hojas <- excel_sheets(ruta)
  abrev <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")
  texto <- function(x) trimws(as.character(x))
  hoja_de <- function(nombre) {
    h <- hojas[trimws(hojas) == nombre]
    if (length(h) != 1) { print(hojas); stop("No encontré la hoja '", nombre, "' en EC.") }
    suppressMessages(read_excel(ruta, sheet = h, col_names = FALSE, col_types = "text"))
  }
  fechas_de <- function(anio, mes) {
    anio <- suppressWarnings(as.integer(anio))
    m    <- match(substr(tolower(texto(mes)), 1, 3), abrev)
    for (i in seq_along(anio)) if (is.na(anio[i]) && i > 1) anio[i] <- anio[i - 1]
    f  <- rep(as.Date(NA), length(anio))
    ok <- !is.na(anio) & !is.na(m)
    f[ok] <- as.Date(sprintf("%04d-%02d-01", anio[ok], m[ok]))
    f
  }
  num <- function(x) suppressWarnings(as.numeric(x))

  # Anexo 2: un solo bloque (producción en m³)
  a2 <- hoja_de("Anexo 2")
  nac <- tibble(fecha = fechas_de(a2[[1]], a2[[2]]),
                ec_total          = num(a2[[15]]),
                ec_vivienda       = num(a2[[5]]),
                ec_obras_civiles  = num(a2[[12]]),
                ec_edificaciones  = num(a2[[13]]),
                ec_otros          = num(a2[[14]])) |>
    filter(!is.na(fecha), !is.na(ec_total), fecha >= desde) |>
    mutate(ciudad = "Total nacional")

  # Anexo 4: Año | Mes | Departamento | Vivienda | Obras civiles | Edificaciones | Otros* | Total
  a4 <- hoja_de("Anexo 4")
  d4 <- tibble(fecha = fechas_de(a4[[1]], a4[[2]]),
               depto = toupper(texto(a4[[3]])),
               ec_vivienda      = num(a4[[4]]),
               ec_obras_civiles = num(a4[[5]]),
               ec_edificaciones = num(a4[[6]]),
               ec_otros         = num(a4[[7]]),
               ec_total         = num(a4[[8]])) |>
    filter(!is.na(fecha), !is.na(ec_total), fecha >= desde)
  bog <- d4 |> filter(grepl("^BOGOT", depto)) |>
    transmute(fecha, ciudad = "Bogotá", ec_total, ec_vivienda, ec_obras_civiles,
              ec_edificaciones, ec_otros)

  cols <- c("fecha", "ciudad", "ec_total", "ec_vivienda", "ec_obras_civiles", "ec_edificaciones", "ec_otros")
  out  <- bind_rows(bog[cols], nac[cols]) |> arrange(fecha, ciudad)

  suma_deptos <- d4 |> group_by(fecha) |> summarise(s = sum(ec_total), .groups = "drop")
  cruce <- inner_join(nac, suma_deptos, by = "fecha")
  bn    <- merge(bog, nac, by = "fecha")
  comp  <- out$ec_total - (out$ec_vivienda + out$ec_obras_civiles + out$ec_edificaciones + out$ec_otros)

  esperado <- seq(desde, max(out$fecha), by = "month")
  chequeos <- c(
    "Meses faltantes (Bogotá)"            = sum(!esperado %in% out$fecha[out$ciudad == "Bogotá"]),
    "Meses faltantes (Total nacional)"    = sum(!esperado %in% out$fecha[out$ciudad == "Total nacional"]),
    "Duplicados (fecha-ciudad)"           = sum(duplicated(out[c("fecha", "ciudad")])),
    "Total != suma de destinos"           = sum(abs(comp) > 1, na.rm = TRUE),
    "Suma deptos != total Anexo 2"        = sum(abs(cruce$s - cruce$ec_total) > 1),
    "Bogotá > Total nacional"             = sum(bn$ec_total.x > bn$ec_total.y)
  )
  cat("\nEC:", format(min(out$fecha), "%Y-%m"), "a", format(max(out$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(out$ciudad == "Bogotá"), "\n")
  cat("Chequeos EC (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("EC: hay diferencias en la validación, revísalas.")
  out
}

# ---- módulo: base_08_galeria.R ----
# ---- 6d. MÓDULO GALERÍA (mercado de vivienda nueva, Bogotá y municipios) --
# Cada hoja tiene bloques lado a lado; la fecha ("Ene. 03") está en la columna A.
#   Bloque "Total" (cols A-I)  (col B Disponibles, C # Proyectos, D Ventas Mes, G Rotac. Invent. Mes)
#   Bloque "Bogota" (cols K-S) (col N Ventas Mes)
# Ambos bloques se publican en las filas de "Bogotá"; "Total nacional" queda vacío.
# Hojas: Total, VIP, VIS (incluye VIP) y No VIS. "VIS sin VIP" = VIS - VIP.
hojas_galeria <- c(total = "Bogota y mun Mercado Total", vip = "Bogota y mun Mercado VIP",
                   vis = "Bogota y mun Mercado VIS", novis = "Bogota y mun Mercado No VIS")
galeria_desde <- as.Date("2005-01-01")

leer_galeria <- function(ruta, desde = galeria_desde) {
  hojas <- excel_sheets(ruta)
  abrev <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")
  leer_hoja <- function(nombre) {
    h <- hojas[trimws(hojas) == nombre]
    if (length(h) != 1) { print(hojas); stop("No encontré la hoja '", nombre, "' en galería.") }
    d <- suppressMessages(read_excel(ruta, sheet = h, col_names = FALSE, col_types = "text"))
    etq <- trimws(as.character(d[[1]]))
    ok  <- grepl("^[A-Za-z]{3}[.]? ?[0-9]{2}$", etq)         # "Ene. 03"
    m   <- match(tolower(substr(etq, 1, 3)), abrev)
    y   <- 2000 + suppressWarnings(as.integer(substr(etq, nchar(etq) - 1, nchar(etq))))
    ok  <- ok & !is.na(m) & !is.na(y)
    num <- function(j) suppressWarnings(as.numeric(d[[j]]))
    tibble(fecha = as.Date(sprintf("%04d-%02d-01", y[ok], m[ok])),
           disponibles = num(2)[ok], proyectos = num(3)[ok], ventas = num(4)[ok],
           rotacion = num(7)[ok], ventas_bog = num(14)[ok],
           disp_bog = num(12)[ok], proy_bog = num(13)[ok], rot_bog = num(17)[ok]) |>
      filter(fecha >= desde)
  }
  h <- lapply(hojas_galeria, leer_hoja)
  fechas <- h$total$fecha
  for (n in names(h)) if (!identical(h[[n]]$fecha, fechas))
    stop("Las fechas de la hoja '", hojas_galeria[[n]], "' no coinciden con las de la hoja Total.")

  # Todo va en las filas de "Bogotá" (las hojas son de Bogotá y municipios);
  # "Total nacional" queda vacío para esta fuente.
  #  - gal_*  : bloque "Total" (Bogotá + municipios), columnas B, C, D, G
  #  - galb_* : bloque "Bogota" (solo Bogotá): N ventas, Q rotación, M proyectos, L disponibles
  out <- tibble(fecha = fechas, ciudad = "Bogotá",
                gal_proyectos         = h$total$proyectos,
                gal_ventas            = h$total$ventas,
                gal_ventas_vip        = h$vip$ventas,
                gal_ventas_vis_sinvip = h$vis$ventas - h$vip$ventas,
                gal_ventas_vis        = h$vis$ventas,
                gal_ventas_novis      = h$novis$ventas,
                gal_disponibles       = h$total$disponibles,
                gal_rotacion          = h$total$rotacion,
                galb_ventas            = h$total$ventas_bog,
                galb_ventas_vip        = h$vip$ventas_bog,
                galb_ventas_vis_sinvip = h$vis$ventas_bog - h$vip$ventas_bog,
                galb_ventas_vis        = h$vis$ventas_bog,
                galb_ventas_novis      = h$novis$ventas_bog,
                galb_rotacion          = h$total$rot_bog,
                galb_proyectos         = h$total$proy_bog,
                galb_disponibles       = h$total$disp_bog)

  esperado <- seq(desde, max(out$fecha), by = "month")
  chequeos <- c(
    "Meses faltantes"                          = sum(!esperado %in% fechas),
    "Duplicados (fecha-ciudad)"                = sum(duplicated(out[c("fecha", "ciudad")])),
    "Celdas vacías en ventas"                  = sum(is.na(out[grep("ventas", names(out))])),
    "Total != VIS + No VIS (Bogotá y mun.)"    = sum(abs(out$gal_ventas - out$gal_ventas_vis - out$gal_ventas_novis) > 0.5),
    "Total != VIS + No VIS (solo Bogotá)"      = sum(abs(out$galb_ventas - out$galb_ventas_vis - out$galb_ventas_novis) > 0.5),
    "VIP > VIS"                                = sum(out$gal_ventas_vip > out$gal_ventas_vis) + sum(out$galb_ventas_vip > out$galb_ventas_vis),
    "Solo Bogotá > Bogotá y municipios"        = sum(out$galb_ventas > out$gal_ventas)
  )
  cat("\nGALERÍA:", format(min(out$fecha), "%Y-%m"), "a", format(max(out$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(out$ciudad == "Bogotá"), "\n")
  cat("Chequeos GALERÍA (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("GALERÍA: hay diferencias en la validación, revísalas.")
  out
}

# ---- módulo: base_09_historia.R ----
# ---- 7b. HISTORIA DESDE TU PLANTILLA (bd_construccion) ------------------
# La plantilla conserva los datos anteriores a los archivos crudos (empleo desde 2005,
# ECG desde 2005, importaciones desde 2006, concreto desde 2011, etc.). Regla:
#   - donde el archivo crudo trae dato, se usa el crudo (es el más reciente)
#   - donde no lo trae, se conserva el dato de la plantilla
# La plantilla también define los encabezados y el orden de las 70 columnas de la base.
col_letra <- function(L) sum((utf8ToInt(L) - 64) * 26^(rev(seq_len(nchar(L))) - 1))
vars_ico  <- as.vector(t(outer(names(anexos_icoced), c("_indice", "_var_mensual", "_var_acum", "_var_anual"), paste0)))
variables_base <- c(
  "area_total", "area_vivienda", "area_vis", "area_no_vis", "uni_vivienda", "uni_vis", "uni_no_vis",
  "area_otros", "dest_industria", "dest_oficinas", "dest_bodegas", "dest_comercio", "dest_hoteles",
  "dest_educacion", "dest_hospitales", "dest_admin_publica", "dest_religioso", "dest_social",
  "dest_otro_no_res",                                                    # D a V
  "ocu_construccion", "ocu_inmobiliarias", "ocu_total",                  # W a Y
  vars_ico,                                                              # Z a AS
  "ecg_despachos",                                                       # AT
  "imp_edificaciones", "imp_obras_civiles", "imp_total",                 # AU a AW
  "ec_total", "ec_vivienda", "ec_obras_civiles", "ec_edificaciones", "ec_otros",   # AX a BB
  "gal_proyectos", "gal_ventas", "gal_ventas_vip", "gal_ventas_vis_sinvip", "gal_ventas_vis",
  "gal_ventas_novis", "gal_disponibles", "gal_rotacion",                 # BC a BJ
  "galb_ventas", "galb_ventas_vip", "galb_ventas_vis_sinvip", "galb_ventas_vis", "galb_ventas_novis",
  "galb_rotacion", "galb_proyectos", "galb_disponibles")                 # BK a BR
stopifnot(length(variables_base) == col_letra("BR") - 3)

buscar_plantilla <- function() {
  for (d in unique(c(carpeta_crudos, carpeta_salida))) {
    f <- list.files(d, pattern = "^bd_construccion.*[.]xlsx$", ignore.case = TRUE, full.names = TRUE)
    if (length(f) > 0) return(f[order(file.mtime(f), decreasing = TRUE)][1])
  }
  parar(paste0("No encontré la plantilla 'bd_construccion ... .xlsx' en:\n  ", carpeta_crudos, "\n  ", carpeta_salida),
        "Copie la plantilla (historia 2005 en adelante) en datos_crudos o base_final.")
}

leer_plantilla <- function() {
  ruta  <- buscar_plantilla()
  hojas <- excel_sheets(ruta)
  hoja  <- hojas[grepl("^BD construcci", trimws(hojas), ignore.case = TRUE)]
  if (length(hoja) != 1) { print(hojas); parar("No encontré la hoja 'BD construcción mensual' en la plantilla.", "Use la plantilla original.") }
  crudo <- suppressMessages(read_excel(ruta, sheet = hoja, skip = 15, col_names = FALSE, col_types = "text"))
  enc   <- trimws(unlist(crudo[1, ], use.names = FALSE))              # fila 16 = encabezados
  if (!identical(enc[1:3], c("Periodo", "Mes", "Ciudad")) || length(enc) < col_letra("BR"))
    parar("La plantilla no tiene la estructura esperada (encabezados en la fila 16, columnas A a BR).", "Use la plantilla original sin mover filas ni columnas.")
  d <- crudo[-1, ]
  anio <- suppressWarnings(as.integer(d[[1]])); mes <- suppressWarnings(as.integer(d[[2]]))
  ok <- !is.na(anio) & !is.na(mes)
  ciudad <- ifelse(grepl("^BOGOT", toupper(trimws(d[[3]]))), "Bogotá", "Total nacional")
  h <- tibble(fecha = as.Date(sprintf("%04d-%02d-01", anio, mes)), ciudad = ciudad)[ok, ]
  for (i in seq_along(variables_base))
    h[[variables_base[i]]] <- suppressWarnings(as.numeric(d[[3 + i]]))[ok]
  cat("\nPlantilla leída:", basename(ruta), "|", format(min(h$fecha), "%Y-%m"), "a", format(max(h$fecha), "%Y-%m"), "\n")
  list(datos = h, encabezados = enc[1:col_letra("BR")])
}

unir_con_historia <- function(nueva, tol = 0.01) {
  pl <- leer_plantilla()
  h  <- pl$datos
  faltan <- setdiff(variables_base, names(nueva))
  if (length(faltan) > 0) stop("Faltan variables en las fuentes: ", paste(faltan, collapse = ", "))
  nombres_h <- setdiff(names(h), c("fecha", "ciudad"))
  names(h)[match(nombres_h, names(h))] <- paste0(nombres_h, "__h")
  m <- full_join(nueva, h, by = c("fecha", "ciudad"))

  # Comparación en los meses que tienen dato en ambos lados
  comp <- do.call(rbind, lapply(variables_base, function(v) {
    a <- m[[v]]; b <- m[[paste0(v, "__h")]]; ambos <- !is.na(a) & !is.na(b)
    data.frame(variable = v, comparados = sum(ambos), difieren = sum(abs(a[ambos] - b[ambos]) > tol),
               solo_plantilla = sum(is.na(a) & !is.na(b)), solo_nuevo = sum(!is.na(a) & is.na(b)))
  }))
  cat("\nNuevo vs. plantilla (comparados / difieren / solo en plantilla / solo en lo nuevo):\n")
  print(comp[comp$difieren > 0 | comp$solo_plantilla > 0, ], row.names = FALSE)
  cat("Variables sin ninguna diferencia:", sum(comp$difieren == 0), "de", nrow(comp), "\n")

  # Detalle: qué mes, ciudad y variable cambió (se conserva el valor nuevo)
  detalle <- do.call(rbind, lapply(variables_base, function(v) {
    a <- m[[v]]; b <- m[[paste0(v, "__h")]]
    d <- !is.na(a) & !is.na(b) & abs(a - b) > tol
    if (!any(d)) return(NULL)
    data.frame(fecha = format(m$fecha[d], "%Y-%m"), ciudad = m$ciudad[d], variable = v,
               nuevo = round(a[d], 3), plantilla = round(b[d], 3))
  }))
  if (!is.null(detalle)) {
    detalle <- detalle[order(detalle$fecha, detalle$ciudad, detalle$variable), ]
    cat("\nMeses que difieren (la base queda con el valor nuevo):\n"); print(detalle, row.names = FALSE)
  }

  for (v in variables_base) m[[v]] <- dplyr::coalesce(m[[v]], m[[paste0(v, "__h")]])
  list(base = m[setdiff(names(m), paste0(variables_base, "__h"))], encabezados = pl$encabezados)
}

# ---- módulo: base_10_union_y_exportar.R ----
# Cada fuente es una función que devuelve: fecha, ciudad + sus variables.
rutas_crudos <- lapply(archivos_crudos, function(a) exigir_archivo(file.path(carpeta_crudos, a), a))
fuentes <- list(
  elic    = leer_elic(rutas_crudos$elic),
  empleo  = leer_empleo(rutas_crudos$empleo),
  icoced  = leer_icoced(rutas_crudos$icoced),
  ecg     = leer_ecg(rutas_crudos$ecg),
  impo    = leer_impo(rutas_crudos$impo),
  ec      = leer_ec(rutas_crudos$ec),
  galeria = leer_galeria(rutas_crudos$galeria)
)

# ---- 8. UNIR Y VALIDAR --------------------------------------------------
union <- unir_con_historia(Reduce(function(x, y) full_join(x, y, by = c("fecha", "ciudad")), fuentes))
encabezados_base <- union$encabezados
base <- union$base |>
  filter(fecha >= inicio_serie) |>
  # Primero toda la serie de Bogotá y después toda la de Total nacional
  arrange(match(ciudad, c("Bogotá", "Total nacional")), fecha)
if (limitar_a_elic) base <- filter(base, fecha <= max(fuentes$elic$fecha))
base <- mutate(base, anio    = as.integer(format(fecha, "%Y")),
                     mes_num = as.integer(format(fecha, "%m")))

cat("\nContinuidad de la serie:\n")
n_faltantes <- validar_continuidad(base)

# ---- 9. CONTROLES UNIFICADOS (CRITICO detiene la exportación) -------------
cat("\nControles de la base:\n")
control("Serie mensual completa (sin meses faltantes)", n_faltantes == 0, "CRITICO", paste(n_faltantes, "mes(es) faltante(s)"))
control("Sin filas repetidas (fecha y ciudad)", !anyDuplicated(base[c("fecha", "ciudad")]) > 0, "CRITICO")
control("Solo Bogotá y Total nacional", all(base$ciudad %in% c("Bogotá", "Total nacional")), "CRITICO")
pos_bog <- which(base$ciudad == "Bogotá")
control("Bogotá primero y contiguo, luego Total nacional", length(pos_bog) > 0 && pos_bog[1] == 1 && all(diff(pos_bog) == 1), "CRITICO")
control("Las 70 columnas de la plantilla", length(encabezados_base) == 70 && length(variables_base) + 3 == 70, "CRITICO")
fin_bog <- max(base$fecha[base$ciudad == "Bogotá"]); fin_nac <- max(base$fecha[base$ciudad == "Total nacional"])
control("Bogotá y Total nacional terminan el mismo mes", fin_bog == fin_nac, "ADVERTENCIA", paste(format(fin_bog, "%Y-%m"), "vs", format(fin_nac, "%Y-%m")))
ult_dato <- sapply(variables_base, function(v) { k <- which(!is.na(base[[v]]) & base$ciudad == "Bogotá"); if (length(k)) max(base$fecha[k]) else NA })
ult_dato <- as.Date(ult_dato, origin = "1970-01-01")
sin_dato_reciente <- names(ult_dato)[is.na(ult_dato) | ult_dato < fin_bog - 365]
control("Series de Bogotá con dato en los últimos 12 meses", length(sin_dato_reciente) == 0, "ADVERTENCIA",
        paste("sin dato reciente:", paste(sin_dato_reciente, collapse = ", ")))
cat("Último mes de la base (Bogotá):", format(fin_bog, "%Y-%m"), "\n")
cerrar_criticos()                                   # si algo CRITICO falló, no se escribe nada

# ---- 10. EXPORTAR CON LOS ENCABEZADOS Y EL ORDEN DE LA PLANTILLA ----------
# Ciudad se escribe "Bogota" (sin tilde), igual que en la plantilla y en las fórmulas del informe.
salida <- base[c("anio", "mes_num", "ciudad", variables_base)]
salida$ciudad <- ifelse(salida$ciudad == "Bogotá", "Bogota", salida$ciudad)
names(salida) <- encabezados_base
ruta_salida <- file.path(carpeta_salida, archivo_salida)
verificar_cerrado(ruta_salida)
write_xlsx(list(Base = salida), ruta_salida)
cat("\nGuardado en:", ruta_salida, "\n")

# ---- 11. MESES DE REFERENCIA PARA COMPARAR CON EL EXCEL -------------------
cat("\nMeses de referencia:\n")
meses_ref <- as.Date(c("2005-01-01", "2009-04-01", "2015-03-01", "2022-01-01", format(fin_bog - 365, "%Y-%m-01"), format(fin_bog, "%Y-%m-01")))
print(as.data.frame(base[base$fecha %in% meses_ref,
      c("fecha", "ciudad", "area_total", "area_vis", "ocu_construccion", "ico_tot_indice", "ecg_despachos", "imp_total", "ec_total", "ec_vivienda", "ec_obras_civiles", "ec_edificaciones", "ec_otros",
      "gal_proyectos", "gal_ventas", "gal_ventas_vip", "gal_ventas_vis_sinvip", "gal_ventas_vis", "gal_ventas_novis",
      "gal_disponibles", "gal_rotacion", "galb_ventas", "galb_ventas_vip", "galb_ventas_vis_sinvip", "galb_ventas_vis", "galb_ventas_novis")]))
archivos_generados <- ruta_salida
    })
  }, salidas = quote(archivos_generados))
}

# ===================== PASO 2: INFORME =====================
if (ejecutar_el_informe && estado_base != "FALLIDO") {
  iniciar_corrida("informe", ruta_proyecto(.raiz, carpeta_salidas_corrida))
  archivos_generados <- character()
  estado_informe <- ejecutar_protegido(function() {
    instalar_paquetes(c("readxl", "openxlsx"))
    cat("Carpeta del proyecto:", .raiz, "\n")
    verificar_cerrado(file.path(carpeta_informe, archivo_nuevo))      # antes de procesar nada
    en_global({
# ---- módulo: informe_01_base_y_corte.R ----
# ---- 2. LEER LA BASE Y COMPROBAR SU DISPOSICIÓN -------------------------
ruta_base <- file.path(carpeta_base, archivo_base)
if (!file.exists(ruta_base)) parar(paste0("No encuentro la base: ", ruta_base),
  "Corra primero la base con construccion_mensual.R (ejecutar_la_base = TRUE; genera base_construccion_bogota.xlsx en la carpeta base_final) o revise la configuración de carpeta_base.")
base <- as.data.frame(read_excel(ruta_base, sheet = "Base"), check.names = FALSE)
if (!identical(names(base)[1:3], c("Periodo", "Mes", "Ciudad"))) parar("La base no tiene Periodo / Mes / Ciudad en las columnas A:C.", "Use la base generada por construccion_mensual.R sin modificar sus encabezados.")
if (ncol(base) != 70) parar(paste0("La base debería tener 70 columnas (A a BR) y tiene ", ncol(base), "."), "Vuelva a generar la base con construccion_mensual.R; no agregue ni quite columnas.")

# Las fórmulas del informe apuntan a filas fijas: Bogotá empieza en la fila 17 con enero de 2005
esp_bog <- which(base$Ciudad == "Bogota")
if (length(esp_bog) == 0 || esp_bog[1] != 1 || any(diff(esp_bog) != 1))
  parar("En la base, las filas de 'Bogota' deben ir primero y juntas.", "Vuelva a generar la base con construccion_mensual.R; no la reordene a mano.")
n_mes <- (base$Periodo[esp_bog] - 2005) * 12 + base$Mes[esp_bog]
if (!identical(as.integer(n_mes), seq_along(esp_bog))) parar("La serie de Bogota debe ser mensual y completa desde enero de 2005.", "Revise la base: faltan o sobran meses. Regenérela con construccion_mensual.R (ejecutar_la_base = TRUE).")
cat("Base leída:", nrow(base), "filas |", length(esp_bog), "meses de Bogota\n")


# ---- 2b. MES DE CORTE AUTOMÁTICO ----------------------------------------
# Último mes con dato en cada columna de la base (Bogotá); el corte es el más antiguo de ellos.
# Se ignoran columnas sin dato en los últimos 12 meses (series suspendidas).
bog <- base[esp_bog, ]
ult <- sapply(4:ncol(bog), function(j) { v <- suppressWarnings(as.numeric(bog[[j]])); k <- which(!is.na(v)); if (length(k)) max(k) else NA })
names(ult) <- names(bog)[4:ncol(bog)]
ult <- ult[!is.na(ult) & ult >= max(ult, na.rm = TRUE) - 12]
corte_idx <- min(ult)
corte_auto_anio <- 2005 + (corte_idx - 1) %/% 12; corte_auto_mes <- (corte_idx - 1) %% 12 + 1
cat("Mes de corte automático:", corte_auto_mes, "/", corte_auto_anio, "\n  Series que lo limitan:\n")
cat("  ", paste(names(ult)[ult == corte_idx], collapse = " | "), "\n")
control("Todas las series llegan al mismo mes", max(ult) == corte_idx, "ADVERTENCIA",
        paste0("el corte automatico (", corte_auto_mes, "/", corte_auto_anio, ") lo limitan: ", paste(names(ult)[ult == corte_idx], collapse = " | ")))
if (is.null(mes_corte))  mes_corte  <- corte_auto_mes
if (is.null(anio_corte)) anio_corte <- corte_auto_anio

# ---- módulo: informe_02_modelo.R ----
# ---- 3. CARGAR EL INFORME MODELO ----------------------------------------
ruta_modelo <- file.path(carpeta_informe, archivo_modelo)
if (!file.exists(ruta_modelo)) parar(paste0("No encuentro el informe modelo: ", ruta_modelo), "Copie el informe del mes anterior en la carpeta informe con el nombre indicado en archivo_modelo.")
wb <- suppressWarnings(loadWorkbook(ruta_modelo))
original_hojas <- names(wb)
if (is.null(hojas_a_generar)) hojas_a_generar <- original_hojas

# Hojas que se conservan (el resto se quita)
faltantes <- setdiff(hojas_a_generar, names(wb))
if (length(faltantes) > 0) parar(paste0("El modelo no tiene las hojas: ", paste(faltantes, collapse = ", ")), "Revise hojas_a_generar o use el informe modelo correcto.")
for (h in setdiff(names(wb), hojas_a_generar)) removeWorksheet(wb, h)

# ---- 4. HOJA INTERNA CON LA BASE ----------------------------------------
addWorksheet(wb, hoja_bd)
writeData(wb, hoja_bd, base, startRow = 16, startCol = 1, colNames = TRUE)
setColWidths(wb, hoja_bd, cols = 1:3, widths = c(9, 6, 16))

# ---- 5. CAMBIAR LOS VÍNCULOS EXTERNOS POR LA HOJA INTERNA ----------------
patron <- "'\\[[0-9]+\\]BD construcci[^ ]+ mensual'!"   # sin depender de la tilde / codificación
nuevo  <- paste0("'", hoja_bd, "'!")
cambiadas <- 0
for (i in seq_along(wb$worksheets)) {
  f <- wb$worksheets[[i]]$sheet_data$f
  if (length(f) == 0) next
  k <- !is.na(f) & grepl(patron, f)
  cambiadas <- cambiadas + sum(k)
  f[k] <- gsub(patron, nuevo, f[k])
  wb$worksheets[[i]]$sheet_data$f <- f
}
cat("Fórmulas conectadas a la hoja interna:", cambiadas, "\n")
if (cambiadas == 0) parar("No encontré fórmulas con vínculo externo a la BD.", "Use como modelo el informe original (con vínculos a la BD), no un informe ya generado por este script.")

# ---- módulo: informe_03_parametros_titulos.R ----
# ---- 5b. MES DE CORTE: parámetros y títulos ------------------------------
meses_es <- c("enero","febrero","marzo","abril","mayo","junio","julio","agosto","septiembre","octubre","noviembre","diciembre")
fm   <- "Fechas Mensual"
hoja_nombre <- function(patron) { h <- names(wb)[grepl(patron, trimws(names(wb)))]; if (length(h)) h[1] else NA }
if (fm %in% names(wb)) {
  mes_ant  <- as.integer(read_excel(ruta_modelo, sheet = fm, range = "C3", col_names = FALSE)[[1]])
  anio_ant <- as.integer(read_excel(ruta_modelo, sheet = fm, range = "C4", col_names = FALSE)[[1]])
  cat("Mes de corte del modelo:", meses_es[mes_ant], anio_ant, "-> informe:", meses_es[mes_corte], anio_corte, "\n")
  control("El mes de corte no es anterior al del modelo", anio_corte * 12 + mes_corte >= anio_ant * 12 + mes_ant, "CRITICO",
          paste0("modelo: ", meses_es[mes_ant], " ", anio_ant, " | corte: ", meses_es[mes_corte], " ", anio_corte,
                 ". Use como modelo el informe de un mes anterior al corte, o fije mes_corte/anio_corte."))
  cerrar_criticos()
  if (mes_corte != mes_ant || anio_corte != anio_ant) {
    # 1) parámetros numéricos
    trim <- c("I","II","III","IV")[ceiling(mes_corte / 3)]
    writeData(wb, fm, trim, xy = c(3, 2)); writeData(wb, fm, mes_corte, xy = c(3, 3))
    writeData(wb, fm, anio_corte, xy = c(3, 4)); writeData(wb, fm, mes_corte, xy = c(13, 5))
    params <- list(list("^Resumen licencias", 12, 11, mes_corte), list("^Resumen empleo", 15, 12, mes_corte),
                   list("^Resumen Venta", 16, 10, mes_corte), list("^Resumen costos", 12, 13, mes_corte),
                   list("^Resumen costos", 15, 14, anio_corte),
                   list("^Hist.rico (proyectos|ventas|oferta|rotaci)", 19, 9, mes_corte))
    for (par in params) for (h in names(wb)[grepl(par[[1]], trimws(names(wb)))])
      writeData(wb, h, par[[4]], xy = c(par[[2]], par[[3]]))
    # 2) títulos: se reemplaza dentro de las cadenas compartidas (conserva superíndices y formato)
    m3 <- function(m, a) { k <- ((m - 3):(m - 1)) %% 12 + 1; list(m = meses_es[(m - 3) %% 12 + 1], a = if (m <= 2) a - 1 else a) }
    ini_a <- m3(mes_ant, anio_ant); ini_n <- m3(mes_corte, anio_corte)
    reemplazos <- list(
      c(paste0("(en Bogot.*?<t[^>]*>) ", meses_es[mes_ant]), paste0("\\1 ", meses_es[mes_corte])))   # Venta Vivienda (conserva el superíndice)
    # Títulos que se escriben directo en su celda
    escribir_titulo <- function(patron, col, fila, texto) {
      for (h in names(wb)[grepl(patron, trimws(names(wb)))]) writeData(wb, h, texto, xy = c(col, fila))
    }
    escribir_titulo("^Resumen licencias", 6, 33, paste0("porcentaje ", meses_es[mes_corte], " ", anio_corte))
    escribir_titulo("^Resumen costos", 2, 22, paste0(meses_es[mes_corte], " de ", anio_corte))
    escribir_titulo("^Resumen empleo", 3, 9, paste0("miles de personas, trimestre m\u00f3vil  ", ini_n$m, " ", ini_n$a, " - ", meses_es[mes_corte], " ", anio_corte))
    # Fórmulas que apuntan a la fila del mes en 'Fechas Mensual' (p. ej. 'Fechas Mensual'!F13 = agosto)
    fila_ant <- 5 + mes_ant; fila_nue <- 5 + mes_corte; n_ref <- 0
    for (i in seq_along(wb$worksheets)) {
      f <- wb$worksheets[[i]]$sheet_data$f
      if (length(f) == 0) next
      pat_fm <- paste0("(Fechas Mensual'!\\$?[A-Z]+\\$?)", fila_ant, "(?![0-9])")
      k <- !is.na(f) & grepl(pat_fm, f, perl = TRUE)
      if (any(k)) { f[k] <- gsub(pat_fm, paste0("\\1", fila_nue), f[k], perl = TRUE); n_ref <- n_ref + sum(k); wb$worksheets[[i]]$sheet_data$f <- f }
    }
    cat("  Referencias a 'Fechas Mensual' movidas a la fila del mes:", n_ref, "\n")
    ss <- wb$sharedStrings
    for (r in reemplazos) {
      k <- grepl(r[1], ss, useBytes = TRUE)
      if (any(k)) ss[k] <- gsub(r[1], r[2], ss[k], useBytes = TRUE) else cat("  (no encontré el texto: ", r[1], ")\n")
    }
    ym <- fecha_publicacion; mp <- meses_es[as.integer(substr(ym, 6, 7))]; ap <- substr(ym, 1, 4)
    k <- grepl("Fecha de Publicaci", ss, fixed = TRUE, useBytes = TRUE)
    ss[k] <- sub("(Fecha de Publicaci[^:]*: )[^<]+", paste0("\\1", mp, " de ", ap), ss[k], useBytes = TRUE)
    attributes(ss) <- attributes(wb$sharedStrings)
    wb$sharedStrings <- ss
  }
}

# ---- módulo: informe_04_avance_mensual.R ----
# ---- 5c. AVANCE MENSUAL: filas nuevas, celda del mes y gráficos -----------
# En las 14 hojas mensuales (Despachos cemento ... Histórico licencias otros dest) el informe usa un área
# auxiliar N:R (año, mes, dato de la base, fecha, promedio de 12 meses), una matriz año x mes (columnas C:H,
# filas 13-24) y gráficos con ventana móvil. Por cada mes nuevo: se agrega una fila al área auxiliar,
# se llena la celda del mes en la matriz y la ventana de los gráficos se corre una fila.
desplazar <- function(fml, j) {            # suma j filas a las referencias relativas (no toca $fila ni textos entre comillas)
  mover <- function(x) {
    g <- gregexpr("(?<![A-Za-z0-9_.$])\\$?[A-Z]{1,3}[0-9]+(?![0-9(A-Za-z_])", x, perl = TRUE)
    regmatches(x, g) <- lapply(regmatches(x, g), function(tk)
      paste0(sub("[0-9]+$", "", tk), as.integer(sub("^\\$?[A-Z]+", "", tk)) + j))
    x
  }
  m <- gregexpr("'[^']*'|\"[^\"]*\"", fml)
  trozos <- regmatches(fml, m, invert = TRUE)[[1]]
  citas  <- regmatches(fml, m)[[1]]
  res <- mover(trozos[1])
  for (q in seq_along(citas)) res <- paste0(res, citas[q], mover(trozos[q + 1]))
  res
}
texto_f <- function(x) {                   # texto de la fórmula dentro del XML <f ...>texto</f>
  if (is.na(x) || !grepl("</f>$", x)) return(NA_character_)
  t <- sub("^<f[^>]*>(.*)</f>$", "\\1", x)
  if (!nzchar(t)) return(NA_character_)
  t <- gsub("&lt;", "<", t, fixed = TRUE); t <- gsub("&gt;", ">", t, fixed = TRUE)
  t <- gsub("&quot;", "\"", t, fixed = TRUE); t <- gsub("&apos;", "'", t, fixed = TRUE)
  gsub("&amp;", "&", t, fixed = TRUE)
}
# Fórmula de la celda (fila r, columna cc) como texto; si es una fórmula compartida "seguidora" se reconstruye desde la maestra
formula_celda <- function(sd, r, cc) {
  kk <- which(sd$rows == r & sd$cols == cc)
  if (length(kk) == 0 || is.na(sd$f[kk[1]])) return(NA_character_)
  x <- sd$f[kk[1]]; t <- texto_f(x)
  if (!is.na(t)) return(t)
  si <- sub("^.*si=\"([0-9]+)\".*$", "\\1", x)
  if (!grepl("t=\"shared\"", x) || identical(si, x)) return(NA_character_)
  km <- which(!is.na(sd$f) & grepl(paste0("^<f t=\"shared\"[^>]*si=\"", si, "\"[^>]*>[^<]"), sd$f) & grepl("ref=", sd$f))
  if (length(km) == 0) return(NA_character_)
  km <- km[1]
  if (sd$cols[km] != cc) return(NA_character_)
  desplazar(texto_f(sd$f[km]), r - sd$rows[km])
}
copiar_estilo <- function(hoja, r_de, r_a, cols) {
  for (so in wb$styleObjects) if (identical(so$sheet, hoja)) for (cc in cols)
    if (any(so$rows == r_de & so$cols == cc)) addStyle(wb, hoja, so$style, rows = r_a, cols = cc, stack = FALSE)
}
estilo_de <- function(hoja, r, cc) {       # estilo vigente de una celda (el último objeto que la cubre)
  est <- NULL
  for (so in wb$styleObjects) if (identical(so$sheet, hoja) && any(so$rows == r & so$cols == cc)) est <- so$style
  est
}

# Cambia <c:max/><c:min/> SOLO dentro del eje de fechas (<c:dateAx>); f recibe (max, min) y devuelve c(max, min)
limites_eje_fecha <- function(x, f) {
  g <- gregexpr("(?s)<c:dateAx>.*?</c:dateAx>", x, perl = TRUE, useBytes = TRUE)
  if (g[[1]][1] == -1) return(x)
  regmatches(x, g) <- lapply(regmatches(x, g), function(bl) vapply(bl, function(b) {
    m <- regmatches(b, regexpr("<c:max val=\"[0-9]+\"/><c:min val=\"[0-9]+\"/>", b, useBytes = TRUE))
    if (length(m) == 0) return(b)
    mx <- as.numeric(sub("^<c:max val=\"([0-9]+)\".*$", "\\1", m)); mn <- as.numeric(sub("^.*<c:min val=\"([0-9]+)\"/>$", "\\1", m))
    nv <- f(mx, mn)
    sub(m, sprintf("<c:max val=\"%d\"/><c:min val=\"%d\"/>", as.integer(nv[1]), as.integer(nv[2])), b, fixed = TRUE, useBytes = TRUE)
  }, ""))
  x
}
serie_fecha <- function(y, m) as.numeric(as.Date(sprintf("%04d-%02d-01", y, m)) - as.Date("1899-12-30"))
idx_corte  <- anio_corte * 12 + mes_corte
ventanas   <- NULL                          # (última fila del área auxiliar, meses nuevos) de cada hoja
cat("\nAvance mensual del informe:\n")
for (hoja in names(wb)) {
  i <- match(hoja, names(wb)); sd <- wb$worksheets[[i]]$sheet_data
  kp <- which(sd$cols == 16 & sd$rows >= 14 & !is.na(sd$f) & grepl(hoja_bd, sd$f, fixed = TRUE))
  if (length(kp) == 0) next
  r0 <- max(sd$rows[kp])
  kq <- which(sd$rows == r0 & sd$cols == 17)
  kr <- which(sd$rows == r0 & sd$cols == 18)
  if (r0 < 50 || length(kq) == 0 || is.na(sd$v[kq]) || length(kr) == 0 || is.na(sd$f[kr])) next   # solo hojas con área auxiliar mensual
  f0   <- as.Date(as.numeric(sd$v[kq]), origin = "1899-12-30")
  idx0 <- as.integer(format(f0, "%Y")) * 12 + as.integer(format(f0, "%m"))
  k    <- idx_corte - idx0
  if (k <= 0) { cat(sprintf("  %-34s al día (%s)\n", hoja, format(f0, "%Y-%m"))); next }
  anios <- suppressMessages(as.integer(unlist(read_excel(ruta_modelo, sheet = hoja, range = "B11:K11", col_names = FALSE))))
  for (j in seq_len(k)) {
    r_new <- r0 + j
    fm_new <- seq(f0, by = "month", length.out = j + 1)[j + 1]
    a_new <- as.integer(format(fm_new, "%Y")); m_new <- as.integer(format(fm_new, "%m"))
    if ((a_new - 2005) * 12 + m_new > length(esp_bog)) parar(paste0("La base no llega hasta ", format(fm_new, "%Y-%m"), " en Bogota."), "Actualice la base (construccion_mensual.R) o fije mes_corte/anio_corte.")
    for (cc in c(14, 15, 16, 18)) {          # N año, O mes, P dato de la base, R promedio 12 meses
      kk <- which(sd$rows == r0 & sd$cols == cc)
      ft <- formula_celda(sd, r0, cc)
      if (is.na(ft) && cc == 14 && length(kk) && !is.na(sd$f[kk[1]])) ft <- paste0("+YEAR(Q", r0, ")")
      if (is.na(ft) && cc == 15 && length(kk) && !is.na(sd$f[kk[1]])) ft <- paste0("+MONTH(Q", r0, ")")
      if (is.na(ft)) { if (length(kk) && !is.na(sd$f[kk[1]])) advertir( hoja, "fila", r0, "columna", cc, "sin texto de fórmula\n"); next }
      writeFormula(wb, hoja, desplazar(ft, j), startCol = cc, startRow = r_new)
    }
    writeData(wb, hoja, as.numeric(fm_new - as.Date("1899-12-30")), startCol = 17, startRow = r_new, colNames = FALSE)   # serie de fecha; el formato mmm-yy se copia de la fila anterior
    copiar_estilo(hoja, r0, r_new, 14:18)
    pos <- match(a_new, anios)               # columna del año en la matriz; fila = 12 + mes
    if (is.na(pos)) advertir( hoja, "- no hay columna para el año", a_new, "en la matriz; agrégala a mano\n")
    else writeFormula(wb, hoja, paste0("P", r_new, "/1000"), startCol = pos + 1, startRow = 12 + m_new)
  }
  # Resaltado del mes vigente (relleno azul en I:K de la fila del mes): pasa al mes nuevo; el anterior vuelve al formato normal
  m0 <- as.integer(format(f0, "%m")); a0 <- as.integer(format(f0, "%Y"))
  if (a0 == anio_corte) {
    r_viejo <- 12 + m0; r_nuevo <- 12 + mes_corte
    r_normal <- if (m0 > 1) r_viejo - 1 else r_viejo + 1
    resaltado <- lapply(9:11, function(cc) estilo_de(hoja, r_viejo, cc))     # estilos leídos ANTES de cambiar nada
    normal    <- lapply(9:11, function(cc) estilo_de(hoja, r_normal, cc))
    for (q in 1:3) {
      if (!is.null(normal[[q]]))    addStyle(wb, hoja, normal[[q]],    rows = r_viejo, cols = 8 + q, stack = FALSE)
      if (!is.null(resaltado[[q]])) addStyle(wb, hoja, resaltado[[q]], rows = r_nuevo, cols = 8 + q, stack = FALSE)
    }
  } else advertir( hoja, "- cambio de año: mueve el resaltado de I:K a mano\n")
  ventanas <- rbind(ventanas, c(r0, k))
  cat(sprintf("  %-34s +%d mes(es): filas %d a %d\n", hoja, k, r0 + 1, r0 + k))
}
# Gráficos: la ventana ($Q$a:$Q$fin y $R$a:$R$fin) se corre k filas
if (!is.null(ventanas)) {
  if (nrow(unique(ventanas)) != 1) {
    advertir("las hojas mensuales no terminan en la misma fila; los gráficos no se actualizaron\n")
  } else {
    fin <- ventanas[1, 1]; k <- ventanas[1, 2]; n_graf <- 0
    pat <- paste0("\\$[QR]\\$[0-9]+:\\$[QR]\\$", fin, "(?![0-9])")
    for (nm in names(wb$charts)[grepl("^chart[0-9]+[.]xml$", names(wb$charts))]) {
      ch <- wb$charts[[nm]]
      x  <- rawToChar(readBin(ch, "raw", file.info(ch)$size))
      g  <- gregexpr(pat, x, perl = TRUE, useBytes = TRUE)
      if (g[[1]][1] == -1) next
      regmatches(x, g) <- lapply(regmatches(x, g), function(tk) vapply(tk, function(t) {
        c1 <- sub("^\\$([QR]).*$", "\\1", t); c2 <- sub("^.*:\\$([QR]).*$", "\\1", t)
        a  <- as.integer(sub("^\\$[QR]\\$([0-9]+):.*$", "\\1", t))
        paste0("$", c1, "$", a + k, ":$", c2, "$", fin + k) }, ""))
      # El eje horizontal (fechas) tiene mínimo y máximo fijos: se corren los mismos k meses (solo en el eje de fechas)
      mover_fecha <- function(serie) as.numeric(seq(as.Date(serie, origin = "1899-12-30"), by = "month", length.out = k + 1)[k + 1] - as.Date("1899-12-30"))
      x <- limites_eje_fecha(x, function(mx, mn) c(mover_fecha(mx), mover_fecha(mn)))
      writeBin(charToRaw(x), ch); n_graf <- n_graf + 1
    }
    cat("  Gráficos con la ventana corrida", k, "mes(es):", n_graf, "\n")
  }
}

# ---- módulo: informe_05_limpieza_y_ejes.R ----
# Quitar los vínculos externos que ya no se usan (evita el aviso "actualizar vínculos")
wb$externalLinks     <- NULL
wb$externalLinksRels <- NULL
wb$workbook$externalReferences <- NULL
wb$workbook.xml.rels <- wb$workbook.xml.rels[!grepl("externalLink", wb$workbook.xml.rels, fixed = TRUE)]
if (!is.null(wb$Content_Types)) wb$Content_Types <- wb$Content_Types[!grepl("externalLink", wb$Content_Types, fixed = TRUE)]

# Nombres definidos rotos o ligados a hojas quitadas (Excel los marcaría como error)
dn <- wb$workbook$definedNames
quitar <- grepl("#REF!", dn, fixed = TRUE) | grepl("\\[[0-9]+\\]", dn)
if (length(hojas_a_generar) < length(original_hojas)) quitar <- quitar | grepl("localSheetId", dn, fixed = TRUE)
wb$workbook$definedNames <- dn[!quitar]


# Relaciones a partes que openxlsx no escribe (configuración de impresora, notas VML, dibujos vacíos):
# se quitan para que Excel no pida "reparar" el archivo
for (i in seq_along(wb$worksheets)) {
  ps <- wb$worksheets[[i]]$pageSetup
  if (length(ps) > 0) wb$worksheets[[i]]$pageSetup <- gsub(" r:id=\"[^\"]*\"", "", ps)
  if (i <= length(wb$worksheets_rels)) {
    rl <- unlist(wb$worksheets_rels[[i]])
    if (!is.null(rl)) {
      tiene_dib <- i <= length(wb$drawings) && any(nzchar(unlist(wb$drawings[[i]])))
      mal <- grepl("vmlDrawing|printerSettings", rl) | (grepl("relationships/drawing\"", rl) & !tiene_dib)
      wb$worksheets_rels[[i]] <- as.list(rl[!mal])
    }
  }
}

# Gráficos "mismo mes de cada año" (hojas Histórico de ventas/oferta/rotación y Resumen Venta Vivienda):
# el eje de fechas tiene límites fijos; se ajustan al mes de corte (primer año y último año de la tabla)
h_hist <- names(wb)[grepl("^Hist.rico (proyectos|ventas|oferta|rotaci)", trimws(names(wb)))][1]
h_vent <- names(wb)[grepl("^Resumen Venta", trimws(names(wb)))][1]
anios_h <- if (!is.na(h_hist)) suppressMessages(as.integer(unlist(read_excel(ruta_modelo, sheet = h_hist, range = "Q15:Q20", col_names = FALSE)))) else NA
anios_v <- if (!is.na(h_vent)) suppressMessages(as.integer(unlist(read_excel(ruta_modelo, sheet = h_vent, range = "Q11:U11", col_names = FALSE)))) else NA
n_ejes <- 0
for (nm in names(wb$charts)[grepl("^chart[0-9]+[.]xml$", names(wb$charts))]) {
  ch <- wb$charts[[nm]]
  x  <- rawToChar(readBin(ch, "raw", file.info(ch)$size))
  an <- if (grepl("\\$R\\$15:\\$R\\$20", x, useBytes = TRUE)) anios_h else if (grepl("\\$Q\\$12:\\$U\\$12", x, useBytes = TRUE)) anios_v else NA
  if (anyNA(an)) next
  x2 <- limites_eje_fecha(x, function(mx, mn) c(serie_fecha(max(an), mes_corte), serie_fecha(min(an), mes_corte)))
  if (!identical(x, x2)) { writeBin(charToRaw(x2), ch); n_ejes <- n_ejes + 1 }
}
cat("  Gráficos anuales con el eje de fechas ajustado al mes de corte:", n_ejes, "\n")

# ---- módulo: informe_06_ocultar_y_guardar.R ----
# ---- 5e. OCULTAR EL ÁREA AUXILIAR (sin borrar nada) -----------------------
# Se ocultan las columnas a la derecha del área de impresión de cada hoja y la hoja "Fechas Mensual".
# Las fórmulas siguen funcionando. Para verlas: seleccionar columnas > clic derecho > Mostrar; hoja > Mostrar.
n_ocultas <- 0
if (ocultar_auxiliar) {
  dn <- wb$workbook$definedNames
  limite_impresion <- setNames(rep(12L, length(names(wb))), names(wb))           # por defecto: hasta la columna L
  for (d in dn[grepl("_xlnm.Print_Area", dn, fixed = TRUE) & grepl("localSheetId", dn, fixed = TRUE)]) {
    id  <- as.integer(sub("^.*localSheetId=\"([0-9]+)\".*$", "\\1", d)) + 1L
    der <- sub("^.*\\$([A-Z]+)\\$[0-9]+<.*$", "\\1", d)
    if (id <= length(original_hojas) && length(hojas_a_generar) == length(original_hojas) && der != d)
      limite_impresion[id] <- as.integer(sum((utf8ToInt(der) - 64) * 26^(rev(seq_len(nchar(der))) - 1)))
  }
  for (h in names(wb)) {
    if (h == hoja_bd) next
    if (trimws(h) == fm) { sheetVisibility(wb)[match(h, names(wb))] <- "hidden"; n_ocultas <- n_ocultas + 1; next }
    sd <- wb$worksheets[[match(h, names(wb))]]$sheet_data
    con_dato <- which(!is.na(sd$f) | !is.na(sd$v))
    if (length(con_dato) == 0) next
    ult <- max(sd$cols[con_dato]); lim <- limite_impresion[[h]]
    if (ult > lim) {
      setColWidths(wb, h, cols = (lim + 1):(ult + 4), widths = 9, hidden = TRUE)
      n_ocultas <- n_ocultas + 1
    }
  }
  # Los gráficos deben seguir dibujando datos que están en columnas ocultas
  for (nm in names(wb$charts)[grepl("^chart[0-9]+[.]xml$", names(wb$charts))]) {
    ch <- wb$charts[[nm]]; x <- rawToChar(readBin(ch, "raw", file.info(ch)$size))
    x2 <- gsub("<c:plotVisOnly val=\"1\"/>", "<c:plotVisOnly val=\"0\"/>", x, fixed = TRUE, useBytes = TRUE)
    if (!identical(x, x2)) writeBin(charToRaw(x2), ch)
  }
}
cat("  Hojas con área auxiliar oculta:", n_ocultas, if (ocultar_auxiliar) "" else "(ocultar_auxiliar = FALSE)", "\n")

# Quitar los valores guardados (caché) de las fórmulas y de los gráficos: así no puede verse el mes anterior
# (p. ej. "agosto") si el visor no recalcula; Excel los vuelve a calcular al abrir.
for (i in seq_along(wb$worksheets)) {
  sd <- wb$worksheets[[i]]$sheet_data
  k <- which(!is.na(sd$f))
  if (length(k) > 0) { sd$v[k] <- NA_character_; wb$worksheets[[i]]$sheet_data <- sd }
}
for (nm in names(wb$charts)[grepl("^chart[0-9]+[.]xml$", names(wb$charts))]) {
  ch <- wb$charts[[nm]]
  x  <- rawToChar(readBin(ch, "raw", file.info(ch)$size))
  x2 <- gsub("(?s)<c:(num|str)Cache>.*?</c:(num|str)Cache>", "", x, perl = TRUE, useBytes = TRUE)
  if (!identical(x, x2)) writeBin(charToRaw(x2), ch)
}

# Obligar a Excel a recalcular todo al abrir (los valores guardados de las fórmulas viejas quedarían del mes anterior)
wb$workbook$calcPr <- "<calcPr calcId=\"191029\" fullCalcOnLoad=\"1\"/>"

# ---- 6. GUARDAR ---------------------------------------------------------
ruta_nuevo <- file.path(carpeta_informe, archivo_nuevo)
verificar_cerrado(ruta_nuevo)
saveWorkbook(wb, ruta_nuevo, overwrite = TRUE)
cat("\nGuardado en:", ruta_nuevo, "\n")
      control("Informe nuevo guardado", file.exists(ruta_nuevo), "CRITICO")
      archivos_generados <- ruta_nuevo
    })
  }, salidas = quote(archivos_generados))
}
cat("\nBase:", estado_base, "| Informe:", estado_informe, "\n")
if (!interactive() && any(c(estado_base, estado_informe) == "FALLIDO")) quit(status = 1)
