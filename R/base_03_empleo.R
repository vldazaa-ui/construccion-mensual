# ============================================================
# BASE - Módulo EMPLEO (GEIH)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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

