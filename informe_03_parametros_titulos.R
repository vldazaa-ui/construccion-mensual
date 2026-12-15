# ============================================================
# INFORME - Parámetros y títulos del mes de corte
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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
