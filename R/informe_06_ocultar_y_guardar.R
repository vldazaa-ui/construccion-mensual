# ============================================================
# INFORME - Ocultar auxiliar, limpiar cachés y guardar
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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
