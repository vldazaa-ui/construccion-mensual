# ============================================================
# INFORME - Carga el modelo, hoja BD y vínculos
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

# ---- 3. CARGAR EL INFORME MODELO ----------------------------------------
ruta_modelo <- file.path(carpeta_informe, archivo_modelo)
if (!file.exists(ruta_modelo)) parar(paste0("No encuentro el informe modelo: ", ruta_modelo), "Copie el informe del mes anterior en la carpeta informe con el nombre indicado en archivo_modelo (ejecutar_informe.R).")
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
