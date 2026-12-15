# ============================================================
# INFORME - Vínculos externos, rels rotas, ejes anuales
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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
