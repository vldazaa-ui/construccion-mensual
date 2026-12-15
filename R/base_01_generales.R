# ============================================================
# BASE - Funciones generales
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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
