# ============================================================
# BASE - Módulo IMPO (importaciones)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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

