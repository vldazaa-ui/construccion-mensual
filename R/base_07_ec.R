# ============================================================
# BASE - Módulo EC (concreto premezclado)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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

