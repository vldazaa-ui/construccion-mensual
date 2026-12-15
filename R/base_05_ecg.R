# ============================================================
# BASE - Módulo ECG (cemento gris)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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

