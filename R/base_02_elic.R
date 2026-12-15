# ============================================================
# BASE - Módulo ELIC (licencias de construcción)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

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

