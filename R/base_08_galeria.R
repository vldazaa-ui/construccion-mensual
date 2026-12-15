# ============================================================
# BASE - Módulo GALERÍA (vivienda nueva)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

# ---- 6d. MÓDULO GALERÍA (mercado de vivienda nueva, Bogotá y municipios) --
# Cada hoja tiene bloques lado a lado; la fecha ("Ene. 03") está en la columna A.
#   Bloque "Total" (cols A-I)  (col B Disponibles, C # Proyectos, D Ventas Mes, G Rotac. Invent. Mes)
#   Bloque "Bogota" (cols K-S) (col N Ventas Mes)
# Ambos bloques se publican en las filas de "Bogotá"; "Total nacional" queda vacío.
# Hojas: Total, VIP, VIS (incluye VIP) y No VIS. "VIS sin VIP" = VIS - VIP.
hojas_galeria <- c(total = "Bogota y mun Mercado Total", vip = "Bogota y mun Mercado VIP",
                   vis = "Bogota y mun Mercado VIS", novis = "Bogota y mun Mercado No VIS")
galeria_desde <- as.Date("2005-01-01")

leer_galeria <- function(ruta, desde = galeria_desde) {
  hojas <- excel_sheets(ruta)
  abrev <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")
  leer_hoja <- function(nombre) {
    h <- hojas[trimws(hojas) == nombre]
    if (length(h) != 1) { print(hojas); stop("No encontré la hoja '", nombre, "' en galería.") }
    d <- suppressMessages(read_excel(ruta, sheet = h, col_names = FALSE, col_types = "text"))
    etq <- trimws(as.character(d[[1]]))
    ok  <- grepl("^[A-Za-z]{3}[.]? ?[0-9]{2}$", etq)         # "Ene. 03"
    m   <- match(tolower(substr(etq, 1, 3)), abrev)
    y   <- 2000 + suppressWarnings(as.integer(substr(etq, nchar(etq) - 1, nchar(etq))))
    ok  <- ok & !is.na(m) & !is.na(y)
    num <- function(j) suppressWarnings(as.numeric(d[[j]]))
    tibble(fecha = as.Date(sprintf("%04d-%02d-01", y[ok], m[ok])),
           disponibles = num(2)[ok], proyectos = num(3)[ok], ventas = num(4)[ok],
           rotacion = num(7)[ok], ventas_bog = num(14)[ok],
           disp_bog = num(12)[ok], proy_bog = num(13)[ok], rot_bog = num(17)[ok]) |>
      filter(fecha >= desde)
  }
  h <- lapply(hojas_galeria, leer_hoja)
  fechas <- h$total$fecha
  for (n in names(h)) if (!identical(h[[n]]$fecha, fechas))
    stop("Las fechas de la hoja '", hojas_galeria[[n]], "' no coinciden con las de la hoja Total.")

  # Todo va en las filas de "Bogotá" (las hojas son de Bogotá y municipios);
  # "Total nacional" queda vacío para esta fuente.
  #  - gal_*  : bloque "Total" (Bogotá + municipios), columnas B, C, D, G
  #  - galb_* : bloque "Bogota" (solo Bogotá): N ventas, Q rotación, M proyectos, L disponibles
  out <- tibble(fecha = fechas, ciudad = "Bogotá",
                gal_proyectos         = h$total$proyectos,
                gal_ventas            = h$total$ventas,
                gal_ventas_vip        = h$vip$ventas,
                gal_ventas_vis_sinvip = h$vis$ventas - h$vip$ventas,
                gal_ventas_vis        = h$vis$ventas,
                gal_ventas_novis      = h$novis$ventas,
                gal_disponibles       = h$total$disponibles,
                gal_rotacion          = h$total$rotacion,
                galb_ventas            = h$total$ventas_bog,
                galb_ventas_vip        = h$vip$ventas_bog,
                galb_ventas_vis_sinvip = h$vis$ventas_bog - h$vip$ventas_bog,
                galb_ventas_vis        = h$vis$ventas_bog,
                galb_ventas_novis      = h$novis$ventas_bog,
                galb_rotacion          = h$total$rot_bog,
                galb_proyectos         = h$total$proy_bog,
                galb_disponibles       = h$total$disp_bog)

  esperado <- seq(desde, max(out$fecha), by = "month")
  chequeos <- c(
    "Meses faltantes"                          = sum(!esperado %in% fechas),
    "Duplicados (fecha-ciudad)"                = sum(duplicated(out[c("fecha", "ciudad")])),
    "Celdas vacías en ventas"                  = sum(is.na(out[grep("ventas", names(out))])),
    "Total != VIS + No VIS (Bogotá y mun.)"    = sum(abs(out$gal_ventas - out$gal_ventas_vis - out$gal_ventas_novis) > 0.5),
    "Total != VIS + No VIS (solo Bogotá)"      = sum(abs(out$galb_ventas - out$galb_ventas_vis - out$galb_ventas_novis) > 0.5),
    "VIP > VIS"                                = sum(out$gal_ventas_vip > out$gal_ventas_vis) + sum(out$galb_ventas_vip > out$galb_ventas_vis),
    "Solo Bogotá > Bogotá y municipios"        = sum(out$galb_ventas > out$gal_ventas)
  )
  cat("\nGALERÍA:", format(min(out$fecha), "%Y-%m"), "a", format(max(out$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(out$ciudad == "Bogotá"), "\n")
  cat("Chequeos GALERÍA (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("GALERÍA: hay diferencias en la validación, revísalas.")
  out
}

