# ============================================================
# BASE - Historia desde la plantilla
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

# ---- 7b. HISTORIA DESDE TU PLANTILLA (bd_construccion) ------------------
# La plantilla conserva los datos anteriores a los archivos crudos (empleo desde 2005,
# ECG desde 2005, importaciones desde 2006, concreto desde 2011, etc.). Regla:
#   - donde el archivo crudo trae dato, se usa el crudo (es el más reciente)
#   - donde no lo trae, se conserva el dato de la plantilla
# La plantilla también define los encabezados y el orden de las 70 columnas de la base.
col_letra <- function(L) sum((utf8ToInt(L) - 64) * 26^(rev(seq_len(nchar(L))) - 1))
vars_ico  <- as.vector(t(outer(names(anexos_icoced), c("_indice", "_var_mensual", "_var_acum", "_var_anual"), paste0)))
variables_base <- c(
  "area_total", "area_vivienda", "area_vis", "area_no_vis", "uni_vivienda", "uni_vis", "uni_no_vis",
  "area_otros", "dest_industria", "dest_oficinas", "dest_bodegas", "dest_comercio", "dest_hoteles",
  "dest_educacion", "dest_hospitales", "dest_admin_publica", "dest_religioso", "dest_social",
  "dest_otro_no_res",                                                    # D a V
  "ocu_construccion", "ocu_inmobiliarias", "ocu_total",                  # W a Y
  vars_ico,                                                              # Z a AS
  "ecg_despachos",                                                       # AT
  "imp_edificaciones", "imp_obras_civiles", "imp_total",                 # AU a AW
  "ec_total", "ec_vivienda", "ec_obras_civiles", "ec_edificaciones", "ec_otros",   # AX a BB
  "gal_proyectos", "gal_ventas", "gal_ventas_vip", "gal_ventas_vis_sinvip", "gal_ventas_vis",
  "gal_ventas_novis", "gal_disponibles", "gal_rotacion",                 # BC a BJ
  "galb_ventas", "galb_ventas_vip", "galb_ventas_vis_sinvip", "galb_ventas_vis", "galb_ventas_novis",
  "galb_rotacion", "galb_proyectos", "galb_disponibles")                 # BK a BR
stopifnot(length(variables_base) == col_letra("BR") - 3)

buscar_plantilla <- function() {
  for (d in unique(c(carpeta_crudos, carpeta_salida))) {
    f <- list.files(d, pattern = "^bd_construccion.*[.]xlsx$", ignore.case = TRUE, full.names = TRUE)
    if (length(f) > 0) return(f[order(file.mtime(f), decreasing = TRUE)][1])
  }
  parar(paste0("No encontré la plantilla 'bd_construccion ... .xlsx' en:\n  ", carpeta_crudos, "\n  ", carpeta_salida),
        "Copie la plantilla (historia 2005 en adelante) en datos_crudos o base_final.")
}

leer_plantilla <- function() {
  ruta  <- buscar_plantilla()
  hojas <- excel_sheets(ruta)
  hoja  <- hojas[grepl("^BD construcci", trimws(hojas), ignore.case = TRUE)]
  if (length(hoja) != 1) { print(hojas); parar("No encontré la hoja 'BD construcción mensual' en la plantilla.", "Use la plantilla original.") }
  crudo <- suppressMessages(read_excel(ruta, sheet = hoja, skip = 15, col_names = FALSE, col_types = "text"))
  enc   <- trimws(unlist(crudo[1, ], use.names = FALSE))              # fila 16 = encabezados
  if (!identical(enc[1:3], c("Periodo", "Mes", "Ciudad")) || length(enc) < col_letra("BR"))
    parar("La plantilla no tiene la estructura esperada (encabezados en la fila 16, columnas A a BR).", "Use la plantilla original sin mover filas ni columnas.")
  d <- crudo[-1, ]
  anio <- suppressWarnings(as.integer(d[[1]])); mes <- suppressWarnings(as.integer(d[[2]]))
  ok <- !is.na(anio) & !is.na(mes)
  ciudad <- ifelse(grepl("^BOGOT", toupper(trimws(d[[3]]))), "Bogotá", "Total nacional")
  h <- tibble(fecha = as.Date(sprintf("%04d-%02d-01", anio, mes)), ciudad = ciudad)[ok, ]
  for (i in seq_along(variables_base))
    h[[variables_base[i]]] <- suppressWarnings(as.numeric(d[[3 + i]]))[ok]
  cat("\nPlantilla leída:", basename(ruta), "|", format(min(h$fecha), "%Y-%m"), "a", format(max(h$fecha), "%Y-%m"), "\n")
  list(datos = h, encabezados = enc[1:col_letra("BR")])
}

unir_con_historia <- function(nueva, tol = 0.01) {
  pl <- leer_plantilla()
  h  <- pl$datos
  faltan <- setdiff(variables_base, names(nueva))
  if (length(faltan) > 0) stop("Faltan variables en las fuentes: ", paste(faltan, collapse = ", "))
  nombres_h <- setdiff(names(h), c("fecha", "ciudad"))
  names(h)[match(nombres_h, names(h))] <- paste0(nombres_h, "__h")
  m <- full_join(nueva, h, by = c("fecha", "ciudad"))

  # Comparación en los meses que tienen dato en ambos lados
  comp <- do.call(rbind, lapply(variables_base, function(v) {
    a <- m[[v]]; b <- m[[paste0(v, "__h")]]; ambos <- !is.na(a) & !is.na(b)
    data.frame(variable = v, comparados = sum(ambos), difieren = sum(abs(a[ambos] - b[ambos]) > tol),
               solo_plantilla = sum(is.na(a) & !is.na(b)), solo_nuevo = sum(!is.na(a) & is.na(b)))
  }))
  cat("\nNuevo vs. plantilla (comparados / difieren / solo en plantilla / solo en lo nuevo):\n")
  print(comp[comp$difieren > 0 | comp$solo_plantilla > 0, ], row.names = FALSE)
  cat("Variables sin ninguna diferencia:", sum(comp$difieren == 0), "de", nrow(comp), "\n")

  # Detalle: qué mes, ciudad y variable cambió (se conserva el valor nuevo)
  detalle <- do.call(rbind, lapply(variables_base, function(v) {
    a <- m[[v]]; b <- m[[paste0(v, "__h")]]
    d <- !is.na(a) & !is.na(b) & abs(a - b) > tol
    if (!any(d)) return(NULL)
    data.frame(fecha = format(m$fecha[d], "%Y-%m"), ciudad = m$ciudad[d], variable = v,
               nuevo = round(a[d], 3), plantilla = round(b[d], 3))
  }))
  if (!is.null(detalle)) {
    detalle <- detalle[order(detalle$fecha, detalle$ciudad, detalle$variable), ]
    cat("\nMeses que difieren (la base queda con el valor nuevo):\n"); print(detalle, row.names = FALSE)
  }

  for (v in variables_base) m[[v]] <- dplyr::coalesce(m[[v]], m[[paste0(v, "__h")]])
  list(base = m[setdiff(names(m), paste0(variables_base, "__h"))], encabezados = pl$encabezados)
}

