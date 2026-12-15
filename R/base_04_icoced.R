# ============================================================
# BASE - Módulo ICOCED (costos)
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

# ---- 5. MÓDULO ICOCED (Índice de costos de la construcción) -------------
# De cada anexo: Número índice y variación Mensual, Año corrido y Anual de
# "Total" (= Total nacional) y "Bogotá_Cundinamarca AR*" (= Bogotá).
validar_icoced <- function(d, tol = 0.05) {
  prefijos <- names(anexos_icoced)
  esperado <- seq(icoced_desde, max(d$fecha), by = "month")
  faltan_m <- sum(!esperado %in% d$fecha[d$ciudad == "Bogotá"]) +
              sum(!esperado %in% d$fecha[d$ciudad == "Total nacional"])

  desajustes <- function(p, ciu) {
    x    <- d[d$ciudad == ciu, ]
    x    <- x[order(x$fecha), ]
    ind  <- x[[paste0(p, "_indice")]]
    anio <- as.integer(format(x$fecha, "%Y")); mes <- as.integer(format(x$fecha, "%m"))
    dic  <- setNames(ind[mes == 12], anio[mes == 12])
    base_ac <- unname(dic[as.character(anio - 1)])
    base_ac[anio == min(anio)] <- 100
    previo <- c(100, head(ind, -1))
    sum(abs(x[[paste0(p, "_var_acum")]]    - (ind / base_ac - 1) * 100) > tol, na.rm = TRUE) +
    sum(abs(x[[paste0(p, "_var_mensual")]] - (ind / previo  - 1) * 100) > tol, na.rm = TRUE)
  }
  fallas <- sum(sapply(prefijos, function(p) sapply(c("Total nacional", "Bogotá"), function(ciu) desajustes(p, ciu))))

  chequeos <- c(
    "Meses faltantes desde 2022-01"            = faltan_m,
    "Duplicados (fecha-ciudad)"                = sum(duplicated(d[c("fecha", "ciudad")])),
    "Números índice vacíos"                    = sum(is.na(d[paste0(prefijos, "_indice")])),
    "Variaciones que no cuadran con el índice" = fallas
  )
  cat("\nICOCED:", format(min(d$fecha), "%Y-%m"), "a", format(max(d$fecha), "%Y-%m"),
      "| filas por ciudad:", sum(d$ciudad == "Bogotá"), "\n")
  cat("Chequeos ICOCED (todos deberían ser 0):\n"); print(chequeos)
  if (any(chequeos > 0)) warning("ICOCED: hay diferencias en la validación, revísalas.")
}

leer_icoced <- function(ruta) {
  hojas     <- excel_sheets(ruta)
  meses_txt <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto",
                 "septiembre", "octubre", "noviembre", "diciembre")

  leer_anexo <- function(prefijo, nombre_hoja) {
    hoja <- hojas[trimws(hojas) == nombre_hoja]
    if (length(hoja) != 1) {
      cat("Hojas del archivo:\n"); print(hojas)
      stop("No encontré la hoja '", nombre_hoja, "'.")
    }
    crudo <- suppressMessages(read_excel(ruta, sheet = hoja, col_names = FALSE, col_types = "text"))
    texto     <- function(x) trimws(as.character(x))
    es_indice <- function(x) grepl("^n.mero .ndice", texto(x), ignore.case = TRUE)
    col1 <- texto(crudo[[1]])

    fila_ano <- which(tolower(col1) == "año")[1]
    if (is.na(fila_ano)) stop("No encontré la fila 'Año' en ", hoja)
    filas_idx <- which(apply(crudo, 1, function(f) any(es_indice(f))))
    fila_idx  <- filas_idx[filas_idx > fila_ano][1]
    if (is.na(fila_idx)) stop("No encontré la fila 'Número índice' en ", hoja)

    fila_dom <- texto(unlist(crudo[fila_ano + 1, ]))
    pos_dom  <- which(!is.na(fila_dom) & fila_dom != "")
    dominio_de <- function(col) {
      previas <- pos_dom[pos_dom <= col]
      if (length(previas) == 0) "Total" else fila_dom[max(previas)]
    }
    cols_idx  <- which(es_indice(unlist(crudo[fila_idx, ])))
    dominios  <- vapply(cols_idx, dominio_de, character(1))
    col_total <- cols_idx[dominios == "Total"]
    col_bog   <- cols_idx[grepl("^bogot", dominios, ignore.case = TRUE)]
    if (length(col_total) != 1 || length(col_bog) != 1)
      stop("En ", hoja, " no pude ubicar una sola columna para Total y para Bogotá_Cundinamarca.")

    for (col in c(col_total, col_bog)) {
      etiq <- tolower(texto(unlist(crudo[fila_idx + 1, col + 1:3])))
      if (!identical(unname(etiq), c("mensual", "año corrido", "anual")))
        stop("En ", hoja, " las columnas a la derecha del número índice no son Mensual / Año corrido / Anual.")
    }

    anio <- suppressWarnings(as.integer(col1))
    mes  <- match(tolower(texto(crudo[[2]])), meses_txt)
    fecha <- rep(as.Date(NA), nrow(crudo))
    anio_actual <- NA_integer_
    for (i in seq(fila_idx + 1, nrow(crudo))) {
      if (!is.na(anio[i])) anio_actual <- anio[i]
      if (!is.na(mes[i]))  fecha[i] <- as.Date(sprintf("%04d-%02d-01", anio_actual, mes[i]))
    }

    extraer <- function(col, ciudad) {
      v <- lapply(col + 0:3, function(j) suppressWarnings(as.numeric(texto(crudo[[j]]))))
      out <- tibble(fecha = fecha, ciudad = ciudad, v1 = v[[1]], v2 = v[[2]], v3 = v[[3]], v4 = v[[4]])
      names(out)[3:6] <- paste0(prefijo, c("_indice", "_var_mensual", "_var_acum", "_var_anual"))
      out[!is.na(out$fecha) & out$fecha >= icoced_desde, ]
    }
    bind_rows(extraer(col_total, "Total nacional"), extraer(col_bog, "Bogotá"))
  }

  partes <- lapply(names(anexos_icoced), function(p) leer_anexo(p, anexos_icoced[[p]]))
  out <- Reduce(function(x, y) full_join(x, y, by = c("fecha", "ciudad")), partes) |>
    arrange(fecha, ciudad)
  validar_icoced(out)
  out
}

