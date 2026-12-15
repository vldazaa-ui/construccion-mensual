# ============================================================
# BASE - Fuentes, unión con la historia, controles y exportación
# ============================================================

# ---- 7. FUENTES ---------------------------------------------------------
# Cada fuente es una función que devuelve: fecha, ciudad + sus variables.
rutas_crudos <- lapply(archivos_crudos, function(a) exigir_archivo(file.path(carpeta_crudos, a), a))
fuentes <- list(
  elic    = leer_elic(rutas_crudos$elic),
  empleo  = leer_empleo(rutas_crudos$empleo),
  icoced  = leer_icoced(rutas_crudos$icoced),
  ecg     = leer_ecg(rutas_crudos$ecg),
  impo    = leer_impo(rutas_crudos$impo),
  ec      = leer_ec(rutas_crudos$ec),
  galeria = leer_galeria(rutas_crudos$galeria)
)

# ---- 8. UNIR Y VALIDAR --------------------------------------------------
union <- unir_con_historia(Reduce(function(x, y) full_join(x, y, by = c("fecha", "ciudad")), fuentes))
encabezados_base <- union$encabezados
base <- union$base |>
  filter(fecha >= inicio_serie) |>
  # Primero toda la serie de Bogotá y después toda la de Total nacional
  arrange(match(ciudad, c("Bogotá", "Total nacional")), fecha)
if (limitar_a_elic) base <- filter(base, fecha <= max(fuentes$elic$fecha))
base <- mutate(base, anio    = as.integer(format(fecha, "%Y")),
                     mes_num = as.integer(format(fecha, "%m")))

cat("\nContinuidad de la serie:\n")
n_faltantes <- validar_continuidad(base)

# ---- 9. CONTROLES UNIFICADOS (CRITICO detiene la exportación) -------------
cat("\nControles de la base:\n")
control("Serie mensual completa (sin meses faltantes)", n_faltantes == 0, "CRITICO", paste(n_faltantes, "mes(es) faltante(s)"))
control("Sin filas repetidas (fecha y ciudad)", !anyDuplicated(base[c("fecha", "ciudad")]) > 0, "CRITICO")
control("Solo Bogotá y Total nacional", all(base$ciudad %in% c("Bogotá", "Total nacional")), "CRITICO")
pos_bog <- which(base$ciudad == "Bogotá")
control("Bogotá primero y contiguo, luego Total nacional", length(pos_bog) > 0 && pos_bog[1] == 1 && all(diff(pos_bog) == 1), "CRITICO")
control("Las 70 columnas de la plantilla", length(encabezados_base) == 70 && length(variables_base) + 3 == 70, "CRITICO")
fin_bog <- max(base$fecha[base$ciudad == "Bogotá"]); fin_nac <- max(base$fecha[base$ciudad == "Total nacional"])
control("Bogotá y Total nacional terminan el mismo mes", fin_bog == fin_nac, "ADVERTENCIA", paste(format(fin_bog, "%Y-%m"), "vs", format(fin_nac, "%Y-%m")))
ult_dato <- sapply(variables_base, function(v) { k <- which(!is.na(base[[v]]) & base$ciudad == "Bogotá"); if (length(k)) max(base$fecha[k]) else NA })
ult_dato <- as.Date(ult_dato, origin = "1970-01-01")
sin_dato_reciente <- names(ult_dato)[is.na(ult_dato) | ult_dato < fin_bog - 365]
control("Series de Bogotá con dato en los últimos 12 meses", length(sin_dato_reciente) == 0, "ADVERTENCIA",
        paste("sin dato reciente:", paste(sin_dato_reciente, collapse = ", ")))
cat("Último mes de la base (Bogotá):", format(fin_bog, "%Y-%m"), "\n")
cerrar_criticos()                                   # si algo CRITICO falló, no se escribe nada

# ---- 10. EXPORTAR CON LOS ENCABEZADOS Y EL ORDEN DE LA PLANTILLA ----------
# Ciudad se escribe "Bogota" (sin tilde), igual que en la plantilla y en las fórmulas del informe.
salida <- base[c("anio", "mes_num", "ciudad", variables_base)]
salida$ciudad <- ifelse(salida$ciudad == "Bogotá", "Bogota", salida$ciudad)
names(salida) <- encabezados_base
ruta_salida <- file.path(carpeta_salida, archivo_salida)
verificar_cerrado(ruta_salida)
write_xlsx(list(Base = salida), ruta_salida)
cat("\nGuardado en:", ruta_salida, "\n")

# ---- 11. MESES DE REFERENCIA PARA COMPARAR CON EL EXCEL -------------------
cat("\nMeses de referencia:\n")
meses_ref <- as.Date(c("2005-01-01", "2009-04-01", "2015-03-01", "2022-01-01", format(fin_bog - 365, "%Y-%m-01"), format(fin_bog, "%Y-%m-01")))
print(as.data.frame(base[base$fecha %in% meses_ref,
      c("fecha", "ciudad", "area_total", "area_vis", "ocu_construccion", "ico_tot_indice", "ecg_despachos", "imp_total", "ec_total", "ec_vivienda", "ec_obras_civiles", "ec_edificaciones", "ec_otros",
      "gal_proyectos", "gal_ventas", "gal_ventas_vip", "gal_ventas_vis_sinvip", "gal_ventas_vis", "gal_ventas_novis",
      "gal_disponibles", "gal_rotacion", "galb_ventas", "galb_ventas_vip", "galb_ventas_vis_sinvip", "galb_ventas_vis", "galb_ventas_novis")]))
archivos_generados <- ruta_salida
