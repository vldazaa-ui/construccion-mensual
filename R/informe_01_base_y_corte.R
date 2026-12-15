# ============================================================
# INFORME - Lee la base y fija el mes de corte
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

# ---- 2. LEER LA BASE Y COMPROBAR SU DISPOSICIÓN -------------------------
ruta_base <- file.path(carpeta_base, archivo_base)
if (!file.exists(ruta_base)) parar(paste0("No encuentro la base: ", ruta_base),
  "Corra primero EJECUTAR_BASE.bat (genera base_construccion_bogota.xlsx en la carpeta base_final) o revise la configuración de carpeta_base.")
base <- as.data.frame(read_excel(ruta_base, sheet = "Base"), check.names = FALSE)
if (!identical(names(base)[1:3], c("Periodo", "Mes", "Ciudad"))) parar("La base no tiene Periodo / Mes / Ciudad en las columnas A:C.", "Use la base generada por EJECUTAR_BASE.bat sin modificar sus encabezados.")
if (ncol(base) != 70) parar(paste0("La base debería tener 70 columnas (A a BR) y tiene ", ncol(base), "."), "Vuelva a generar la base con EJECUTAR_BASE.bat; no agregue ni quite columnas.")

# Las fórmulas del informe apuntan a filas fijas: Bogotá empieza en la fila 17 con enero de 2005
esp_bog <- which(base$Ciudad == "Bogota")
if (length(esp_bog) == 0 || esp_bog[1] != 1 || any(diff(esp_bog) != 1))
  parar("En la base, las filas de 'Bogota' deben ir primero y juntas.", "Vuelva a generar la base con EJECUTAR_BASE.bat; no la reordene a mano.")
n_mes <- (base$Periodo[esp_bog] - 2005) * 12 + base$Mes[esp_bog]
if (!identical(as.integer(n_mes), seq_along(esp_bog))) parar("La serie de Bogota debe ser mensual y completa desde enero de 2005.", "Revise la base: faltan o sobran meses. Regenérela con EJECUTAR_BASE.bat.")
cat("Base leída:", nrow(base), "filas |", length(esp_bog), "meses de Bogota\n")


# ---- 2b. MES DE CORTE AUTOMÁTICO ----------------------------------------
# Último mes con dato en cada columna de la base (Bogotá); el corte es el más antiguo de ellos.
# Se ignoran columnas sin dato en los últimos 12 meses (series suspendidas).
bog <- base[esp_bog, ]
ult <- sapply(4:ncol(bog), function(j) { v <- suppressWarnings(as.numeric(bog[[j]])); k <- which(!is.na(v)); if (length(k)) max(k) else NA })
names(ult) <- names(bog)[4:ncol(bog)]
ult <- ult[!is.na(ult) & ult >= max(ult, na.rm = TRUE) - 12]
corte_idx <- min(ult)
corte_auto_anio <- 2005 + (corte_idx - 1) %/% 12; corte_auto_mes <- (corte_idx - 1) %% 12 + 1
cat("Mes de corte automático:", corte_auto_mes, "/", corte_auto_anio, "\n  Series que lo limitan:\n")
cat("  ", paste(names(ult)[ult == corte_idx], collapse = " | "), "\n")
control("Todas las series llegan al mismo mes", max(ult) == corte_idx, "ADVERTENCIA",
        paste0("el corte automatico (", corte_auto_mes, "/", corte_auto_anio, ") lo limitan: ", paste(names(ult)[ult == corte_idx], collapse = " | ")))
if (is.null(mes_corte))  mes_corte  <- corte_auto_mes
if (is.null(anio_corte)) anio_corte <- corte_auto_anio
