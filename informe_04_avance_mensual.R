# ============================================================
# INFORME - Avance mensual: filas, matriz, resaltado, gráficos
# (módulo; lo carga el script ejecutar_*.R, no se corre solo)
# ============================================================

# ---- 5c. AVANCE MENSUAL: filas nuevas, celda del mes y gráficos -----------
# En las 14 hojas mensuales (Despachos cemento ... Histórico licencias otros dest) el informe usa un área
# auxiliar N:R (año, mes, dato de la base, fecha, promedio de 12 meses), una matriz año x mes (columnas C:H,
# filas 13-24) y gráficos con ventana móvil. Por cada mes nuevo: se agrega una fila al área auxiliar,
# se llena la celda del mes en la matriz y la ventana de los gráficos se corre una fila.
desplazar <- function(fml, j) {            # suma j filas a las referencias relativas (no toca $fila ni textos entre comillas)
  mover <- function(x) {
    g <- gregexpr("(?<![A-Za-z0-9_.$])\\$?[A-Z]{1,3}[0-9]+(?![0-9(A-Za-z_])", x, perl = TRUE)
    regmatches(x, g) <- lapply(regmatches(x, g), function(tk)
      paste0(sub("[0-9]+$", "", tk), as.integer(sub("^\\$?[A-Z]+", "", tk)) + j))
    x
  }
  m <- gregexpr("'[^']*'|\"[^\"]*\"", fml)
  trozos <- regmatches(fml, m, invert = TRUE)[[1]]
  citas  <- regmatches(fml, m)[[1]]
  res <- mover(trozos[1])
  for (q in seq_along(citas)) res <- paste0(res, citas[q], mover(trozos[q + 1]))
  res
}
texto_f <- function(x) {                   # texto de la fórmula dentro del XML <f ...>texto</f>
  if (is.na(x) || !grepl("</f>$", x)) return(NA_character_)
  t <- sub("^<f[^>]*>(.*)</f>$", "\\1", x)
  if (!nzchar(t)) return(NA_character_)
  t <- gsub("&lt;", "<", t, fixed = TRUE); t <- gsub("&gt;", ">", t, fixed = TRUE)
  t <- gsub("&quot;", "\"", t, fixed = TRUE); t <- gsub("&apos;", "'", t, fixed = TRUE)
  gsub("&amp;", "&", t, fixed = TRUE)
}
# Fórmula de la celda (fila r, columna cc) como texto; si es una fórmula compartida "seguidora" se reconstruye desde la maestra
formula_celda <- function(sd, r, cc) {
  kk <- which(sd$rows == r & sd$cols == cc)
  if (length(kk) == 0 || is.na(sd$f[kk[1]])) return(NA_character_)
  x <- sd$f[kk[1]]; t <- texto_f(x)
  if (!is.na(t)) return(t)
  si <- sub("^.*si=\"([0-9]+)\".*$", "\\1", x)
  if (!grepl("t=\"shared\"", x) || identical(si, x)) return(NA_character_)
  km <- which(!is.na(sd$f) & grepl(paste0("^<f t=\"shared\"[^>]*si=\"", si, "\"[^>]*>[^<]"), sd$f) & grepl("ref=", sd$f))
  if (length(km) == 0) return(NA_character_)
  km <- km[1]
  if (sd$cols[km] != cc) return(NA_character_)
  desplazar(texto_f(sd$f[km]), r - sd$rows[km])
}
copiar_estilo <- function(hoja, r_de, r_a, cols) {
  for (so in wb$styleObjects) if (identical(so$sheet, hoja)) for (cc in cols)
    if (any(so$rows == r_de & so$cols == cc)) addStyle(wb, hoja, so$style, rows = r_a, cols = cc, stack = FALSE)
}
estilo_de <- function(hoja, r, cc) {       # estilo vigente de una celda (el último objeto que la cubre)
  est <- NULL
  for (so in wb$styleObjects) if (identical(so$sheet, hoja) && any(so$rows == r & so$cols == cc)) est <- so$style
  est
}

# Cambia <c:max/><c:min/> SOLO dentro del eje de fechas (<c:dateAx>); f recibe (max, min) y devuelve c(max, min)
limites_eje_fecha <- function(x, f) {
  g <- gregexpr("(?s)<c:dateAx>.*?</c:dateAx>", x, perl = TRUE, useBytes = TRUE)
  if (g[[1]][1] == -1) return(x)
  regmatches(x, g) <- lapply(regmatches(x, g), function(bl) vapply(bl, function(b) {
    m <- regmatches(b, regexpr("<c:max val=\"[0-9]+\"/><c:min val=\"[0-9]+\"/>", b, useBytes = TRUE))
    if (length(m) == 0) return(b)
    mx <- as.numeric(sub("^<c:max val=\"([0-9]+)\".*$", "\\1", m)); mn <- as.numeric(sub("^.*<c:min val=\"([0-9]+)\"/>$", "\\1", m))
    nv <- f(mx, mn)
    sub(m, sprintf("<c:max val=\"%d\"/><c:min val=\"%d\"/>", as.integer(nv[1]), as.integer(nv[2])), b, fixed = TRUE, useBytes = TRUE)
  }, ""))
  x
}
serie_fecha <- function(y, m) as.numeric(as.Date(sprintf("%04d-%02d-01", y, m)) - as.Date("1899-12-30"))
idx_corte  <- anio_corte * 12 + mes_corte
ventanas   <- NULL                          # (última fila del área auxiliar, meses nuevos) de cada hoja
cat("\nAvance mensual del informe:\n")
for (hoja in names(wb)) {
  i <- match(hoja, names(wb)); sd <- wb$worksheets[[i]]$sheet_data
  kp <- which(sd$cols == 16 & sd$rows >= 14 & !is.na(sd$f) & grepl(hoja_bd, sd$f, fixed = TRUE))
  if (length(kp) == 0) next
  r0 <- max(sd$rows[kp])
  kq <- which(sd$rows == r0 & sd$cols == 17)
  kr <- which(sd$rows == r0 & sd$cols == 18)
  if (r0 < 50 || length(kq) == 0 || is.na(sd$v[kq]) || length(kr) == 0 || is.na(sd$f[kr])) next   # solo hojas con área auxiliar mensual
  f0   <- as.Date(as.numeric(sd$v[kq]), origin = "1899-12-30")
  idx0 <- as.integer(format(f0, "%Y")) * 12 + as.integer(format(f0, "%m"))
  k    <- idx_corte - idx0
  if (k <= 0) { cat(sprintf("  %-34s al día (%s)\n", hoja, format(f0, "%Y-%m"))); next }
  anios <- suppressMessages(as.integer(unlist(read_excel(ruta_modelo, sheet = hoja, range = "B11:K11", col_names = FALSE))))
  for (j in seq_len(k)) {
    r_new <- r0 + j
    fm_new <- seq(f0, by = "month", length.out = j + 1)[j + 1]
    a_new <- as.integer(format(fm_new, "%Y")); m_new <- as.integer(format(fm_new, "%m"))
    if ((a_new - 2005) * 12 + m_new > length(esp_bog)) parar(paste0("La base no llega hasta ", format(fm_new, "%Y-%m"), " en Bogota."), "Actualice la base (EJECUTAR_BASE.bat) o fije mes_corte/anio_corte.")
    for (cc in c(14, 15, 16, 18)) {          # N año, O mes, P dato de la base, R promedio 12 meses
      kk <- which(sd$rows == r0 & sd$cols == cc)
      ft <- formula_celda(sd, r0, cc)
      if (is.na(ft) && cc == 14 && length(kk) && !is.na(sd$f[kk[1]])) ft <- paste0("+YEAR(Q", r0, ")")
      if (is.na(ft) && cc == 15 && length(kk) && !is.na(sd$f[kk[1]])) ft <- paste0("+MONTH(Q", r0, ")")
      if (is.na(ft)) { if (length(kk) && !is.na(sd$f[kk[1]])) advertir( hoja, "fila", r0, "columna", cc, "sin texto de fórmula\n"); next }
      writeFormula(wb, hoja, desplazar(ft, j), startCol = cc, startRow = r_new)
    }
    writeData(wb, hoja, as.numeric(fm_new - as.Date("1899-12-30")), startCol = 17, startRow = r_new, colNames = FALSE)   # serie de fecha; el formato mmm-yy se copia de la fila anterior
    copiar_estilo(hoja, r0, r_new, 14:18)
    pos <- match(a_new, anios)               # columna del año en la matriz; fila = 12 + mes
    if (is.na(pos)) advertir( hoja, "- no hay columna para el año", a_new, "en la matriz; agrégala a mano\n")
    else writeFormula(wb, hoja, paste0("P", r_new, "/1000"), startCol = pos + 1, startRow = 12 + m_new)
  }
  # Resaltado del mes vigente (relleno azul en I:K de la fila del mes): pasa al mes nuevo; el anterior vuelve al formato normal
  m0 <- as.integer(format(f0, "%m")); a0 <- as.integer(format(f0, "%Y"))
  if (a0 == anio_corte) {
    r_viejo <- 12 + m0; r_nuevo <- 12 + mes_corte
    r_normal <- if (m0 > 1) r_viejo - 1 else r_viejo + 1
    resaltado <- lapply(9:11, function(cc) estilo_de(hoja, r_viejo, cc))     # estilos leídos ANTES de cambiar nada
    normal    <- lapply(9:11, function(cc) estilo_de(hoja, r_normal, cc))
    for (q in 1:3) {
      if (!is.null(normal[[q]]))    addStyle(wb, hoja, normal[[q]],    rows = r_viejo, cols = 8 + q, stack = FALSE)
      if (!is.null(resaltado[[q]])) addStyle(wb, hoja, resaltado[[q]], rows = r_nuevo, cols = 8 + q, stack = FALSE)
    }
  } else advertir( hoja, "- cambio de año: mueve el resaltado de I:K a mano\n")
  ventanas <- rbind(ventanas, c(r0, k))
  cat(sprintf("  %-34s +%d mes(es): filas %d a %d\n", hoja, k, r0 + 1, r0 + k))
}
# Gráficos: la ventana ($Q$a:$Q$fin y $R$a:$R$fin) se corre k filas
if (!is.null(ventanas)) {
  if (nrow(unique(ventanas)) != 1) {
    advertir("las hojas mensuales no terminan en la misma fila; los gráficos no se actualizaron\n")
  } else {
    fin <- ventanas[1, 1]; k <- ventanas[1, 2]; n_graf <- 0
    pat <- paste0("\\$[QR]\\$[0-9]+:\\$[QR]\\$", fin, "(?![0-9])")
    for (nm in names(wb$charts)[grepl("^chart[0-9]+[.]xml$", names(wb$charts))]) {
      ch <- wb$charts[[nm]]
      x  <- rawToChar(readBin(ch, "raw", file.info(ch)$size))
      g  <- gregexpr(pat, x, perl = TRUE, useBytes = TRUE)
      if (g[[1]][1] == -1) next
      regmatches(x, g) <- lapply(regmatches(x, g), function(tk) vapply(tk, function(t) {
        c1 <- sub("^\\$([QR]).*$", "\\1", t); c2 <- sub("^.*:\\$([QR]).*$", "\\1", t)
        a  <- as.integer(sub("^\\$[QR]\\$([0-9]+):.*$", "\\1", t))
        paste0("$", c1, "$", a + k, ":$", c2, "$", fin + k) }, ""))
      # El eje horizontal (fechas) tiene mínimo y máximo fijos: se corren los mismos k meses (solo en el eje de fechas)
      mover_fecha <- function(serie) as.numeric(seq(as.Date(serie, origin = "1899-12-30"), by = "month", length.out = k + 1)[k + 1] - as.Date("1899-12-30"))
      x <- limites_eje_fecha(x, function(mx, mn) c(mover_fecha(mx), mover_fecha(mn)))
      writeBin(charToRaw(x), ch); n_graf <- n_graf + 1
    }
    cat("  Gráficos con la ventana corrida", k, "mes(es):", n_graf, "\n")
  }
}
