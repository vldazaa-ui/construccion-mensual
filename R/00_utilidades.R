# ============================================================
# UTILIDADES COMUNES (base e informe)
#  - paquetes, detección de la carpeta del proyecto
#  - controles con nivel CRITICO (detiene) / ADVERTENCIA (avisa y sigue)
#  - errores explicados: parar(que_paso, que_hacer)
#  - verificación de archivo abierto
#  - registro, resumen_ejecucion.txt y sesion_R.txt de cada corrida
# ============================================================

instalar_paquetes <- function(paquetes) {
  faltan <- setdiff(paquetes, rownames(installed.packages()))
  if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")
  invisible(lapply(paquetes, library, character.only = TRUE))
}

# Carpeta del proyecto = carpeta donde está el script ejecutar_*.R (Rscript, source() o RStudio)
detectar_raiz <- function() {
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f) > 0) return(normalizePath(dirname(f[1]), winslash = "/"))
  of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(of)) return(normalizePath(dirname(of), winslash = "/"))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) return(normalizePath(dirname(p), winslash = "/"))
  }
  normalizePath(getwd(), winslash = "/")
}

# Una ruta de la configuración puede ser relativa (a la carpeta del proyecto) o absoluta
ruta_proyecto <- function(raiz, x) {
  if (grepl("^([A-Za-z]:|[\\\\/]{2}|/)", x)) x else file.path(raiz, x)
}

# ---- Estado de la corrida -----------------------------------------------
.corrida <- new.env()
.corrida$controles <- data.frame(nivel = character(), control = character(), detalle = character(), stringsAsFactors = FALSE)
.corrida$inicio <- Sys.time()

registrar <- function(nivel, control, detalle = "") {
  detalle <- gsub("\n+$", "", paste(detalle, collapse = " "))
  .corrida$controles[nrow(.corrida$controles) + 1, ] <- list(nivel, control, detalle)
  if (nivel != "OK") cat(sprintf("  [%s] %s%s\n", nivel, control, if (nzchar(detalle)) paste0(": ", detalle) else ""))
  invisible(NULL)
}
advertir <- function(...) registrar("ADVERTENCIA", "Aviso", paste(..., collapse = " "))

# control(): ok = TRUE pasa; si no, se registra con su nivel. Un CRITICO NO detiene al instante:
# se acumulan y cerrar_criticos() detiene antes de escribir cualquier archivo de salida.
control <- function(nombre, ok, nivel = c("ADVERTENCIA", "CRITICO"), detalle = "") {
  nivel <- match.arg(nivel)
  if (isTRUE(ok)) registrar("OK", nombre) else registrar(nivel, nombre, detalle)
  invisible(isTRUE(ok))
}
n_nivel <- function(nivel) sum(.corrida$controles$nivel == nivel)

cerrar_criticos <- function() {
  if (n_nivel("CRITICO") > 0)
    parar(paste0("Hay ", n_nivel("CRITICO"), " control(es) CRITICO(s) sin cumplir; no se escribió ningún archivo de salida."),
          "Revise la lista [CRITICO] más arriba (o en resumen_ejecucion.txt), corrija el dato de origen y vuelva a ejecutar.")
}

# Error explicado: qué pasó y qué hacer
parar <- function(que_paso, que_hacer = "") {
  cond <- structure(class = c("error_explicado", "error", "condition"),
                    list(message = que_paso, call = NULL, que_hacer = que_hacer))
  stop(cond)
}

# Si el archivo de salida está abierto en Excel, Windows no deja sobrescribirlo
verificar_cerrado <- function(ruta) {
  if (!file.exists(ruta)) return(invisible(TRUE))
  ok <- suppressWarnings(tryCatch({ con <- file(ruta, open = "ab"); close(con); TRUE }, error = function(e) FALSE))
  if (!ok) parar(paste0("El archivo está abierto o bloqueado: ", ruta),
                 "Ciérrelo en Excel (o cambie el nombre de salida en la configuración) y vuelva a ejecutar.")
  invisible(TRUE)
}

exigir_archivo <- function(ruta, descripcion) {
  if (!file.exists(ruta)) parar(paste0("Falta el archivo de ", descripcion, ": ", ruta),
                                paste0("Copie ese archivo en la carpeta datos_crudos con ese nombre (o ajuste la configuración)."))
  invisible(ruta)
}

# ---- Ciclo de vida de la corrida ------------------------------------------
iniciar_corrida <- function(proceso, carpeta_salidas) {
  .corrida$proceso <- proceso
  .corrida$controles <- .corrida$controles[0, ]
  .corrida$inicio  <- Sys.time()
  .corrida$carpeta <- file.path(carpeta_salidas, paste0(proceso, "_", format(.corrida$inicio, "%Y%m%d_%H%M%S")))
  dir.create(.corrida$carpeta, recursive = TRUE, showWarnings = FALSE)
  .corrida$log <- file.path(.corrida$carpeta, "registro_ejecucion.txt")
  sink(.corrida$log, split = TRUE)
  .corrida$sink <- TRUE
  cat("Proceso:", proceso, "| inicio:", format(.corrida$inicio, "%Y-%m-%d %H:%M:%S"), "\n")
  invisible(.corrida$carpeta)
}

# Ejecuta el cuerpo; las advertencias de R se registran como ADVERTENCIA y los errores terminan la corrida como FALLIDO
ejecutar_protegido <- function(cuerpo, salidas = character()) {
  estado <- "TERMINADO SIN PROBLEMAS"; error_msg <- NULL; que_hacer <- NULL
  withCallingHandlers(
    tryCatch(cuerpo(),
      error = function(e) {
        estado <<- "FALLIDO"; error_msg <<- conditionMessage(e)
        que_hacer <<- if (inherits(e, "error_explicado")) e$que_hacer else
          "Error no previsto: revise registro_ejecucion.txt (y sesion_R.txt) y envíelos a quien mantiene el script."
        cat("\n[ERROR]", error_msg, "\n")
        if (nzchar(que_hacer)) cat("[QUE HACER]", que_hacer, "\n")
      }),
    warning = function(w) {
      # Aviso inofensivo de R: paquete compilado con una versión de R un poco más nueva
      if (!grepl("was built under R version", conditionMessage(w), fixed = TRUE)) registrar("ADVERTENCIA", "R", conditionMessage(w))
      invokeRestart("muffleWarning") })
  if (estado != "FALLIDO" && n_nivel("ADVERTENCIA") > 0) estado <- "TERMINADO CON ADVERTENCIAS"
  if (is.language(salidas)) salidas <- eval(salidas, globalenv())
  cerrar_corrida(estado, error_msg, que_hacer, salidas)
  invisible(estado)
}

cerrar_corrida <- function(estado, error_msg = NULL, que_hacer = NULL, salidas = character()) {
  fin <- Sys.time(); k <- .corrida$controles
  l <- c(sprintf("RESUMEN DE EJECUCION - %s", toupper(.corrida$proceso)),
         sprintf("Estado: %s", estado),
         sprintf("Inicio: %s | Fin: %s | Duracion: %.1f min", format(.corrida$inicio, "%Y-%m-%d %H:%M:%S"), format(fin, "%Y-%m-%d %H:%M:%S"), as.numeric(difftime(fin, .corrida$inicio, units = "mins"))),
         sprintf("Controles: %d OK | %d ADVERTENCIA | %d CRITICO", sum(k$nivel == "OK"), sum(k$nivel == "ADVERTENCIA"), sum(k$nivel == "CRITICO")))
  if (!is.null(error_msg)) l <- c(l, "", paste("Que paso:", error_msg), paste("Que hacer:", que_hacer))
  if (any(k$nivel %in% c("CRITICO", "ADVERTENCIA")))
    l <- c(l, "", "Controles que requieren revision:", sprintf("  [%s] %s%s", k$nivel[k$nivel != "OK"], k$control[k$nivel != "OK"],
                                                          ifelse(nzchar(k$detalle[k$nivel != "OK"]), paste0(": ", k$detalle[k$nivel != "OK"]), "")))
  if (estado != "FALLIDO" && length(salidas) > 0) l <- c(l, "", "Archivos generados:", paste0("  ", salidas))
  l <- c(l, "", paste("Carpeta de esta corrida:", .corrida$carpeta))
  writeLines(l, file.path(.corrida$carpeta, "resumen_ejecucion.txt"), useBytes = FALSE)
  if (nrow(k) > 0) write.csv(k, file.path(.corrida$carpeta, "controles.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  try(writeLines(capture.output(sessionInfo()), file.path(.corrida$carpeta, "sesion_R.txt")), silent = TRUE)
  while (sink.number() > 0) sink()
  cat(paste(l, collapse = "\n"), "\n")
  invisible(estado)
}
