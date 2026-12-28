.campos_journal <- c(ID_EVENTO = "__CURSOR", TIMESTAMP_RAW = "__REALTIME_TIMESTAMP", UID_AUDIT = "_AUDIT_LOGINUID",
                     PID = "SYSLOG_PID", BOOT_ID = "_BOOT_ID", AUDIT_SESSION = "_AUDIT_SESSION", HOST = "_HOSTNAME",
                     SERVICIO = "SYSLOG_IDENTIFIER", PRIORIDAD_SYSLOG = "PRIORITY", MENSAJE = "MESSAGE")

.linea_journal <- function(linea) {
  if (is.na(linea) || !validUTF8(linea) || !startsWith(trimws(linea), "{")) return(NULL)
  # parse_json nunca interpreta la entrada como nombre de archivo o URL.
  j <- tryCatch(jsonlite::parse_json(linea, bigint_as_char = TRUE), error = function(e) NULL)
  if (is.null(j) || anyDuplicated(names(j))) return(NULL)
  valor <- function(campo) {
    v <- j[[campo]]
    if (is.numeric(v) && length(v) == 1L && is.finite(v) && v == floor(v) &&
        campo %in% c("__REALTIME_TIMESTAMP", "SYSLOG_PID", "_PID", "PRIORITY", "_AUDIT_LOGINUID", "_AUDIT_SESSION")) {
      return(sprintf("%.0f", v))
    }
    if (!is.character(v) || length(v) != 1L || !nzchar(trimws(v))) return(NA_character_)
    v
  }
  fila <- vapply(.campos_journal, valor, character(1))
  if (is.na(fila["PID"])) fila["PID"] <- valor("_PID")
  if (is.na(fila["ID_EVENTO"]) || !grepl("^[0-9]{1,17}$", fila["TIMESTAMP_RAW"])) return(NULL)
  fila
}

procesar_journal <- function(lineas, consultado = Sys.time(), advertencia = FALSE) {
  filas <- lapply(lineas, .linea_journal)
  validas <- Filter(Negate(is.null), filas)
  if (length(lineas) && !length(validas)) stop("JSON inválido o sin cursor y fecha válidos.", call. = FALSE)
  matriz <- if (length(validas)) do.call(rbind, validas) else matrix(character(), 0, length(.campos_journal))
  colnames(matriz) <- names(.campos_journal)
  d <- as.data.frame(matriz, stringsAsFactors = FALSE)
  duplicados <- duplicated(d$ID_EVENTO)
  d <- d[!duplicados, , drop = FALSE]
  d$FECHA_HORA <- as.POSIXct(as.numeric(d$TIMESTAMP_RAW) / 1e6, origin = "1970-01-01", tz = .bogota)
  d <- d[order(-as.numeric(d$FECHA_HORA), d$ID_EVENTO), , drop = FALSE]
  list(eventos = .interpretar_logs(d), consultado = consultado, advertencia = advertencia,
       rechazadas = length(lineas) - length(validas), duplicadas = sum(duplicados), sin_texto = sum(is.na(d$MENSAJE)))
}

leer_logs_cron <- function(usuario, timeout = 60L) {
  .autorizar(usuario)
  lector <- "/usr/local/sbin/racafe-cron/logs"
  .verificar_rutas(lector)
  dir <- tempfile("journal-")
  if (!dir.create(dir, mode = "0700")) stop("No se pudo aislar la lectura.", call. = FALSE)
  on.exit(unlink(dir, recursive = TRUE))
  salida <- file.path(dir, "salida")
  errores <- file.path(dir, "errores")
  status <- tryCatch(suppressWarnings(system2("/usr/bin/sudo", c("-n", lector), stdout = salida,
                                             stderr = errores, timeout = timeout)),
                     error = function(e) stop("No se pudo iniciar el lector.", call. = FALSE))
  if (status == 124L) stop("Tiempo de espera agotado al leer journal.", call. = FALSE)
  aviso <- file.exists(errores) && file.size(errores) > 0
  if (aviso && any(grepl("sudo:|permission denied|permiso denegado|not allowed|password is required",
                         readLines(errores, warn = FALSE), ignore.case = TRUE))) {
    stop("Sin permiso de lectura de journal.", call. = FALSE)
  }
  if (status != 0L) stop(sprintf("Error del lector de journal (código %s).", status), call. = FALSE)
  if (!file.exists(salida) || (aviso && !file.size(salida))) stop("Respuesta no disponible.", call. = FALSE)
  procesar_journal(readLines(salida, warn = FALSE, encoding = "UTF-8"), Sys.time(), aviso)
}
