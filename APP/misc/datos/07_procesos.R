.secciones_ps <- c("TIMESTAMP", "CROND", "PROCESSES", "MEMORY", "LOAD", "CPU", "UPTIME", "SESSIONS")

.exigir_ps <- function(ok, campo) {
  if (!isTRUE(ok)) stop(paste("Lectura incompleta o inválida en", campo), call. = FALSE)
}

.extraer_ps <- function(x) {
  x <- trimws(x)
  x <- x[nzchar(x)]
  marcas <- grep("^===\\s*[A-Z_]+\\s*===$", x)
  etiquetas <- trimws(gsub("===", "", x[marcas], fixed = TRUE))
  .exigir_ps(setequal(etiquetas, .secciones_ps) && !anyDuplicated(etiquetas) && marcas[1] == 1, "secciones")
  fin <- c(marcas[-1] - 1L, length(x))
  setNames(lapply(seq_along(marcas), function(i) x[marcas[i] + seq_len(fin[i] - marcas[i])]), etiquetas)
}

.fecha_ps <- function(mes, dia, hora, anio, offset) {
  m <- match(mes, month.abb)
  texto <- sprintf("%s-%02d-%02d %s %s", anio, m, as.integer(dia), hora, offset)
  as.POSIXct(texto, format = "%Y-%m-%d %H:%M:%S %z", tz = "UTC")
}

.filas_ps <- function(lineas, offset, fecha) {
  if (length(lineas) && grepl("^PID[[:space:]]+PPID", lineas[1])) lineas <- lineas[-1]
  patron <- paste0("^([0-9]+) +([0-9]+) +(\\S+) +[A-Z][a-z]{2} +([A-Z][a-z]{2}) +([0-9]{1,2}) +",
                   "([0-9]{2}:[0-9]{2}:[0-9]{2}) +([0-9]{4}) +([0-9]+) +([0-9.]+) +([0-9.]+) +",
                   "([0-9]+) +([0-9]+) +(\\S+) +(.+)$")
  lineas <- gsub("\t", " ", lineas)
  m <- regmatches(lineas, regexec(patron, lineas, perl = TRUE))
  m <- m[lengths(m) == 15L]
  .exigir_ps(length(m) > 0, "PROCESSES")
  z <- do.call(rbind, m)[, -1, drop = FALSE]
  d <- data.frame(PID = as.numeric(z[, 1]), PPID = as.numeric(z[, 2]), USUARIO = z[, 3],
    INICIO = .fecha_ps(z[, 4], z[, 5], z[, 6], z[, 7], offset), DURACION_SEG = as.numeric(z[, 8]),
    CPU_PCT_PS = as.numeric(z[, 9]), MEM_PCT = as.numeric(z[, 10]), RSS_KIB = as.numeric(z[, 11]),
    HILOS = as.numeric(z[, 12]), STAT = z[, 13], COMM = .proteger_logs(z[, 14]))
  d <- d[complete.cases(d) & d$PID > 0 & as.numeric(d$INICIO) <= as.numeric(fecha) + 10, , drop = FALSE]
  .exigir_ps(nrow(d) > 0 && !anyDuplicated(d$PID), "PID")
  attr(d$INICIO, "tzone") <- .bogota
  d$CLAVE <- paste(d$PID, as.numeric(d$INICIO), sep = "-")
  d$FECHA_CAPTURA <- fecha
  d$SNAPSHOT_ID <- paste(Sys.info()[["nodename"]], as.numeric(fecha), sep = "@")
  d$ESTADO <- substr(d$STAT, 1, 1)
  list(datos = d, rechazadas = length(lineas) - nrow(d))
}

.recursos_ps <- function(s) {
  numeros <- function(x, n, campo) {
    .exigir_ps(length(x) == 1L, campo)
    valores <- suppressWarnings(as.numeric(strsplit(trimws(x), "[[:space:]]+")[[1]][seq_len(n)]))
    .exigir_ps(all(is.finite(valores) & valores >= 0), campo)
    valores
  }
  memoria <- function(tipo, n) {
    fila <- grep(paste0("^", tipo, ":"), s$MEMORY, value = TRUE)
    numeros(sub("^[^:]+:", "", fila), n, "MEMORY") / 1024^3
  }
  ram <- memoria("Mem", 6L)
  swap <- memoria("Swap", 3L)
  carga <- numeros(s$LOAD, 3, "LOAD")
  cpu <- numeros(paste(s$CPU, collapse = " "), 2, "CPU")
  .exigir_ps(all(cpu >= 1 & cpu == floor(cpu)) && ram[1] > 0 && ram[6] <= ram[1], "recursos")
  data.frame(RAM_GIB = ram[1], USADA_GIB = ram[2], DISPONIBLE_GIB = ram[6], SWAP_GIB = swap[1],
             SWAP_USADA_GIB = swap[2], CARGA_1 = carga[1], CARGA_5 = carga[2], CARGA_15 = carga[3],
             CPU_DISPONIBLES = cpu[1], CPU_REPORTADAS = cpu[2], UPTIME_SEG = numeros(s$UPTIME, 2, "UPTIME")[1])
}

procesar_procesos <- function(lineas) {
  s <- .extraer_ps(lineas)
  .exigir_ps(length(s$TIMESTAMP) == 1 && grepl("[+-][0-9]{2}:[0-9]{2}$", s$TIMESTAMP), "TIMESTAMP")
  sello <- sub(":([0-9]{2})$", "\\1", s$TIMESTAMP)
  fecha <- as.POSIXct(sello, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
  .exigir_ps(!is.na(fecha), "TIMESTAMP")
  attr(fecha, "tzone") <- .bogota
  valor <- function(k) {
    fila <- grep(paste0("^", k, " *="), s$CROND, value = TRUE)
    .exigir_ps(length(fila) == 1L && grepl("= *[[:alnum:]_-]+$", fila), "CROND")
    trimws(sub("^[^=]*=", "", fila))
  }
  principal <- as.numeric(valor("MainPID"))
  .exigir_ps(is.finite(principal) && principal >= 0, "MainPID")
  estado <- valor("ActiveState")
  subestado <- valor("SubState")
  filas <- .filas_ps(s$PROCESSES, substring(sello, nchar(sello) - 4L), fecha)
  p <- filas$datos
  .exigir_ps(isTRUE(all(p$HILOS >= 1)) && isTRUE(all(p$CPU_PCT_PS >= 0)), "métricas de ps")
  validado <- principal > 0 && any(p$PID == principal & tolower(p$COMM) == "crond")
  p <- .arbol_ps(p, if (validado) principal else NA_real_)
  m <- strsplit(s$SESSIONS, "[[:space:]]+")
  ok <- vapply(m, function(x) length(x) >= 3 && grepl("^[0-9]+$", x[2]), logical(1))
  .exigir_ps(!length(m) || any(ok), "SESSIONS")
  sesiones <- data.frame(SESION = vapply(m[ok], `[[`, character(1), 1L),
                         USUARIO = vapply(m[ok], `[[`, character(1), 3L))
  list(fecha = fecha, original = s$TIMESTAMP, servidor = Sys.info()[["nodename"]], procesos = p,
       estado = paste(estado, subestado, sep = " / "), principal = principal, validado = validado,
       recursos = .recursos_ps(s), sesiones = sesiones, rechazadas = filas$rechazadas, omitidas = sum(!ok))
}

leer_procesos <- function(usuario) {
  .autorizar(usuario)
  lector <- "/usr/local/sbin/racafe-cron/active-processes"
  .verificar_rutas(lector)
  ruta <- tempfile("procesos-")
  .exigir_ps(dir.create(ruta, mode = "0700"), "directorio temporal")
  on.exit(unlink(ruta, recursive = TRUE))
  salida <- file.path(ruta, "stdout")
  errores <- file.path(ruta, "stderr")
  t <- proc.time()[3]
  codigo <- system2("/usr/bin/sudo", c("-n", lector), stdout = salida, stderr = errores, timeout = 8L)
  if (codigo == 124L) stop("Tiempo de espera agotado (8 s).", call. = FALSE)
  if (codigo != 0L || isTRUE(file.size(errores) > 0)) stop("Revise el lector y su autorización.", call. = FALSE)
  r <- procesar_procesos(readLines(salida, warn = FALSE, encoding = "UTF-8"))
  r$latencia <- unname(proc.time()[3] - t)
  r
}
