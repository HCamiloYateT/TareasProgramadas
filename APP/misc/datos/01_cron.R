# Cronie usa la zona del sistema salvo CRON_TZ. La aplicación presenta las fechas en Bogotá.
.zona_cron <- function() {
  zona <- Sys.getenv("TP_ZONA")
  if (!nzchar(zona) && file.exists("/etc/timezone")) zona <- readLines("/etc/timezone", n = 1, warn = FALSE)
  if (!length(zona) || !nzchar(zona)) zona <- sub("^.*/zoneinfo/", "", Sys.readlink("/etc/localtime"))
  if (zona %in% OlsonNames()) zona else "Zona por verificar"
}

.leer_cuenta <- function(bin = Sys.which("crontab"), usuario = NULL) {
  argumentos <- "-l"
  if (!is.null(usuario)) {
    if (!grepl("^[a-z_][a-z0-9_-]{0,31}$", usuario) || usuario == "root") {
      return(list(estado = "Cuenta no admitida", lineas = NULL))
    }
    argumentos <- c("-u", usuario, "-l")
  }
  if (!nzchar(bin)) return(list(estado = "No se encontró crontab en PATH", lineas = NULL))
  errores <- tempfile()
  on.exit(unlink(errores))
  salida <- suppressWarnings(system2(bin, argumentos, stdout = TRUE, stderr = errores, env = "LC_ALL=C",
                                     timeout = 8))
  if (is.null(attr(salida, "status"))) return(list(estado = "Leído", lineas = salida))
  mensaje <- readLines(errores, warn = FALSE)
  if (any(grepl("no crontab for", mensaje, fixed = TRUE))) return(list(estado = "Sin crontab", lineas = NULL))
  list(estado = "Lectura fallida. Verifique permisos de la cuenta Linux", lineas = NULL)
}

# Mostrar solo el ejecutable o el nombre de un script, nunca argumentos ni variables de entorno.
.programa_cron <- function(cmd) {
  archivo <- grep("^[[:alnum:]_./-]+[.](R|r|py|sh)$", cmd, value = TRUE)
  if (length(archivo)) return(basename(archivo[1]))
  if (grepl("^[[:alnum:]_./-]+$", cmd[1])) basename(cmd[1]) else "Comando protegido"
}

.filas_cron <- function(lineas, fuente, cuenta, zona, sistema = FALSE) {
  filas <- list()
  id <- ""
  for (i in seq_along(lineas)) {
    s <- trimws(lineas[i])
    if (startsWith(s, "## id:")) id <- trimws(sub("^## id:", "", s))
    if (!nzchar(s) || startsWith(s, "#")) next
    if (grepl("^[[:alnum:]_]+[[:space:]]*=", s)) {
      if (grepl("^CRON_TZ[[:space:]]*=", s)) zona <- gsub("[\"']", "", trimws(sub("^[^=]*=", "", s)))
      next
    }
    partes <- strsplit(s, "[[:space:]]+")[[1]]
    n <- if (startsWith(s, "@")) 1L else 5L
    valido <- length(partes) > n + sistema
    horario <- if (valido) paste(partes[seq_len(n)], collapse = " ") else "Revisar sintaxis"
    programa <- if (valido) .programa_cron(partes[-seq_len(n + sistema)]) else "Sin identificar"
    usuario <- if (sistema && valido) partes[n + 1L] else cuenta
    etiqueta <- if (grepl("^[[:alnum:]_.-]{1,80}$", id)) id else programa
    filas[[length(filas) + 1L]] <- data.frame(Tarea = paste0(etiqueta, " · ", fuente, ":", i), Programa = programa,
      Cuenta = usuario, Horario = horario, Zona = zona, Fuente = fuente, Estado = if (valido) "Definida" else "Revisar")
    id <- ""
  }
  do.call(rbind, filas)
}

.inventario_cron <- function(etc = "/etc", lector = .leer_cuenta, cuentas = Sys.getenv("TP_CUENTAS")) {
  cuenta <- unname(Sys.info()[["effective_user"]])
  zona <- .zona_cron()
  fuentes <- filas <- list()
  registrar <- function(fuente, estado, tabla = NULL) {
    fuentes[[length(fuentes) + 1L]] <<- data.frame(Fuente = fuente, Resultado = estado, Entradas = NROW(tabla))
    if (NROW(tabla)) filas[[length(filas) + 1L]] <<- tabla
  }
  personal <- tryCatch(lector(), error = function(e) list(estado = "Error al ejecutar crontab -l"))
  registrar(paste("crontab -l", cuenta), personal$estado, .filas_cron(personal$lineas, "usuario", cuenta, zona))
  if (any(startsWith(as.character(personal$lineas), "## cronR job"))) {
    ids <- sub("^## id:[ ]*", "", grep("^## id:", personal$lineas, value = TRUE))
    trabajos <- tryCatch(suppressMessages(cronR::cron_ls(id = ids)), error = function(e) NULL)
    registrar("cronR", if (length(trabajos) == length(ids) && length(ids)) "Leído" else "Revisar bloques cronR")
  }
  extras <- trimws(strsplit(cuentas, ",", fixed = TRUE)[[1]])
  for (usuario in setdiff(extras, c("", cuenta))) {
    adicional <- tryCatch(lector(usuario = usuario), error = function(e) list(estado = "Error al consultar la cuenta"))
    registrar(paste("crontab -l", usuario), adicional$estado, .filas_cron(adicional$lineas, usuario, usuario, zona))
  }
  archivo <- function(ruta) {
    if (!file.exists(ruta)) return(registrar(ruta, "No encontrado"))
    if (file.access(ruta, 4) != 0) return(registrar(ruta, "Sin permiso"))
    tryCatch({
      contenido <- readLines(ruta, warn = FALSE)
      registrar(ruta, "Leído", .filas_cron(contenido, ruta, "Por verificar", zona, TRUE))
    }, error = function(e) registrar(ruta, "Error de lectura"))
  }
  archivo(file.path(etc, "crontab"))
  for (nombre in c("cron.d", "cron.hourly", "cron.daily", "cron.weekly", "cron.monthly")) {
    ruta <- file.path(etc, nombre)
    if (!dir.exists(ruta)) {
      registrar(ruta, "No encontrado")
    } else if (file.access(ruta, 5) != 0) {
      registrar(ruta, "Sin permiso")
    } else {
      rutas <- list.files(ruta, pattern = "^[[:alnum:]_-]+$", full.names = TRUE)
      rutas <- rutas[!dir.exists(rutas) & !nzchar(Sys.readlink(rutas))]
      if (!length(rutas)) registrar(ruta, "Sin archivos regulares")
      for (f in rutas) {
        if (nombre == "cron.d") {
          archivo(f)
        } else {
          registrar(f, "Script detectado", data.frame(Tarea = paste(nombre, basename(f)), Programa = basename(f),
            Cuenta = "Por verificar", Horario = nombre, Zona = zona, Fuente = ruta, Estado = "Ejecución sin verificar"))
        }
      }
    }
  }
  tareas <- do.call(rbind, filas)
  fuentes <- do.call(rbind, fuentes)
  alertas <- fuentes[!fuentes$Resultado %in% c("Leído", "Script detectado", "Sin archivos regulares", "Sin crontab"), ]
  alertas <- data.frame(Tarea = alertas$Fuente, Aviso = alertas$Resultado)
  calendario <- if (NROW(tareas)) tareas[c("Horario", "Zona", "Tarea", "Cuenta")] else NULL
  list(modo = "Lectura local", rol = cuenta, estado = personal$estado, host = Sys.info()[["nodename"]],
       fecha = format(Sys.time(), "%d/%m/%Y %H:%M:%S", tz = "America/Bogota"), Tareas = tareas,
       Calendario = calendario, Configuracion = fuentes, Alertas = alertas)
}
