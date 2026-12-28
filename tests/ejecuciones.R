source("APP/misc/config/parametros.R")
for (f in list.files("APP/misc/datos", full.names = TRUE)) source(f)
for (f in list.files("APP/misc/modules/ejecuciones", full.names = TRUE)) source(f)

.evento <- function(i, mensaje, segundos = i, pid = "47", sesion = "50") {
  j <- list(MESSAGE = mensaje, SYSLOG_PID = pid, PRIORITY = "3", SYSLOG_IDENTIFIER = "CROND", "_BOOT_ID" = "boot",
            "_PID" = "99", "_UID" = "0", "_HOSTNAME" = "pruebas", "_AUDIT_SESSION" = sesion,
            "__CURSOR" = paste0("cursor-", i), "__REALTIME_TIMESTAMP" = sprintf("%.0f", 1767243600000000 + segundos * 1e6))
  jsonlite::toJSON(j, auto_unbox = TRUE)
}
mensajes <- c("(ana) CMD (/bin/true)", "(ana) PAM ERROR (Authentication failure)",
              "(ana) FAILED to authorize user with PAM (expired password)",
              "(ana) PAM ERROR (expired password)", "(ana) Maximum number of sessions reached",
              "(ana) CMDEND (/bin/true)", "(ana) CMD (echo FAILED to authorize > /tmp/no_ejecutar)",
              "bad username", "RELOAD (/etc/crontab)", "<script>alert(123)</script>", "token=privado")
lineas <- vapply(seq_along(mensajes), function(i) .evento(i, mensajes[i], if (i >= 6) i + 1000 else i), character(1))
lineas <- c(lineas, .evento(12, NULL, pid = NULL), .evento(13, list(1L, 2L)), .evento(14, mensajes[1], 1),
            lineas[1], "malformado", "{}", "https://invalid.example")
catalogo <- .catalogo_logs(data.frame(ID = "abc", USUARIO = "ana", COMANDO = "/bin/true", DESCRIPCION = "Cierre"))
prueba <- procesar_journal(lineas, as.POSIXct("2026-01-01 10:00:00", tz = .bogota))
d <- .etiquetas_logs(.asociar_logs(prueba$eventos, catalogo))
fila <- function(i) d[d$ID_EVENTO == paste0("cursor-", i), ]
stopifnot(nrow(d) == 14, prueba$rechazadas == 3, prueba$sin_texto == 2, prueba$duplicadas == 1,
          fila(1)$TAREA == "Cierre", fila(1)$ID_GRUPO == fila(2)$ID_GRUPO, is.na(fila(2)$ID_TAREA),
          !identical(fila(1)$ID_GRUPO, fila(6)$ID_GRUPO), fila(12)$PID == "99", fila(10)$USUARIO == "No identificado",
          identical(unname(.conteos_logs(d)), c(14L, 3L, 1L, 1L, 1L)), fila(7)$TIPO_EVENTO == "Invocación",
          fila(4)$TIPO_EVENTO == "Contraseña vencida", fila(8)$TIPO_EVENTO == "Error de configuración",
          !any(grepl("privado", d$MENSAJE)), .fecha_logs(fila(1)$FECHA_HORA) == "01/01/2026 00:00:01",
          fila(1)$TIMESTAMP_RAW == "1767243601000000", nrow(procesar_journal(character())$eventos) == 0)
amb <- .asociar_logs(prueba$eventos, rbind(catalogo, catalogo))
stopifnot(any(amb$ESTADO_ASOCIACION == "Ambigua"), all(is.na(amb$ID_TAREA)))
limites <- .limites_logs("Personalizado", as.Date(c("2026-01-01", "2026-01-01")), prueba$consultado)
stopifnot(nrow(.filtrar_logs(d, limites, list(USUARIO = "ana"), "cierre")) == 3,
          !nrow(.filtrar_logs(d, limites - 86400, list(), "")),
          sum(.serie_logs(d, limites, d$FECHA_HORA)$Cantidad) == nrow(d),
          .vigente_logs(prueba, prueba$consultado + 59), !.vigente_logs(prueba, prueba$consultado + 61),
          inherits(try(procesar_journal("invalido"), silent = TRUE), "try-error"))
libro <- .libro_logs(d, prueba, list(Busqueda = " =1+1"), "prueba")
stopifnot(nrow(libro$Eventos) == 14L, startsWith(tail(libro$Metadatos$Valor, 1), "'"))
local({
  env <- new.env(parent = globalenv())
  sys.source("APP/misc/datos/05_journal.R", envir = env)
  env$.autorizar <- function(usuario) stopifnot(usuario %in% .autorizados)
  env$.verificar_rutas <- function(lector) stopifnot(lector == "/usr/local/sbin/racafe-cron/logs")
  env$system2 <- function(command, args, stdout, stderr, timeout) {
    stopifnot(command == "/usr/bin/sudo", identical(args, c("-n", "/usr/local/sbin/racafe-cron/logs")), timeout == 60L)
    writeLines(lineas, stdout)
    if (codigo == 1L) writeLines("sudo: permission denied", stderr)
    codigo
  }
  for (codigo in c(1L, 124L, 2L)) stopifnot(inherits(try(env$leer_logs_cron("htamara"), silent = TRUE), "try-error"))
  codigo <- 0L
  stopifnot(nrow(env$leer_logs_cron("hcyate")$eventos) == 14L)
})
extra <- procesar_journal(c(.evento(20, "CMD (echo user=otro)"),
                            .evento(21, "(ana) CMD (/opt/R/bin/Rscript '/srv/Cierre mensual.R' >> '/srv/C.log' 2>&1)"),
                            .evento(22, "(ana) CMD (/opt/R/bin/Rscript '/srv/Cierre mensual.R' >> '/srv/D.log' 2>&1)")))
ref <- .catalogo_logs(data.frame(ID = "id", USUARIO = "ana", DESCRIPCION = "Cierre",
                                 COMANDO = "/opt/R/bin/Rscript '/srv/Cierre mensual.R' >> '/srv/C.log' 2>&1"))
z <- .asociar_logs(extra$eventos, ref)
stopifnot(is.na(z$USUARIO[3]), identical(z$ID_TAREA, c(NA_character_, "id", NA_character_)))
largo <- .excel_seguro(data.frame(mensaje = strrep("a", 34000L)))
stopifnot(ncol(largo) == 3L, sum(nchar(unlist(largo))) == 34000L)
stopifnot(!nrow(.asociar_logs(procesar_journal(character())$eventos, catalogo)))
