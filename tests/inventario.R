source("APP/misc/config/parametros.R")
for (f in list.files("APP/misc/datos", full.names = TRUE)) source(f)
source("APP/misc/modules/inicio/00_datos.R")

esperar_error <- function(expr) stopifnot(inherits(try(expr, silent = TRUE), "try-error"))
esperar_error(.autorizar("otro", "htamara"))
esperar_error(.autorizar("htamara", "root"))
.autorizar("HCYATE", "hcyate")
directorios <- unlist(lapply(.periodicos, function(dir) {
  c(paste("=== DIRECTORY:", dir, "==="), "total 0", "drwxr-xr-x. 2 root root 1 Apr 2 12:00 .",
    "drwxr-xr-x. 2 root root 1 Apr 2 12:00 ..")
}))
x <- c("", "=== USER: vacio ===", "", "=== USER: ana ===", "TOKEN=secreto", "## cronR job", "## id:   job_abc",
       "## tags: BI", "## desc: Cierre", "0 7 * * MON-FRI /opt/R/4.1/bin/Rscript '/a b.R' >> '/a b.log' 2>&1",
       "# */5 * * * * /usr/bin/python reporte.py --password secreto", "CRON_TZ=UTC", "0 15 * * * /bin/true",
       "99 0 * * * /bin/false", "=== SYSTEM: /etc/crontab ===", "@reboot root /srv/inicio.sh",
       "=== SYSTEM: /etc/cron.d/kill_high_cpu ===", "* * * * * /bin/bash /tmp/cpu.sh",
       "=== SYSTEM: /etc/anacrontab ===", "1 5 cron.daily run-parts /etc/cron.daily",
       directorios, "-rwxr-xr-x. 1 root root 12 Apr 2 12:00 script semanal")
ahora <- as.POSIXct("2026-01-02 08:00:00", tz = .bogota)
d <- procesar_inventario(x, ahora)
stopifnot(nrow(d) == 8, d$LINEA_ORIGEN[1] == 6L, d$ID_CRONR[1] == "job_abc", d$TAGS[1] == "BI",
          d$SCRIPT[1] == "/a b.R", d$LOG[1] == "/a b.log", d$PROXIMA_EJECUCION[1] == "05/01/2026 07:00:00",
          !d$HABILITADA[2], is.na(d$PROXIMA_EJECUCION[2]), d$PROXIMA_EJECUCION[3] == "02/01/2026 10:00:00",
          !d$VALIDA[4], d$USUARIO[5] == "root", !d$VALIDA[6], d$VALIDA[7], is.na(d$VALIDA[8]),
          d$EJECUTABLE[8] == "/etc/cron.monthly/script semanal")
p <- .preparar(.proteger(d))
stopifnot(!any(grepl("secreto", unlist(p))), p$COMANDO[1] == d$COMANDO[1],
          nrow(.filtrar(p, list(USUARIO = "ana"), "cierre")) == 1L,
          identical(d$ID, procesar_inventario(c("", x), ahora)$ID))
esperar_error(procesar_inventario(head(x, -2)))
esperar_error(procesar_inventario(character()))
esperar_error(.horario("0 0 31 FEB *", ahora, .bogota))
stopifnot(.horario("*/15 * * * *", ahora, .bogota)$fecha == "02/01/2026 08:15:00",
          .horario("0 0 29 FEB *", ahora, .bogota)$fecha == "29/02/2028 00:00:00",
          .horario("0 0 31 * MON", ahora, .bogota)$fecha == "05/01/2026 00:00:00")
vacio <- .preparar(procesar_inventario(c("=== SYSTEM: /etc/crontab ===", directorios)))
stopifnot(nrow(vacio) == 0L)
riesgo <- c("=== USER: ana ===", "0 0 * * * Rscript job.R > out.log -p privado",
            "0 1 * * * API_KEY=privado /bin/echo hola", "=== SYSTEM: /etc/crontab ===", directorios)
stopifnot(!any(grepl("privado", unlist(.proteger(procesar_inventario(riesgo))))))

# Dobles aislados para el límite de permisos y transporte. Nunca se llama al sudo real.
local({
  entorno <- new.env(parent = globalenv())
  sys.source("APP/misc/datos/01_cron.R", envir = entorno)
  entorno$.autorizar <- function(usuario) stopifnot(usuario == "htamara")
  entorno$.verificar_rutas <- function() invisible(TRUE)
  entorno$system2 <- function(command, args, stdout, stderr, timeout) {
    stopifnot(command == "/usr/bin/sudo", identical(args, c("-n", .inventory)), stdout, timeout == 20L)
    if (modo == "timeout") return(structure(character(), status = 124L))
    if (modo == "denegado") return(structure(character(), status = 1L))
    if (modo == "parcial") writeLines("aviso privado", stderr)
    x
  }
  for (modo in c("timeout", "denegado", "parcial")) esperar_error(entorno$leer_inventario("htamara"))
  modo <- "lectura"
  resultado <- entorno$leer_inventario("htamara")
  stopifnot(nrow(resultado) == 8L, !any(grepl("secreto", unlist(resultado))))
})
