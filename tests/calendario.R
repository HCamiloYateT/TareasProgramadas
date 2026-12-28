source("APP/misc/config/parametros.R")
for (f in list.files("APP/misc/datos", full.names = TRUE)) source(f)
source("APP/misc/modules/calendario/00_vistas.R")
.reglas <- function(expr) {
  do.call(rbind, lapply(seq_along(expr), function(i) {
    .fila(paste(expr[i], "/usr/bin/true"), "Usuario", "prueba", i, "ana",
          list(id = paste0("job", i), desc = "Prueba", tags = ""), .bogota, Sys.time())
  }))
}
dia <- as.POSIXct("2024-01-01 00:00:00", tz = .bogota)
contar <- function(expr, dias = 1, inicio = dia) {
  nrow(proyectar_cron(.reglas(expr), inicio, inicio + dias * 86400)$ocurrencias)
}
stopifnot(contar("0 * * * *") == 24, contar("*/15 * * * *") == 96, contar("40-59 7 * * *") == 20,
          contar("0 8 5-20 * *", 31) == 16, contar("0 7 * * 1-5", 7) == 5, contar("0 10 * * sun", 7) == 1,
          contar("0 0 1 * 1", 31) == 5, contar("0 0 29 2 *", 29, dia + 31 * 86400) == 1,
          contar("0 0 29 2 *", 28, dia + 397 * 86400) == 0, contar("@reboot") == 0,
          contar("0 0 */2 * 1", 7) == 1, contar("0 0 * Jan 7", 7) == 1, contar("0,30 0-23/2 * * *") == 24,
          contar("99 0 * * *") == 0, contar("# 0 0 * * *") == 0)
d <- .reglas(c("@daily", "@daily", "@hourly"))
p <- proyectar_cron(d, dia, dia + 86400)
stopifnot(nrow(p$ocurrencias) == 26, !anyDuplicated(p$ocurrencias$ID_OCURRENCIA),
          sum(.resumen_cal(p)$n) == 26, .resumen_cal(p)$n[1] == 3)
d$ZONA <- "UTC"
stopifnot(proyectar_cron(d[1, ], dia, dia + 86400)$ocurrencias$HORA == 19)
d$ZONA <- "America/New_York"
stopifnot(nrow(proyectar_cron(d, dia + 69 * 86400, dia + 70 * 86400)$diagnosticos) == 3)
d$ZONA <- "Desconocida"
stopifnot(nrow(proyectar_cron(d, dia, dia + 86400)$diagnosticos) == 3)
stopifnot(.mover_cal(as.Date("2024-01-31"), "Mes", 1) == as.Date("2024-02-29"),
          .mover_cal(as.Date("2024-01-01"), "Mes", -1) == as.Date("2023-12-01"),
          .periodo_cal(as.Date("2024-01-07"), "Semana")[1] == dia,
          inherits(try(proyectar_cron(.reglas("@hourly"), dia, dia + 86400, limite = 5), silent = TRUE), "try-error"))
directorios <- unlist(lapply(.periodicos, function(dir) {
  c(paste("=== DIRECTORY:", dir, "==="), "drwxr-xr-x. 1 root root 1 Apr 2 12:00 .",
    "drwxr-xr-x. 1 root root 1 Apr 2 12:00 ..")
}))
f <- procesar_inventario(c("=== SYSTEM: /etc/anacrontab ===", "START_HOURS_RANGE=3-22", "RANDOM_DELAY=45",
                           "1 5 cron.daily run-parts /etc/cron.daily", "=== SYSTEM: /etc/cron.d/test ===",
                           "0 0 * * * /bin/bash prueba", directorios))
a <- proyectar_cron(f, dia, dia + 86400)
stopifnot(!nrow(a$ocurrencias), a$diagnosticos$DESDE[1] == "03:00", a$diagnosticos$ALEATORIO[1] == "45",
          a$diagnosticos$MOTIVO[2] == "Inválida")
