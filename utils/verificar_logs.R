# Desde RStudio en OEAPP, con la cuenta efectiva autorizada. No imprime mensajes, comandos ni cursores.
local({
  sys.source("APP/misc/config/parametros.R", envir = environment())
  for (archivo in c("01_cron.R", "04_eventos.R", "05_journal.R")) {
    sys.source(file.path("APP/misc/datos", archivo), envir = environment())
  }
  cuenta <- Sys.info()[["effective_user"]]
  corte <- leer_logs_cron(cuenta)
  d <- corte$eventos
  cat("Servidor", Sys.info()[["nodename"]], "· cuenta", cuenta, "· eventos", nrow(d), "\n")
  cat("Rechazados", corte$rechazadas, "· duplicados", corte$duplicadas, "· sin texto", corte$sin_texto,
      "· advertencias", corte$advertencia, "\n")
  if (nrow(d)) print(format(range(d$FECHA_HORA), "%d/%m/%Y %H:%M:%S", tz = .bogota))
  print(table(d$TIPO_EVENTO))
})
