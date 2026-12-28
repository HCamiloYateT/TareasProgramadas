# Desde la raíz del proyecto en RStudio. No imprime líneas de cron ni argumentos.
local({
  sys.source("APP/misc/config/parametros.R", envir = environment())
  for (archivo in list.files("APP/misc/datos", pattern = "[.]R$", full.names = TRUE)) {
    sys.source(archivo, envir = environment())
  }
  cuenta <- Sys.info()[["effective_user"]]
  cat("Servidor", Sys.info()[["nodename"]], "· cuenta efectiva", cuenta, "\n")
  datos <- leer_inventario(cuenta)
  print(table(datos$TIPO_ORIGEN, useNA = "ifany"))
  cat("Registros", nrow(datos), "· reglas inválidas", sum(datos$VALIDA %in% FALSE), "\n")
})
