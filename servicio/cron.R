args <- commandArgs(trailingOnly = TRUE)
archivo <- args[2]
if (args[1] == "instalar") {
  stopifnot(grepl("^/[A-Za-z0-9_./-]+$", archivo))
  cronR::cron_load(archivo, ask = FALSE)
} else {
  # cron_add consulta crontab incluso en dry_run. Aislar esa consulta de la cuenta real.
  datos <- jsonlite::read_json(archivo)
  previo <- Sys.getenv("PATH")
  Sys.setenv(PATH = tempdir())
  lineas <- "# TareasProgramadas v1"
  for (d in datos) {
    if (!d$activa) next
    mensajes <- capture.output(
      cronR::cron_add(command = d$comando, frequency = d$regla, id = d$id, description = d$nombre,
                      tags = d$equipo, ask = FALSE, dry_run = TRUE), type = "message")
    inicio <- which(mensajes == "## cronR job")
    stopifnot(length(inicio) == 1, mensajes[inicio + 4] == paste(d$regla, d$comando))
    lineas <- c(lineas, mensajes[inicio:(inicio + 4)], "")
  }
  Sys.setenv(PATH = previo)
  writeLines(lineas, args[3])
}
