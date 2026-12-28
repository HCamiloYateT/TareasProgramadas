.periodos_logs <- c("Toda la cobertura", "Hoy", "Últimas 24 horas", "Últimos 7 días", "Últimos 30 días", "Personalizado")
.filtros_logs <- c(USUARIO = "Usuario Linux", TAREA = "Tarea", TIPO_EVENTO = "Evento", SEVERIDAD = "Severidad")
.kpi_logs <- c("Total eventos", "Invocaciones", "Fallos de autorización", "Errores de sesión", "Finalizaciones registradas")
.categorias_logs <- c("", .tipos_logs[c(2, 3, 4, 1)])
.nota_logs <- paste("Fuente: journal de crond · Ventana solicitada de 30 días. La evidencia puede tener interrupciones.",
                    "CMD registra una invocación y CMDEND un final. Ninguno confirma éxito, duración o código de salida.",
                    "La asociación compara con el inventario actual y puede diferir de la programación histórica.")

.fecha_logs <- function(x) format(x, "%d/%m/%Y %H:%M:%S", tz = .bogota)

.cobertura_logs <- function(d) {
  if (!nrow(d)) return("Sin evidencia disponible")
  paste(.fecha_logs(range(d$FECHA_HORA)), collapse = " — ")
}

.etiquetas_logs <- function(d) {
  d$USUARIO[is.na(d$USUARIO)] <- "No identificado"
  d$TAREA <- d$DESCRIPCION
  d$TAREA[is.na(d$TAREA)] <- "Sin asociación"
  d$TAREA[d$ESTADO_ASOCIACION == "Ambigua"] <- "Asociación ambigua"
  d
}

.limites_logs <- function(periodo, fechas, ahora) {
  hoy <- as.Date(ahora, tz = .bogota)
  medianoche <- function(dia) as.POSIXct(paste(dia, "00:00:00"), tz = .bogota)
  if (periodo == "Toda la cobertura") return(NULL)
  if (periodo == "Hoy") return(medianoche(c(hoy, hoy + 1L)))
  if (periodo == "Personalizado") {
    if (length(fechas) != 2L || anyNA(fechas) || fechas[1] > fechas[2]) return(NULL)
    return(medianoche(c(fechas[1], fechas[2] + 1L)))
  }
  dias <- match(periodo, .periodos_logs[3:5])
  c(ahora - c(1, 7, 30)[dias] * 86400, ahora + 0.000001)
}

.filtrar_logs <- function(d, limites, filtros, buscar) {
  if (length(limites)) d <- d[d$FECHA_HORA >= limites[1] & d$FECHA_HORA < limites[2], , drop = FALSE]
  for (k in names(.filtros_logs)) {
    if (length(filtros[[k]])) d <- d[d[[k]] %in% filtros[[k]], , drop = FALSE]
  }
  if (length(buscar) && nzchar(trimws(buscar))) {
    columnas <- c("USUARIO", "TAREA", "PID", "COMANDO", "MENSAJE")
    ok <- lapply(d[columnas], function(x) grepl(tolower(trimws(buscar)), tolower(x), fixed = TRUE))
    d <- d[Reduce(`|`, ok), , drop = FALSE]
  }
  d
}

.conteos_logs <- function(d) {
  c(nrow(d), vapply(.categorias_logs[-1], function(x) sum(d$TIPO_EVENTO == x), integer(1)))
}

.serie_logs <- function(d, limites, evidencia) {
  if (!nrow(d)) return(NULL)
  inicio <- min(evidencia)
  fin <- max(evidencia)
  if (length(limites)) {
    inicio <- max(inicio, limites[1])
    fin <- min(fin, limites[2] - 0.000001)
  }
  hora <- as.numeric(difftime(fin, inicio, units = "hours")) <= 48
  formato <- if (hora) "%Y-%m-%d %H:00" else "%Y-%m-%d"
  paso <- if (hora) "hour" else "day"
  cortes <- seq(as.POSIXct(trunc(inicio, paste0(paso, "s"))), as.POSIXct(trunc(fin, paste0(paso, "s"))), by = paso)
  etiquetas <- format(cortes, formato, tz = .bogota)
  fechas <- factor(format(d$FECHA_HORA, formato, tz = .bogota), levels = etiquetas)
  as.data.frame(table(Periodo = fechas, Evento = d$TIPO_EVENTO), responseName = "Cantidad", stringsAsFactors = FALSE)
}

.calidad_logs <- function(corte) {
  paste("Evidencia global", .cobertura_logs(corte$eventos), "· Consulta", .fecha_logs(corte$consultado),
        "· Rechazados", corte$rechazadas, "· Duplicados", corte$duplicadas, "· Sin texto", corte$sin_texto,
        if (corte$advertencia || corte$rechazadas > 0) "· Extracción parcial" else "",
        if (!isTRUE(corte$catalogo)) "· Inventario no disponible para asociación" else "")
}

.excel_seguro <- function(d) {
  for (k in names(d)) {
    x <- d[[k]]
    if (inherits(x, "POSIXct")) x <- .fecha_logs(x)
    if (is.character(x)) {
      # Excel admite 32.767 caracteres por celda. Separar textos largos sin perder el final.
      partes <- max(1, ceiling(nchar(x) / 15000), na.rm = TRUE)
      for (j in seq_len(partes)) {
        valor <- substring(x, 1L + (j - 1L) * 15000L, j * 15000L)
        riesgo <- grepl("^[[:space:]]*[=+@-]", valor)
        valor[riesgo] <- paste0("'", valor[riesgo])
        d[[if (j == 1L) k else paste0(k, "_", j)]] <- valor
      }
      next
    }
    d[[k]] <- x
  }
  d
}

.libro_logs <- function(d, corte, filtros, estado) {
  meta <- c(Fuente = .nota_logs, Cobertura = .calidad_logs(corte), Estado = estado, Registros = nrow(d),
            vapply(filtros, function(x) if (length(x)) paste(x, collapse = ", ") else "Todos", character(1)))
  list(Eventos = .excel_seguro(d), Metadatos = .excel_seguro(data.frame(Campo = names(meta), Valor = unname(meta))))
}
