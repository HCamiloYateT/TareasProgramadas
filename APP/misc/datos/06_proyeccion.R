# La línea de tiempo se recorre por instantes, sin sumar minutos locales ambiguos.
.periodo_cal <- function(fecha, vista) {
  dia <- as.Date(fecha)
  if (vista == "Semana") dia <- dia - (as.POSIXlt(dia)$wday + 6L) %% 7L
  if (vista == "Mes") dia <- as.Date(format(dia, "%Y-%m-01"))
  fin <- switch(vista, Semana = dia + 7, Mes = seq(dia, by = "month", length.out = 2)[2], Día = dia + 1)
  as.POSIXct(paste(c(dia, fin), "00:00:00"), tz = .bogota)
}

.mover_cal <- function(fecha, vista, paso) {
  if (vista != "Mes") return(fecha + paso * if (vista == "Semana") 7 else 1)
  mes <- as.Date(format(fecha, "%Y-%m-01"))
  destino <- seq(mes, by = paste(paso, "month"), length.out = 2)[2]
  min(destino + as.integer(format(fecha, "%d")) - 1, seq(destino, by = "month", length.out = 2)[2] - 1)
}

.minutos_cron <- function(expr, local) {
  if (expr %in% names(.macros)) expr <- .macros[[expr]]
  p <- strsplit(trimws(expr), "[[:space:]]+")[[1]]
  if (length(p) != 5L || any(grepl("(^|,)-|--|/-", p))) stop("Sintaxis no admitida")
  minutos <- .campo(p[1], 0L, 59L)
  horas <- .campo(p[2], 0L, 23L)
  dias <- .campo(p[3], 1L, 31L)
  meses <- .campo(p[4], 1L, 12L, toupper(month.abb))
  semana <- .campo(p[5], 0L, 7L, c("SUN", "MON", "TUE", "WED", "THU", "FRI", "SAT")) %% 7L
  dom <- local$mday %in% dias
  dow <- local$wday %in% semana
  coincide <- if (any(startsWith(p[c(3, 5)], "*"))) dom & dow else dom | dow
  which(coincide & local$min %in% minutos & local$hour %in% horas & (local$mon + 1L) %in% meses)
}

proyectar_cron <- function(inventario, inicio, fin, zona = .bogota, dias = getOption("racafe.cal.dias", 62),
                           limite = getOption("racafe.cal.max", 200000L)) {
  stopifnot(inherits(inicio, "POSIXct"), inherits(fin, "POSIXct"), fin > inicio, zona %in% OlsonNames())
  reducir <- "Se excedió el límite de proyección. Reduzca el periodo o filtre las tareas."
  if (as.numeric(difftime(fin, inicio, units = "days")) > dias) stop(reducir, call. = FALSE)
  base <- ceiling(as.numeric(inicio) / 60) * 60
  tiempos <- as.POSIXct(base + 60 * (seq_len(ceiling((as.numeric(fin) - base) / 60)) - 1),
                        origin = "1970-01-01", tz = zona)
  d <- inventario
  for (k in c("VENTANA", "ALEATORIO", "DISPARADOR")) if (!k %in% names(d)) d[[k]] <- rep("", nrow(d))
  d$TIPO_PROYECCION <- rep("Exacta", nrow(d))
  d$MOTIVO <- d$DESDE <- d$HASTA <- rep("", nrow(d))
  indices <- vector("list", nrow(d))
  total <- 0L
  zonas <- new.env(parent = emptyenv())
  for (i in seq_len(nrow(d))) {
    t <- d[i, ]
    z <- t$ZONA
    motivo <- ""
    if (t$TIPO_ORIGEN == "Periódico") {
      motivo <- paste("Archivo de", t$ARCHIVO_ORIGEN, "· Depende de run-parts y de su elegibilidad")
    } else if (identical(t$HABILITADA, FALSE)) {
      motivo <- "Deshabilitada"
    } else if (identical(t$VALIDA, FALSE)) {
      motivo <- "Inválida"
    } else if (t$TIPO_ORIGEN == "Anacron") {
      rango <- as.integer(strsplit(if (t$VENTANA == "Desconocida") "" else t$VENTANA, "-", fixed = TRUE)[[1]])
      if (length(rango) == 2L && rango[1] < rango[2] && rango[2] <= 24) {
        d$DESDE[i] <- sprintf("%02d:00", rango[1])
        d$HASTA[i] <- sprintf("%02d:00", rango[2])
        d$TIPO_PROYECCION[i] <- "Ventana estimada"
      }
      motivo <- paste("Anacron · retraso", strsplit(t$EXPRESION_CRON, " ")[[1]][2], "min · depende del ciclo previo")
    } else if (!isTRUE(t$VALIDA) || !isTRUE(t$HABILITADA) || is.na(t$USUARIO)) {
      motivo <- "Configuración sin confirmar"
    } else if (t$EXPRESION_CRON == "@reboot") {
      motivo <- "Al reiniciar"
    } else if (!z %in% OlsonNames()) {
      motivo <- "Zona desconocida"
    } else if (!t$ALEATORIO %in% c("", "0")) {
      motivo <- "Retraso aleatorio"
    } else {
      if (is.null(zonas[[z]])) {
        local <- as.POSIXlt(tiempos, tz = z)
        zonas[[z]] <- list(local = local, cambio = length(unique(local$gmtoff)) > 1L)
      }
      if (zonas[[z]]$cambio) {
        motivo <- "Cambio de offset en el periodo. Verificar el tratamiento de Cronie."
      } else {
        idx <- tryCatch(.minutos_cron(t$EXPRESION_CRON, zonas[[z]]$local), error = function(e) NULL)
        if (is.null(idx)) motivo <- "No interpretable"
        total <- total + length(idx)
        if (total > limite) stop(reducir, call. = FALSE)
        indices[i] <- list(idx)
      }
    }
    if (nzchar(motivo) && d$TIPO_PROYECCION[i] == "Exacta") d$TIPO_PROYECCION[i] <- "No proyectable"
    d$MOTIVO[i] <- motivo
  }
  filas <- rep(seq_len(nrow(d)), lengths(indices))
  instante <- tiempos[as.integer(unlist(indices, use.names = FALSE))]
  o <- d[filas, c("ID", "USUARIO", "DESCRIPCION", "TIPO_ORIGEN", "EXPRESION_CRON", "FRECUENCIA", "ZONA",
                  "TIPO_PROYECCION", "OBSERVACIONES"), drop = FALSE]
  names(o)[c(1, 4, 7)] <- c("ID_TAREA", "ORIGEN", "ZONA_HORARIA")
  o$ID_OCURRENCIA <- if (length(filas)) paste(o$ID_TAREA, as.numeric(instante), sep = "@") else character()
  o$FECHA_HORA_PREVISTA <- instante
  o$FECHA <- as.Date(instante, tz = zona)
  local <- as.POSIXlt(instante, tz = zona)
  o$HORA <- local$hour
  o$MINUTO <- local$min
  list(ocurrencias = o[order(instante, o$ID_TAREA), ], tareas = d, intervalo = c(inicio, fin),
       diagnosticos = d[d$TIPO_PROYECCION != "Exacta", , drop = FALSE])
}
