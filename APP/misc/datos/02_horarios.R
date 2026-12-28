.campo <- function(x, minimo, maximo, nombres = NULL) {
  numero <- function(s) {
    if (!is.null(nombres) && toupper(s) %in% nombres) return(match(toupper(s), nombres) - 1L + minimo)
    if (!grepl("^[0-9]{1,3}$", s)) stop("Valor inválido")
    as.integer(s)
  }
  if (!nzchar(x) || grepl("(^,|,,|,$|[-/]$)", x)) stop("Campo incompleto")
  valores <- lapply(strsplit(x, ",", fixed = TRUE)[[1]], function(parte) {
    if (grepl("[-/]$", parte)) stop("Campo incompleto")
    p <- strsplit(parte, "/", fixed = TRUE)[[1]]
    paso <- if (length(p) == 2L) numero(p[2]) else 1L
    if (length(p) > 2L || paso < 1L || (length(p) == 2L && !grepl("^[0-9]+$", p[2]))) stop("Paso inválido")
    if (p[1] == "*") return(seq(minimo, maximo, by = paso))
    r <- vapply(strsplit(p[1], "-", fixed = TRUE)[[1]], numero, integer(1))
    if (!length(r) || length(r) > 2L || min(r) < minimo || max(r) > maximo || r[1] > tail(r, 1)) stop("Fuera de rango")
    if (length(p) == 2L && length(r) != 2L) stop("Paso sin rango")
    seq(r[1], tail(r, 1), by = paso)
  })
  sort(unique(unlist(valores)))
}

.horario <- function(expr, ahora, zona) {
  if (expr == "@reboot") return(list(texto = "Al iniciar el servidor", fecha = NA_character_))
  if (expr %in% names(.macros)) expr <- .macros[[expr]]
  p <- strsplit(expr, " ", fixed = TRUE)[[1]]
  if (length(p) != 5L) stop("Se esperaban cinco campos")
  minutos <- .campo(p[1], 0L, 59L)
  horas <- .campo(p[2], 0L, 23L)
  dias <- .campo(p[3], 1L, 31L)
  meses <- .campo(p[4], 1L, 12L, toupper(month.abb))
  semana <- .campo(p[5], 0L, 7L, c("SUN", "MON", "TUE", "WED", "THU", "FRI", "SAT")) %% 7L
  texto <- if (p[5] != "*") {
    paste(c("Dom", "Lun", "Mar", "Mié", "Jue", "Vie", "Sáb")[semana + 1L], collapse = ", ")
  } else "Diaria"
  if (p[3] != "*") texto <- paste("Día", p[3], if (p[5] != "*") paste("o", texto) else "")
  if (p[4] != "*") texto <- paste(texto, "· meses", p[4])
  tiempo <- if (length(horas) == 1L && length(minutos) == 1L) {
    sprintf("%02d:%02d", horas, minutos)
  } else if (p[2] == "*" && length(minutos) == 1L) {
    sprintf("cada hora al minuto %02d", minutos)
  } else if (p[2] == "*" && grepl("^\\*(/[0-9]+)?$", p[1])) {
    if (p[1] == "*") "cada minuto" else paste("cada", substring(p[1], 3), "min")
  } else paste("horas", p[2], "· minutos", p[1])
  texto <- paste(texto, tiempo, sep = " · ")
  if (!zona %in% OlsonNames()) return(list(texto = texto, fecha = NA_character_))
  fechas <- as.Date(ahora, tz = zona) + 0:2930
  f <- as.POSIXlt(fechas)
  a <- f$mday %in% dias
  b <- f$wday %in% semana
  coincide <- if (any(startsWith(p[c(3, 5)], "*"))) a & b else a | b
  fechas <- fechas[coincide & (f$mon + 1L) %in% meses]
  if (!length(fechas)) stop("Sin fecha de calendario posible")
  reloj <- sort(as.vector(outer(horas * 60, minutos, "+")))
  for (i in seq_len(min(3L, length(fechas)))) {
    candidatos <- sprintf("%s %02d:%02d", fechas[i], reloj %/% 60, reloj %% 60)
    instantes <- as.POSIXct(candidatos, format = "%Y-%m-%d %H:%M", tz = zona)
    ok <- which(as.numeric(instantes) > as.numeric(ahora) & format(instantes, "%Y-%m-%d %H:%M", tz = zona) == candidatos)
    if (length(ok)) return(list(texto = texto, fecha = format(instantes[ok[1]], "%d/%m/%Y %H:%M:%S", tz = .bogota)))
  }
  list(texto = texto, fecha = NA_character_)
}
