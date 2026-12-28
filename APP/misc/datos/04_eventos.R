# Eventos de journal. El texto dentro de CMD no participa en las reglas de diagnóstico.
.tipos_logs <- c("Finalización registrada", "Invocación", "Fallo de autorización", "Error de sesión",
                 "Contraseña vencida", "Error PAM", "Error de configuración", "Recarga", "Otro evento")
.cuenta_logs <- "(?:\\(([[:alnum:]_.-]+)\\)[[:space:]]+)?"
.patron_cmd <- paste0("(?i)^", .cuenta_logs, "(CMDEND|CMD)\\s*\\((.*)\\)\\s*$")

.mensaje_base <- function(x) {
  sub("(?i)^crond?(\\[[0-9]+\\])?:[[:space:]]*", "", trimws(x), perl = TRUE)
}

clasificar_eventos <- function(mensaje) {
  s <- .mensaje_base(mensaje)
  reglas <- c(paste0("^", .cuenta_logs, "CMDEND(?:\\s|\\(|$)"), paste0("^", .cuenta_logs, "CMD\\s*\\("),
              "FAILED\\s+to\\s+authorize", "Maximum\\s+number\\s+of\\s+sessions",
              "expired\\s+password|password\\s+(has\\s+)?expired", "PAM\\s+ERROR",
              "BAD FILE MODE|bad username|syntax error|error de sintaxis|bad (minute|hour|month|day)|ERROR.*syntax",
              "\\bRELOAD\\b")
  resultado <- rep(.tipos_logs[9], length(s))
  for (i in rev(seq_along(reglas))) {
    resultado[grepl(reglas[i], s, ignore.case = TRUE, perl = TRUE)] <- .tipos_logs[i]
  }
  resultado
}

.huella_cmd <- function(x) {
  vapply(trimws(x), function(s) {
    if (is.na(s) || !nzchar(s)) return(NA_character_)
    digest::digest(enc2utf8(s), algo = "sha256", serialize = FALSE)
  }, character(1), USE.NAMES = FALSE)
}

.catalogo_logs <- function(d) {
  data.frame(ID = d$ID, USUARIO = d$USUARIO, DESCRIPCION = .limpiar(d$DESCRIPCION), HUELLA = .huella_cmd(d$COMANDO))
}

.asociar_logs <- function(d, catalogo) {
  d$ID_TAREA <- d$DESCRIPCION <- rep(NA_character_, nrow(d))
  d$ESTADO_ASOCIACION <- rep("Sin asociación", nrow(d))
  if (NROW(catalogo) && nrow(d)) {
    llave <- function(u, h) paste(u, h, sep = ":")
    claves <- llave(catalogo$USUARIO, catalogo$HUELLA)
    indices <- match(llave(d$USUARIO, d$HUELLA), claves)
    indices[is.na(d$USUARIO) | is.na(d$HUELLA)] <- NA_integer_
    ambiguas <- duplicated(claves) | duplicated(claves, fromLast = TRUE)
    amb <- !is.na(indices) & ambiguas[indices]
    d$ESTADO_ASOCIACION[amb] <- "Ambigua"
    indices[amb] <- NA_integer_
    d$ESTADO_ASOCIACION[!is.na(indices)] <- "Exacta"
    d$ID_TAREA <- catalogo$ID[indices]
    d$DESCRIPCION <- catalogo$DESCRIPCION[indices]
  }
  d$HUELLA <- NULL
  d
}

.grupos_logs <- function(d) {
  id <- rep(NA_character_, nrow(d))
  campos <- d[c("HOST", "BOOT_ID", "PID", "AUDIT_SESSION", "USUARIO")]
  ok <- complete.cases(campos) & !d$AUDIT_SESSION %in% c("4294967295", "-1") &
    !Reduce(`|`, lapply(campos, function(x) x == "[contenido protegido]"))
  if (!any(ok)) return(id)
  k <- do.call(paste, c(campos, sep = "\r"))
  i <- which(ok)
  i <- i[order(k[i], d$FECHA_HORA[i], d$ID_EVENTO[i])]
  # Separar reutilización del PID, incluso dentro de la misma sesión.
  corte <- c(TRUE, k[i[-1]] != k[i[-length(i)]] | diff(as.numeric(d$FECHA_HORA[i])) > 5)
  grupo <- cumsum(corte)
  asociado <- duplicated(grupo) | duplicated(grupo, fromLast = TRUE)
  id[i[asociado]] <- paste0("G", grupo[asociado])
  id
}

.proteger_logs <- function(x) {
  patron <- paste0("(?i)pass(word|wd)?[ :=]|contrase|clave|secret|token|api[-_]?key|authorization|",
                   "bearer |://|cookie|credential|private.key|[a-z0-9_]+=|--?p\\s|[a-z0-9+/]{48,}")
  x[grepl(patron, x, perl = TRUE)] <- "[contenido protegido]"
  x
}

.interpretar_logs <- function(d) {
  s <- .mensaje_base(d$MENSAJE)
  d$TIPO_EVENTO <- clasificar_eventos(s)
  identidad <- s
  es_cmd <- d$TIPO_EVENTO %in% .tipos_logs[1:2]
  identidad[es_cmd] <- sub("(?i)CMD(END)?[[:space:]]*[(].*$", "", s[es_cmd], perl = TRUE)
  usuario <- rep(NA_character_, nrow(d))
  for (patron in c("^\\(([a-z0-9_.-]+)\\)\\s+", "failed to authorize (?:user )?([a-z0-9_.-]+)(?:\\s|$|:)",
                   "\\buser[ =]+([a-z0-9_.-]+)(?:\\s|$|:|\\()")) {
    m <- regmatches(identidad, regexec(patron, identidad, ignore.case = TRUE, perl = TRUE))
    falta <- is.na(usuario) & lengths(m) == 2L
    usuario[falta] <- vapply(m[falta], `[[`, character(1), 2L)
  }
  usuario[tolower(usuario) %in% c("with", "user", "unknown", "cron", "crond")] <- NA_character_
  d$USUARIO <- usuario
  m <- regmatches(s, regexec(.patron_cmd, s, perl = TRUE))
  cmd <- rep(NA_character_, nrow(d))
  hay <- lengths(m) == 4L
  cmd[hay] <- vapply(m[hay], `[[`, character(1), 4L)
  d$HUELLA <- .huella_cmd(cmd)
  # No persistir argumentos arbitrarios, variables ni fragmentos de shell.
  ruta <- "([/a-zA-Z0-9_.-]+|'[/ a-zA-Z0-9_.-]+'|\"[/ a-zA-Z0-9_.-]+\")"
  simple <- paste0("^", ruta, "(?: +", ruta, ")?(?: +[12]?>>? *", ruta, ")?(?: +2>&1)?$")
  sin_args <- grepl("^[/a-zA-Z0-9_.-]+$", cmd)
  script <- grepl("(?i)[.](r|py|sh)['\"]?( |$)", cmd, perl = TRUE)
  protegido <- d$TIPO_EVENTO %in% .tipos_logs[1:2] &
    (!hay | (!sin_args & !script) | !grepl(simple, cmd, perl = TRUE))
  cmd[protegido] <- "[comando protegido]"
  d$MENSAJE[protegido] <- paste(d$TIPO_EVENTO[protegido], "[comando protegido]")
  d$COMANDO <- .proteger_logs(cmd)
  d$MENSAJE <- .proteger_logs(d$MENSAJE)
  for (campo in c("HOST", "SERVICIO", "USUARIO", "UID_AUDIT", "AUDIT_SESSION", "BOOT_ID", "PID")) {
    d[[campo]] <- .proteger_logs(d[[campo]])
  }
  d$SEVERIDAD <- c("Emergencia", "Alerta", "Crítica", "Error", "Advertencia", "Aviso", "Información",
                   "Depuración")[match(d$PRIORIDAD_SYSLOG, as.character(0:7))]
  d$SEVERIDAD[is.na(d$SEVERIDAD)] <- "Sin prioridad"
  d$ID_GRUPO <- .grupos_logs(d)
  d
}
