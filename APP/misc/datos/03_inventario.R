.limpiar <- function(x) {
  if (!length(x)) return(character())
  sensible <- "(?i)(password|passwd|clave|contrase|secret|token|credential|api[_-]?key|authorization|://|[=])"
  ifelse(grepl(sensible, x, perl = TRUE), "[protegido]", x)
}

.comando <- function(cmd) {
  patron <- "'[^']*'|\"[^\"]*\"|[0-9]*>>?|[^[:space:]>\"']+"
  tokens <- regmatches(cmd, gregexpr(patron, cmd, perl = TRUE))[[1]]
  tokens <- gsub("^['\"]|['\"]$", "", tokens)
  while (length(tokens) && grepl("^[[:alpha:]_][[:alnum:]_]*=", tokens[1])) tokens <- tokens[-1]
  redir <- grep("^[0-9]*>>?$", tokens)
  logs <- tokens[redir + 1L]
  logs <- logs[!is.na(logs) & !startsWith(logs, "&")]
  if (length(redir)) tokens <- tokens[-unique(c(redir, redir + 1L))]
  exe <- if (length(tokens)) tokens[1] else ""
  resto <- tokens[-1]
  script <- grep("[.](r|sh|py|pl|rb|php|js)$", resto, ignore.case = TRUE, value = TRUE)
  if (length(script)) {
    script <- script[1]
    resto <- resto[-match(script, resto)]
  } else {
    script <- if (grepl("[.](r|sh|py|pl|rb|php|js)$", exe, ignore.case = TRUE)) exe else ""
  }
  list(exe = exe, script = script, args = paste(resto, collapse = " "), log = paste(unique(logs), collapse = " | "))
}

.proteger <- function(d) {
  # Solo se conserva la línea literal de invocaciones simples de scripts sin argumentos.
  seguro <- grepl("^([/[:alnum:]_.-]+/)?(Rscript|python[0-9.]*|bash|sh) +", d$COMANDO) &
    nzchar(d$SCRIPT) & !nzchar(d$ARGUMENTOS) &
    !grepl("[;$|\x60<>]", gsub("2>&1|[12]?>>?", "", d$COMANDO)) &
    !grepl("&", gsub("2>&1", "", d$COMANDO)) & !grepl("=", d$COMANDO)
  seguro <- seguro | grepl("^[/[:alnum:]_.-]+$", d$COMANDO)
  d$COMANDO[!seguro] <- "[comando protegido]"
  d$ARGUMENTOS[nzchar(d$ARGUMENTOS)] <- "[protegidos]"
  campos <- c("COMANDO", "SCRIPT", "LOG", "EJECUTABLE", "DESCRIPCION", "TAGS", "ID_CRONR", "ZONA",
               "EXPRESION_CRON", "USUARIO", "FRECUENCIA", "ARCHIVO_ORIGEN")
  for (campo in campos) {
    d[[campo]] <- .limpiar(d[[campo]])
  }
  d
}

.fila <- function(s, tipo, archivo, linea, usuario, meta, zona, ahora) {
  periodicidad <- tipo == "Periódico"
  habilitada <- !startsWith(s, "#")
  s <- sub("^#+[[:space:]]*", "", s)
  notas <- character()
  fecha <- NA_character_
  if (periodicidad) {
    if (!grepl("^-[rwxStTs.+@-]{9,11}[[:space:]]", s)) return(NULL)
    nombre <- sub("^([^[:space:]]+[[:space:]]+){8}", "", s, perl = TRUE)
    if (!nzchar(nombre) || nombre == s) stop("Listado periódico no reconocido.")
    cmd <- file.path(archivo, nombre)
    expr <- basename(archivo)
    frecuencia <- c("Horaria", "Diaria", "Semanal", "Mensual")[match(archivo, .periodicos)]
    habilitada <- if (grepl("[xs]", substr(s, 2, 10))) NA else FALSE
    valida <- NA
    notas <- "Listado de archivo. Falta confirmar run-parts y cuenta de ejecución."
  } else {
    partes <- strsplit(s, "[[:space:]]+")[[1]]
    anacron <- tipo == "Anacron"
    n <- if (anacron) 3L else if (startsWith(s, "@")) 1L else 5L
    if (!habilitada && !nzchar(meta$id) && (!grepl("^([0-9*]|@)", s) || length(partes) <= n)) return(NULL)
    campos <- n + as.integer(tipo == "Sistema")
    expr <- paste(head(partes, n), collapse = " ")
    if (tipo == "Sistema") {
      usuario <- partes[campos]
      if (is.na(usuario) || !grepl("^[[:alpha:]_][[:alnum:]_.-]*[$]?$", usuario)) {
        usuario <- NA_character_
        notas <- "Usuario de sistema ausente o inválido"
        campos <- n
      }
    }
    cmd <- if (length(partes) > campos) sub(sprintf("^([^[:space:]]+[[:space:]]+){%d}", campos), "", s,
                                            perl = TRUE) else ""
    if (!nzchar(cmd)) notas <- c(notas, "Falta comando")
    if (nzchar(cmd) && !nzchar(.comando(cmd)$exe)) notas <- c(notas, "Sin ejecutable identificable")
    if (anacron) {
      if (!grepl("^(@monthly|[1-9][0-9]*)$", partes[1]) || !isTRUE(grepl("^[0-9]+$", partes[2])) ||
          length(partes) < 4L) notas <- c(notas, "Formato Anacron inválido")
      frecuencia <- if (partes[1] == "@monthly") "Mensual" else paste("Cada", partes[1], "días")
      if (length(partes) >= 3L) meta$desc <- partes[3]
    } else {
      h <- tryCatch(.horario(expr, ahora, zona), error = function(e) NULL)
      if (is.null(h)) notas <- c(notas, "Programación inválida")
      frecuencia <- if (is.null(h)) "Revisar" else h$texto
      if (habilitada && !length(notas) && !is.null(h)) fecha <- h$fecha
    }
    valida <- !length(notas)
    if (anacron) notas <- c(notas, "Próxima fecha dependiente del último ciclo de Anacron")
    if (!zona %in% OlsonNames()) notas <- c(notas, "Zona desconocida")
  }
  info <- if (periodicidad) list(exe = cmd, script = cmd, args = "", log = "") else .comando(cmd)
  desc <- if (nzchar(meta$desc)) meta$desc else basename(if (nzchar(info$script)) info$script else info$exe)
  if (!nzchar(desc)) desc <- "Sin descripción"
  clave <- if (nzchar(meta$id)) meta$id else list(expr, cmd)
  data.frame(ID = digest::digest(list(archivo, clave), algo = "sha256"), ID_CRONR = meta$id,
    USUARIO = usuario, DESCRIPCION = desc, TAGS = meta$tags, TIPO_ORIGEN = tipo, ARCHIVO_ORIGEN = archivo,
    LINEA_ORIGEN = linea, EXPRESION_CRON = expr, FRECUENCIA = frecuencia, COMANDO = cmd, EJECUTABLE = info$exe,
    SCRIPT = info$script, ARGUMENTOS = info$args, LOG = info$log, HABILITADA = habilitada, VALIDA = valida,
    PROXIMA_EJECUCION = fecha, ZONA = zona, OBSERVACIONES = paste(notas, collapse = ". "))
}

procesar_inventario <- function(x, ahora = Sys.time()) {
  cab <- .validar_respuesta(x)
  filas <- list()
  vacio <- list(id = "", desc = "", tags = "")
  for (i in seq_along(cab)) {
    origen <- sub("^=== [A-Z]+: (.*) ===$", "\\1", x[cab[i]])
    tipo <- if (startsWith(x[cab[i]], "=== USER:")) "Usuario" else if (origen %in% .periodicos) "Periódico" else
      if (origen == "/etc/anacrontab") "Anacron" else "Sistema"
    cuenta <- if (tipo == "Usuario") origen else NA_character_
    archivo <- if (tipo == "Usuario") file.path("/var/spool/cron", cuenta) else origen
    zona <- .bogota
    ventana <- aleatorio <- ""
    meta <- vacio
    final <- if (i == length(cab)) length(x) else cab[i + 1L] - 1L
    for (j in seq_len(final - cab[i])) {
      s <- trimws(x[cab[i] + j])
      if (!nzchar(s)) next
      if (s == "## cronR job") {
        meta <- vacio
        next
      }
      if (grepl("^## (id|tags|desc):", s)) {
        meta[[sub("^## ([a-z]+):.*", "\\1", s)]] <- trimws(sub("^[^:]+:", "", s))
        next
      }
      if (grepl("^[[:alpha:]_][[:alnum:]_]*[[:space:]]*=", s)) {
        valor <- trimws(gsub("[\"']", "", sub("^[^=]*=", "", s)))
        if (grepl("^START_HOURS_RANGE[[:space:]]*=", s)) {
          ventana <- if (grepl("^[0-9]{1,2}-[0-9]{1,2}$", valor)) valor else "Desconocida"
        }
        if (grepl("^RANDOM_DELAY[[:space:]]*=", s)) {
          aleatorio <- if (grepl("^[0-9]+$", valor)) valor else "Desconocido"
        }
        if (grepl("^CRON_TZ[[:space:]]*=", s)) zona <- gsub("[\"']", "", trimws(sub("^[^=]*=", "", s)))
        next
      }
      if (startsWith(s, "##   ") && nzchar(meta$id)) {
        meta$desc <- trimws(paste(meta$desc, trimws(sub("^##", "", s))))
        next
      }
      if (startsWith(s, "#") && !grepl("^#+[[:space:]]*([0-9*]|@)", s)) next
      fila <- .fila(s, tipo, archivo, j, cuenta, meta, zona, ahora)
      if (!is.null(fila)) {
        fila$VENTANA <- ventana
        fila$ALEATORIO <- aleatorio
        fila$DISPARADOR <- if (grepl("run-parts|anacron", fila$COMANDO)) {
          enlace <- .periodicos[vapply(.periodicos, function(r) grepl(r, fila$COMANDO, fixed = TRUE), logical(1))]
          if (length(enlace)) paste(enlace, collapse = ", ") else "Anacron o run-parts"
        } else ""
        filas[[length(filas) + 1L]] <- fila
        meta <- vacio
      }
    }
  }
  if (!length(filas)) return(.fila("@reboot true", "Usuario", "", 0L, "", vacio, .bogota, ahora)[0, ])
  d <- do.call(rbind, filas)
  d$ID <- make.unique(d$ID)
  compartido <- nzchar(d$LOG) & (duplicated(d$LOG) | duplicated(d$LOG, fromLast = TRUE))
  d$OBSERVACIONES[compartido] <- trimws(paste(d$OBSERVACIONES[compartido], "Log compartido"))
  d
}
