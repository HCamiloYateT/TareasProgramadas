.origen_cron <- "Cron confirmado"
.origen_otro <- "Otro proceso"
.indeterminado <- "Indeterminado"

.arbol_ps <- function(p, principal) {
  p$ORIGEN <- .indeterminado
  p$PID_RAIZ_CRON <- NA_real_
  p$ID_INSTANCIA <- NA_character_
  p$EVIDENCIA <- "Sin ascendencia verificable"
  p$ROL <- ifelse(p$COMM %in% c("sh", "bash", "dash", "ksh", "zsh"), "Shell",
                  ifelse(tolower(p$COMM) == "crond", "Auxiliar", "Trabajo"))
  padre <- match(p$PPID, p$PID)
  p$ROL[p$PID %in% principal] <- "Daemon"
  origen <- p$ORIGEN
  raices <- rep(NA_integer_, nrow(p))
  for (i in seq_len(nrow(p))) {
    j <- i
    vistos <- integer()
    while (!is.na(j) && !j %in% vistos) {
      if (p$PID[j] %in% principal || p$PPID[j] == 0 || p$PID[j] == 1L) {
        origen[i] <- .origen_otro
        break
      }
      if (is.na(padre[j]) || p$INICIO[padre[j]] > p$INICIO[j]) break
      if (p$PPID[j] %in% principal) {
        origen[i] <- .origen_cron
        raices[i] <- j
        break
      }
      vistos <- c(vistos, j)
      j <- padre[j]
    }
  }
  p$ORIGEN <- origen
  p$PID_RAIZ_CRON <- p$PID[raices]
  p$ID_INSTANCIA <- p$CLAVE[raices]
  p$SEG_INSTANCIA <- p$DURACION_SEG[raices]
  p$EVIDENCIA[origen == .origen_otro] <- "Fuera del árbol observado de Cron"
  p$EVIDENCIA[origen == .origen_cron] <- paste("Ascendencia hasta crond", principal)
  p
}

.umbral_ps <- function(id, config = getOption("racafe.ps.umbrales", list())) {
  defecto <- c(duracion = 3600, cpu = 80)
  for (k in names(defecto)) {
    if (!is.null(config[[k]])) defecto[k] <- config[[k]]
    if (!is.na(id) && !is.null(config$tareas[[id]][[k]])) defecto[k] <- config$tareas[[id]][[k]]
  }
  defecto
}

.asociar_ps <- function(r, inventario, logs) {
  p <- r$procesos
  p$ID_TAREA <- p$CANDIDATOS <- p$CONFIGURADO <- NA_character_
  p$TAREA <- "Tarea no identificada"
  p$CONFIANZA_ASOCIACION <- "Sin asociación"
  p$EXCEDIDA <- FALSE
  if (NROW(logs)) logs <- logs[logs$TIPO_EVENTO == "Invocación" & logs$HOST %in% r$servidor, , drop = FALSE]
  for (clave in unique(na.omit(p$ID_INSTANCIA))) {
    ii <- which(p$ID_INSTANCIA == clave)
    id <- NA_character_
    if (NROW(logs) && NROW(inventario)) {
      # Exigir que el PID del CMD esté presente en la rama y que su instante sea compatible.
      j <- match(logs$PID, as.character(p$PID[ii]))
      delta <- as.numeric(logs$FECHA_HORA) - as.numeric(p$INICIO[ii[j]])
      candidatos <- which(!is.na(j) & abs(delta) <= 5 & logs$USUARIO %in% p$USUARIO[ii] &
                            logs$FECHA_HORA <= r$fecha + 1)
      if (length(candidatos)) {
        p$CANDIDATOS[ii] <- paste(unique(logs$TAREA[candidatos]), collapse = " · ")
        p$CONFIANZA_ASOCIACION[ii] <- "Candidatos sin confirmar"
        if (length(candidatos) == 1L && isTRUE(logs$ESTADO_ASOCIACION[candidatos] == "Exacta")) {
          k <- match(logs$ID_TAREA[candidatos], inventario$ID)
          if (!is.na(k) && isTRUE(inventario$USUARIO[k] == logs$USUARIO[candidatos])) {
            id <- inventario$ID[k]
            p$ID_TAREA[ii] <- id
            p$TAREA[ii] <- inventario$DESCRIPCION[k]
            p$CONFIGURADO[ii] <- inventario$COMANDO[k]
            p$CONFIANZA_ASOCIACION[ii] <- "Alta"
            p$EVIDENCIA[ii] <- paste(p$EVIDENCIA[ii], "· CMD exacto, host, usuario, inicio y PID", logs$PID[candidatos])
            p$CANDIDATOS[ii] <- NA_character_
          }
        }
      }
    }
    limite <- .umbral_ps(id)["duracion"]
    p$EXCEDIDA[ii] <- !is.na(limite) && p$SEG_INSTANCIA[ii[1]] > limite
  }
  pares <- unique(p[!is.na(p$ID_TAREA), c("ID_INSTANCIA", "ID_TAREA")])
  p$SOLAPADA <- p$ID_TAREA %in% pares$ID_TAREA[duplicated(pares$ID_TAREA)]
  ids <- unique(p$ID_TAREA)
  cpu <- vapply(ids, function(k) .umbral_ps(k)["cpu"], numeric(1))[match(p$ID_TAREA, ids)]
  p$CPU_ALTA <- !is.na(cpu) & p$CPU_PCT_PS >= cpu
  p$ZOMBI <- p$ESTADO == "Z"
  p$ALERTAS <- trimws(paste(ifelse(p$EXCEDIDA, "Duración", ""), ifelse(p$SOLAPADA, "Solapamiento", ""),
                           ifelse(p$CPU_ALTA, "CPU", ""), ifelse(p$ZOMBI, "Zombi", "")))
  p$ALERTAS[!nzchar(p$ALERTAS)] <- "Sin alertas"
  p$RSS_MIB <- p$RSS_KIB / 1024
  p
}

.instancias_ps <- function(p) {
  unique(p[!is.na(p$ID_INSTANCIA), c("ID_INSTANCIA", "PID_RAIZ_CRON", "ID_TAREA", "TAREA", "SEG_INSTANCIA",
                                     "CONFIANZA_ASOCIACION", "EXCEDIDA", "SOLAPADA")])
}

.kpis_ps <- function(p) {
  ramas <- .instancias_ps(p)
  c(nrow(ramas), sum(p$ORIGEN == .origen_cron), length(unique(p$USUARIO)), sum(ramas$EXCEDIDA),
    length(unique(ramas$ID_TAREA[ramas$SOLAPADA])), sum(p$ZOMBI))
}
