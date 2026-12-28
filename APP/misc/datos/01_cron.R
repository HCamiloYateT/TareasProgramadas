.autorizar <- function(usuario, cuenta = Sys.info()[["effective_user"]]) {
  if (!cuenta %in% .autorizados || length(usuario) != 1L || !tolower(usuario) %in% .autorizados) {
    stop("Acceso restringido. Verifique la identidad de sesión y la cuenta Linux.", call. = FALSE)
  }
}

.verificar_rutas <- function(lector = .inventory) {
  rutas <- c("/", "/usr", "/usr/bin", "/usr/local", "/usr/local/sbin", dirname(.inventory),
             "/usr/bin/sudo", lector)
  info <- file.info(rutas)
  if (anyNA(info$mode) || any(info$uid != 0 | info$gid != 0) || any(nzchar(Sys.readlink(rutas))) ||
      any(bitwAnd(info$mode, 18L) != 0L) || any(file.access(rutas, 1) != 0) ||
      !all(info$isdir[1:6]) || any(info$isdir[7:8])) {
    stop("Revise propietario root:root, permisos y rutas de sudo y del lector en OEAPP.", call. = FALSE)
  }
}

.validar_respuesta <- function(x) {
  cab <- grep("^=== ", x)
  patron <- paste0("^=== (USER: [a-zA-Z0-9_.-]+|SYSTEM: /etc/(anacrontab|crontab|cron[.]d/[^/]+)|",
                   "DIRECTORY: /etc/cron[.](hourly|daily|weekly|monthly)) ===$")
  directorios <- paste("=== DIRECTORY:", .periodicos, "===")
  if (!length(cab) || !all(grepl(patron, x[cab])) || anyDuplicated(x[cab]) ||
      any(nzchar(trimws(x[seq_len(cab[1] - 1L)]))) || !identical(tail(x[cab], 4L), directorios) ||
      !any(startsWith(x[cab], "=== SYSTEM:"))) stop("Inventario incompleto o formato inesperado.", call. = FALSE)
  fin <- c(cab[-1] - 1L, length(x))
  for (i in tail(seq_along(cab), 4L)) {
    bloque <- x[seq.int(cab[i], fin[i])]
    if (!any(grepl("^d[^ ]+ +[0-9]+ .* [.]$", bloque)) || !any(grepl("^d[^ ]+ +[0-9]+ .* [.][.]$", bloque))) {
      stop("Listado periódico incompleto.", call. = FALSE)
    }
  }
  cab
}

leer_inventario <- function(usuario) {
  publicar <- if ("shiny" %in% loadedNamespaces()) shiny::getDefaultReactiveDomain()$userData$publicar_cron
  listo <- FALSE
  on.exit(if (!listo && is.function(publicar)) publicar(NULL), add = TRUE)
  .autorizar(usuario)
  sesion <- if ("shiny" %in% loadedNamespaces()) shiny::getDefaultReactiveDomain()
  catalogo <- if (!is.null(sesion)) sesion$userData$catalogo_cron
  if (is.function(catalogo)) catalogo(NULL)
  .verificar_rutas()
  err <- tempfile()
  on.exit(unlink(err), add = TRUE)
  x <- tryCatch(suppressWarnings(system2("/usr/bin/sudo", c("-n", .inventory), stdout = TRUE,
                                        stderr = err, timeout = 20L)),
                error = function(e) stop("No fue posible iniciar inventory.", call. = FALSE))
  estado <- attr(x, "status")
  if (identical(estado, 124L)) stop("inventory superó los 20 segundos.", call. = FALSE)
  if (!is.null(estado) || isTRUE(file.size(err) > 0)) {
    stop("Lectura rechazada o incompleta. Verifique sudo -n y permisos de inventory.", call. = FALSE)
  }
  d <- procesar_inventario(x)
  if (is.function(catalogo)) catalogo(.catalogo_logs(d))
  seguro <- .proteger(d)
  attr(seguro,"revision") <- digest::digest(x,algo="sha256")
  attr(seguro,"huellas") <- .huella_cmd(d$COMANDO)
  attr(seguro,"riesgo") <- grepl("\\b(chmod|chown)\\s+(-R\\b|777\\b|a\\+rwx)",d$COMANDO,perl=TRUE)
  if (is.function(publicar)) publicar(seguro)
  listo <- TRUE
  salida <- seguro[setdiff(names(seguro), c("VENTANA", "ALEATORIO", "DISPARADOR"))]
  for (k in c("revision","huellas","riesgo")) attr(salida,k) <- attr(seguro,k)
  salida
}
