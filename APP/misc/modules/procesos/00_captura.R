# Un único productor por proceso R. La asociación con el inventario es privada de cada sesión.
.cache_ps <- new.env(parent = emptyenv())
.cache_ps$corte <- shiny::reactiveVal(NULL)
.cache_ps$error <- shiny::reactiveVal(NULL)
.cache_ps$ocupado <- shiny::reactiveVal(FALSE)
.cache_ps$fallos <- 0
.cache_ps$ultima <- .cache_ps$reintento <- 0
.cache_ps$app <- normalizePath(".")

.lanzar_ps <- function(usuario) {
  callr::r_bg(function(usuario, app) {
    tryCatch({
      source(file.path(app, "misc/config/parametros.R"))
      for (f in c("01_cron.R", "04_eventos.R", "07_procesos.R", "08_instancias.R")) {
        source(file.path(app, "misc/datos", f))
      }
      leer_procesos(usuario)
    }, error = function(e) {
      list(error = if (is.null(conditionCall(e))) conditionMessage(e) else "No fue posible leer los procesos.")
    })
  }, args = list(usuario = usuario, app = .cache_ps$app), user_profile = FALSE,
  stdout = NULL, stderr = NULL, supervise = TRUE)
}

.finalizar_ps <- function(r) {
  if (!is.null(r$error)) {
    .cache_ps$fallos <- min(.cache_ps$fallos + 1, 6)
    .cache_ps$reintento <- as.numeric(Sys.time()) + min(120, 5 * 2^.cache_ps$fallos)
    .cache_ps$error(r$error)
  } else {
    .cache_ps$fallos <- .cache_ps$reintento <- 0
    .cache_ps$corte(r)
    .cache_ps$error(NULL)
  }
  .cache_ps$ocupado(FALSE)
}

.solicitar_ps <- function(usuario, intervalo, manual = FALSE) {
  .autorizar(usuario)
  ahora <- as.numeric(Sys.time())
  if (shiny::isolate(.cache_ps$ocupado()) || ahora < .cache_ps$reintento ||
      ahora - .cache_ps$ultima < if (manual) 1 else intervalo) return(invisible(FALSE))
  .cache_ps$ultima <- ahora
  .cache_ps$ocupado(TRUE)
  proceso <- tryCatch(.lanzar_ps(usuario), error = function(e) NULL)
  if (is.null(proceso)) return(.finalizar_ps(list(error = "No se pudo iniciar la captura.")))
  revisar <- function() {
    if (proceso$is_alive()) {
      later::later(revisar, 0.25)
    } else {
      resultado <- tryCatch(proceso$get_result(), error = function(e) list(error = "Captura interrumpida."))
      .finalizar_ps(resultado)
    }
  }
  shiny::withReactiveDomain(NULL, revisar())
  invisible(TRUE)
}
