# Contrato de interfaz con datos sintéticos. Solo para pruebas desde la raíz del repositorio.
source("tests/ejecuciones.R")
source("APP/misc/modules/inicio/01_modulo.R")
html <- as.character(ejecuciones_ui("ejecuciones"))
stopifnot(all(vapply(c("ejecuciones-tabla", "ejecuciones-evolucion", "ejecuciones-distribucion", "ejecuciones-excel"),
                     function(id) grepl(id, html, fixed = TRUE), logical(1))))
modal <- as.character(.modal_logs(d, which(d$ID_EVENTO == "cursor-10")))
stopifnot(!grepl("<script>alert", modal, fixed = TRUE), grepl("&lt;script&gt;", modal, fixed = TRUE))
stopifnot(length(plotly::plotly_build(.distribucion_logs(d, "prueba"))$x$data) > 0,
          length(plotly::plotly_build(.evolucion_logs(.serie_logs(d, NULL, d$FECHA_HORA)))$x$data) > 0)
local({
  env <- new.env(parent = globalenv())
  sys.source("APP/misc/modules/ejecuciones/02_lectura.R", envir = env)
  sys.source("APP/misc/modules/ejecuciones/04_server.R", envir = env)
  llamadas <- 0L
  prueba$consultado <- Sys.time()
  env$.iniciar_lectura <- function(usuario) {
    llamadas <<- llamadas + 1L
    list(is_alive = function() FALSE, get_result = function() {
      if (llamadas == 1L) prueba else list(error = "Tiempo de espera agotado.")
    })
  }
  abierto_r <- shiny::reactiveVal(FALSE)
  boton <- shiny::reactiveVal(0L)
  shiny::testServer(env$ejecuciones_server, args = list(usuario = "htamara", abierto = abierto_r,
                    actualizar = boton, catalogo = function() catalogo), {
    session$flushReact()
    stopifnot(llamadas == 0L)
    abierto_r(TRUE)
    session$flushReact()
    stopifnot(llamadas == 1L, nrow(seleccion()) == 14L)
    session$setInputs(k2 = 1L)
    stopifnot(nrow(seleccion()) == 3L)
    session$setInputs(USUARIO = "ana")
    abierto_r(FALSE)
    session$flushReact()
    abierto_r(TRUE)
    session$flushReact()
    stopifnot(llamadas == 1L)
    boton(1L)
    session$flushReact()
    stopifnot(llamadas == 2L, grepl("Desactualizado", lectura$estado()), nrow(seleccion()) == 3L)
  })
})
