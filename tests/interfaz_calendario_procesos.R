source("tests/calendario.R")
source("tests/procesos.R")
source("APP/misc/compartido/01_paneles.R")
source("APP/misc/modules/inicio/00_datos.R")
source("APP/misc/modules/inicio/01_modulo.R")
source("APP/misc/modules/ejecuciones/00_calculos.R")
source("APP/misc/modules/ejecuciones/01_graficas.R")
source("APP/misc/modules/calendario/01_modulo.R")
for (archivo in list.files("APP/misc/modules/procesos", full.names = TRUE)) source(archivo)

local({
  llamadas <- 0L
  refrescar <- function() llamadas <<- llamadas + 1L
  inventario <- shiny::reactiveVal(list(datos = .reglas(c("@hourly", "@reboot")), fecha = dia, fallo = FALSE))
  shiny::testServer(calendario_server, args = list(usuario = "ana", corte = inventario, actualizar = refrescar), {
    session$setInputs(vista = "Semana", fecha = as.Date("2024-01-01"))
    stopifnot(nrow(detalle()) == 168L)
    session$setInputs(celda = "2024-01-01 12")
    stopifnot(nrow(detalle()) == 1L)
    session$setInputs(vista = "Mes", fecha = as.Date("2024-02-08"))
    stopifnot(nrow(detalle()) == 29 * 24L)
    session$setInputs(vista = "Día")
    stopifnot(nrow(detalle()) == 24L, llamadas == 0L)
    session$setInputs(actualizar = 1L)
    stopifnot(llamadas == 1L)
  })
})
local({
  env <- new.env(parent = globalenv())
  sys.source("APP/misc/modules/procesos/00_captura.R", envir = env)
  sys.source("APP/misc/modules/procesos/02_servidor.R", envir = env)
  env$.autorizar <- function(usuario) stopifnot(usuario == "ana")
  n <- 0L
  env$.lanzar_ps <- function(usuario) {
    n <<- n + 1L
    list(is_alive = function() FALSE, get_result = function() snap)
  }
  env$.solicitar_ps("ana", 10)
  env$.solicitar_ps("ana", 10)
  stopifnot(n == 1L)
  env$.cache_ps$ocupado(TRUE)
  env$.cache_ps$ultima <- 0
  env$.solicitar_ps("ana", 10, TRUE)
  stopifnot(n == 1L)
  env$.cache_ps$ocupado(FALSE)
  abierto_r <- shiny::reactiveVal(TRUE)
  shiny::testServer(env$procesos_server, args = list(usuario = "ana", abierto = abierto_r,
    actualizar = shiny::reactiveVal(0L), inventario = function() list(datos = inv_ps), eventos = function() cmd_ps), {
    session$setInputs(auto = FALSE, ORIGEN = .origen_cron)
    stopifnot(nrow(seleccion()) == 5L)
    session$setInputs(k6 = 1L)
    stopifnot(nrow(seleccion()) == 1L)
    session$setInputs(limpiar = 1L)
    stopifnot(nrow(seleccion()) == 5L)
    session$setInputs(buscar = "trabajador")
    stopifnot(nrow(seleccion()) == 1L)
    session$setInputs(detalle = seleccion()$CLAVE[1])
    env$.cache_ps$corte(otro)
    session$flushReact()
    session$setInputs(detalle = otro$procesos$CLAVE[6])
    env$.cache_ps$corte(snap)
    session$flushReact()
    stopifnot(grepl("Ya no se observa", output$presencia))
    env$.finalizar_ps(list(error = "Timeout"))
    session$flushReact()
    stopifnot(grepl("Desactualizado", salida()), nrow(corte()$procesos) == 9L, n == 1L)
  })
})
