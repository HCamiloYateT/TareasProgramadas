# La lectura bloqueante se aísla del proceso de Shiny. Solo vuelve texto protegido.
.iniciar_lectura <- function(usuario) {
  .autorizar(usuario)
  callr::r_bg(function(usuario, app) {
    tryCatch({
      source(file.path(app, "misc/config/parametros.R"))
      for (f in c("01_cron.R", "04_eventos.R", "05_journal.R")) source(file.path(app, "misc/datos", f))
      leer_logs_cron(usuario)
    }, error = function(e) {
      list(error = if (is.null(conditionCall(e))) conditionMessage(e) else "No se pudo procesar el journal.")
    })
  }, args = list(usuario = usuario, app = normalizePath(".")), user_profile = FALSE,
     stdout = NULL, stderr = NULL, supervise = TRUE)
}

.vigente_logs <- function(corte, ahora = Sys.time(), ttl = getOption("racafe.cron.ttl", 60)) {
  !is.null(corte) && isTRUE(as.numeric(difftime(ahora, corte$consultado, units = "secs")) < ttl)
}

.corte_logs <- function(usuario, abierto, actualizar, catalogo, input, session) {
  corte <- shiny::reactiveVal()
  fallo <- shiny::reactiveVal(NULL)
  ocupado <- shiny::reactiveVal(FALSE)
  proceso <- NULL
  terminar <- function(r) {
    ocupado(FALSE)
    proceso <<- NULL
    if (!is.null(r$error)) {
      fallo(r$error)
      racafeForms::racafeNotify(session, "Ejecuciones", r$error, type = "error")
      return(invisible(NULL))
    }
    cat_actual <- catalogo()
    r$catalogo <- !is.null(cat_actual)
    r$eventos <- .etiquetas_logs(.asociar_logs(r$eventos, cat_actual))
    fallo(NULL)
    corte(r)
    if (is.function(session$userData$eventos_cron)) session$userData$eventos_cron(r$eventos)
    for (k in names(.filtros_logs)) {
      opciones <- sort(unique(r$eventos[[k]]))
      racafeForms::racafeUpdateSelect(session, k, choices = opciones, selected = intersect(input[[k]], opciones))
    }
    parcial <- r$advertencia || r$rechazadas > 0L || r$sin_texto > 0L
    racafeForms::racafeNotify(session, "Ejecuciones", if (parcial) "Revise la cobertura del journal." else
      "Consulta completada.", type = if (parcial) "warning" else "success")
  }
  iniciar <- function(manual) {
    if (ocupado() || (!manual && is.null(fallo()) && .vigente_logs(corte()))) return()
    ocupado(TRUE)
    tryCatch({
      proceso <<- .iniciar_lectura(usuario)
    }, error = function(e) {
      terminar(list(error = if (is.null(conditionCall(e))) conditionMessage(e) else "No se pudo iniciar la consulta."))
    })
  }
  shiny::observeEvent(abierto(), if (isTRUE(abierto())) iniciar(FALSE))
  shiny::observeEvent(actualizar(), if (isTRUE(abierto())) iniciar(TRUE), ignoreInit = TRUE)
  shiny::observeEvent(input$consultar, iniciar(TRUE))
  shiny::observe({
    shiny::req(ocupado())
    if (proceso$is_alive()) {
      shiny::invalidateLater(250, session)
    } else {
      r <- tryCatch(proceso$get_result(), error = function(e) list(error = "Lectura interrumpida."))
      shiny::isolate(terminar(r))
    }
  })
  session$onSessionEnded(function() {
    if (!is.null(proceso) && proceso$is_alive()) proceso$kill()
  })
  estado <- shiny::reactive({
    c <- corte()
    if (ocupado()) return(if (is.null(c)) "Consultando journal…" else "Actualizando · Se muestra el corte anterior")
    if (!is.null(fallo())) return(paste(if (is.null(c)) "No disponible" else "Desactualizado", fallo(), sep = " · "))
    if (is.null(c)) return("Sin consulta")
    if (!nrow(c$eventos)) return("Consulta válida sin eventos")
    if (c$advertencia || c$rechazadas || c$sin_texto) "Cobertura parcial" else "Consulta válida"
  })
  list(corte = corte, estado = estado, ocupado = ocupado, fallo = fallo)
}
