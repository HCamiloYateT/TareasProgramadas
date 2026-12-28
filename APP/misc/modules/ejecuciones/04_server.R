ejecuciones_server <- function(id, usuario, abierto, actualizar, catalogo) {
  shiny::moduleServer(id, function(input, output, session) {
    fuente <- session$ns("tipos")
    lectura <- .corte_logs(usuario, abierto, actualizar, catalogo, input, session)
    corte <- shiny::reactive(shiny::req(lectura$corte()))
    activo <- shiny::reactiveVal(1L)
    periodo <- shiny::reactive(if (length(input$periodo)) input$periodo else .periodos_logs[1])
    limites <- shiny::reactive({
      rango <- .limites_logs(periodo(), input$fechas, corte()$consultado)
      shiny::validate(shiny::need(periodo() != "Personalizado" || length(rango) == 2, "Seleccione un rango válido."))
      rango
    })
    filtros <- shiny::reactive({
      claves <- names(.filtros_logs)
      setNames(lapply(claves, function(k) input[[k]]), claves)
    })
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 250)
    base <- shiny::reactive(.filtrar_logs(corte()$eventos, limites(), filtros(), buscar()))
    seleccion <- shiny::reactive({
      d <- base()
      if (activo() == 1L) return(d)
      d[d$TIPO_EVENTO == .categorias_logs[activo()], , drop = FALSE]
    })
    for (j in seq_along(.kpi_logs)) local({
      i <- j
      shiny::observeEvent(input[[paste0("k", i)]], activo(if (activo() == i) 1L else i), ignoreInit = TRUE)
    })
    shiny::observeEvent(input$limpiar, {
      for (k in names(.filtros_logs)) racafeForms::racafeUpdateSelect(session, k, selected = character())
      racafeForms::racafeUpdateSelect(session, "periodo", selected = .periodos_logs[1])
      shiny::updateTextInput(session, "buscar", value = "")
      shiny::updateDateRangeInput(session, "fechas", start = Sys.Date() - 30, end = Sys.Date())
      activo(1L)
    })
    output$estado <- shiny::renderUI({
      x <- lectura$corte()
      shiny::tags$div(class = if (!is.null(lectura$fallo())) "alert alert-warning",
        if (lectura$ocupado()) shiny::icon("spinner", class = "fa-spin"),
        lectura$estado(), if (!is.null(x)) paste("· Última consulta válida", .fecha_logs(x$consultado), "Bogotá"))
    })
    output$indicadores <- shiny::renderUI(.tarjetas_logs(base(), corte()$eventos, activo(), session$ns))
    grafica <- shiny::reactive({
      d <- seleccion()
      shiny::validate(shiny::need(nrow(d) > 0, "Sin eventos para esta selección."))
      d
    })
    output$evolucion <- plotly::renderPlotly({
      .evolucion_logs(.serie_logs(grafica(), limites(), corte()$eventos$FECHA_HORA))
    })
    output$distribucion <- plotly::renderPlotly(.distribucion_logs(grafica(), fuente))
    clic <- shiny::reactive({
      shiny::req(isTRUE(abierto()), nrow(seleccion()) > 0)
      plotly::event_data("plotly_click", source = fuente, priority = "event")
    })
    shiny::observeEvent(clic(), {
      tipo <- clic()$y
      shiny::req(length(tipo) == 1L, tipo %in% .tipos_logs)
      activo(1L)
      racafeForms::racafeUpdateSelect(session, "TIPO_EVENTO", selected = tipo)
    })
    output$cantidad <- shiny::renderText({
      paste(.kpi_logs[activo()], "·", nrow(seleccion()), "de", nrow(corte()$eventos), "eventos del corte")
    })
    tabla <- shiny::reactive({
      d <- seleccion()
      data.frame(Fecha = d$FECHA_HORA, Usuario = d$USUARIO, Tarea = d$TAREA, PID = d$PID,
                 Evento = d$TIPO_EVENTO, Severidad = d$SEVERIDAD, Detalle = d$ID_EVENTO)
    })
    detalle <- function(valor, indice) {
      evento <- sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", session$ns("detalle"), indice)
      shiny::tags$button(type = "button", class = "btn btn-link btn-sm", onclick = evento,
                         `aria-label` = "Ver mensaje y asociación", "Detalle")
    }
    specs <- list(Detalle = list(cell = detalle), Fecha = list(cell = function(valor) .fecha_logs(valor)))
    racafeModulos::TablaVancouverServer("tabla", tabla, page_size = 15, searchable = FALSE, descargable = FALSE,
      col_labels = list(Fecha = "Fecha y hora"), col_specs = specs, tabla_fn = .tabla_roja)
    shiny::observeEvent(input$detalle, {
      i <- input$detalle
      shiny::req(is.numeric(i), length(i) == 1L, i %in% seq_len(nrow(seleccion())))
      d <- corte()$eventos
      shiny::showModal(.modal_logs(d, match(seleccion()$ID_EVENTO[i], d$ID_EVENTO)))
    })
    output$calidad <- shiny::renderUI({
      racafeForms::racafeNoticeList(c(.calidad_logs(corte()), .nota_logs), variant = "footnote", font_size = 11)
    })
    exportar <- function(file) {
      .autorizar(usuario)
      intervalo <- if (length(limites())) .fecha_logs(limites()) else "Toda la evidencia"
      meta <- c(list(Periodo = periodo(), Limites = intervalo, Indicador = .kpi_logs[activo()],
                     Busqueda = .proteger_logs(buscar())), filtros())
      writexl::write_xlsx(.libro_logs(seleccion(), corte(), meta, lectura$estado()), file)
    }
    output$excel <- shiny::downloadHandler(function() paste0("Ejecuciones_", Sys.Date(), ".xlsx"), exportar)
    exportar
  })
}
