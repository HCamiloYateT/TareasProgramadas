inicio_ui <- function(id, ns = shiny::NS(id)) {
  shiny::tagList(
    shiny::h1("Inventario de tareas"), shiny::uiOutput(ns("estado")),
    racafeForms::racafePanel("Filtros",
      shiny::fluidRow(lapply(names(.filtros), function(k) {
        shiny::column(2, racafeForms::racafeInputSelect(k, .filtros[[k]], character(), multiple = TRUE,
                                                        placeholder = "Todos", uppercase = FALSE, ns = ns))
      })),
      shiny::fluidRow(
        shiny::column(9, racafeForms::racafeInputText("buscar", "Búsqueda general", ns = ns,
                                                       placeholder = "Usuario, tarea, horario, script o archivo…")),
        shiny::column(3, racafeForms::racafeButton("limpiar", "Limpiar filtros", icon = "rotate-left", ns = ns)))),
    shiny::uiOutput(ns("indicadores")),
    racafeForms::racafePanel("Programaciones", shiny::textOutput(ns("cantidad")),
      racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE,
        footer = paste("Hora de Bogotá. Las fechas son estimaciones. La programación no acredita una ejecución.",
                       "Los listados periódicos no confirman el horario exacto. Excel incluye la selección visible."))))
}

.tabla_roja <- function(datos, ...) {
  tabla <- racafeShiny::racafeTableVancouver(datos, header_color = "#DA291C", decimals = NULL, ...)
  gt::tab_style(tabla, style = list(gt::cell_fill(color = "#B22222"), gt::cell_text(color = "white")),
                locations = gt::cells_column_labels())
}

inicio_server <- function(id, usuario, actualizar) {
  shiny::moduleServer(id, function(input, output, session) {
    datos <- shiny::reactiveVal()
    estado <- shiny::reactiveVal("Consultando inventario…")
    activo <- shiny::reactiveVal(1L)
    shiny::observeEvent(actualizar(), {
      datos(NULL)
      activo(1L)
      shiny::removeModal()
      tryCatch({
        d <- .preparar(leer_inventario(usuario))
        for (k in names(.filtros)) {
          opciones <- sort(unique(d[[k]]))
          racafeForms::racafeUpdateSelect(session, k, choices = opciones, selected = intersect(input[[k]], opciones))
        }
        datos(d)
        estado(paste(Sys.info()[["nodename"]], "·", format(Sys.time(), "%d/%m/%Y %H:%M:%S", tz = .bogota),
                     "· Bogotá · Solo lectura"))
        if (isTRUE(actualizar() > 0)) racafeForms::racafeNotify(session, tit_app, "Inventario actualizado.")
      }, error = function(e) {
        mensaje <- if (is.null(conditionCall(e))) conditionMessage(e) else "Revise el formato y los permisos de inventory."
        estado(mensaje)
        racafeForms::racafeNotify(session, tit_app, mensaje, type = "error")
      })
    }, ignoreNULL = FALSE)
    output$estado <- shiny::renderUI(shiny::p(class = if (is.null(datos())) "alert alert-danger", estado()))
    shiny::observeEvent(input$limpiar, {
      for (k in names(.filtros)) racafeForms::racafeUpdateSelect(session, k, selected = character())
      shiny::updateTextInput(session, "buscar", value = "")
      activo(1L)
    })
    base <- shiny::reactive({
      valores <- lapply(names(.filtros), function(k) input[[k]])
      .filtrar(shiny::req(datos()), setNames(valores, names(.filtros)), input$buscar)
    })
    for (j in seq_along(.kpi)) local({
      i <- j
      shiny::observeEvent(input[[paste0("k", i)]], activo(if (activo() == i) 1L else i), ignoreInit = TRUE)
    })
    output$indicadores <- shiny::renderUI({
      d <- base()
      conteos <- vapply(.grupos(d), sum, numeric(1))
      conteos[2] <- length(unique(d$USUARIO[.grupos(d)[[2]]]))
      colores <- racafeGraph::ColoresGreenBlue(conteos)
      tarjetas <- lapply(seq_along(.kpi), function(i) {
        valor <- shiny::tags$span(style = paste0("color:", colores[i]), conteos[i])
        tarjeta <- racafeForms::racafeMetric(valor, .kpi[i], padding = "compact",
                                              variant = if (activo() == i) "highlighted" else "default")
        shiny::actionLink(session$ns(paste0("k", i)), tarjeta, title = paste("Filtrar por", .kpi[i]))
      })
      do.call(racafeForms::racafeMetricGrid, c(tarjetas, list(columns = 4L)))
    })
    seleccion <- shiny::reactive({
      d <- base()
      d[.grupos(d)[[activo()]], , drop = FALSE]
    })
    output$cantidad <- shiny::renderText(paste(.kpi[activo()], "·", nrow(seleccion()), "registros"))
    visible <- shiny::reactive({
      d <- seleccion()
      data.frame(Usuario = d$USUARIO, Tarea = d$DESCRIPCION, Frecuencia = d$FRECUENCIA, Cron = d$EXPRESION_CRON,
                 Proxima = d$PROXIMA_EJECUCION, Script = d$SCRIPT, Estado = d$ESTADO, Acciones = d$ID)
    })
    detalle <- function(valor) {
      evento <- sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", session$ns("detalle"), valor)
      shiny::tags$button(type = "button", class = "btn btn-link btn-sm", onclick = evento, title = "Ver tarea", "Detalle")
    }
    racafeModulos::TablaVancouverServer("tabla", visible, page_size = 15, searchable = FALSE, descargable = FALSE,
      col_labels = list(Proxima = "Próxima ejecución"), col_specs = list(Acciones = list(cell = detalle)),
      tabla_fn = .tabla_roja)
    shiny::observeEvent(input$detalle, {
      d <- seleccion()
      i <- match(input$detalle, d$ID)
      shiny::req(length(i) == 1L, !is.na(i))
      campos <- lapply(names(d), function(k) {
        valor <- d[[k]][i]
        if (is.logical(valor) && !is.na(valor)) valor <- if (valor) "Sí" else "No"
        racafeForms::racafeInfoItem(gsub("_", " ", k), shiny::tags$span(class = "text-break",
                                    if (is.na(valor) || !nzchar(valor)) "—" else as.character(valor)))
      })
      shiny::showModal(shiny::modalDialog(title = "Detalle de programación", size = "l", easyClose = TRUE,
        do.call(racafeForms::racafeInfoGrid, campos), footer = shiny::modalButton("Cerrar")))
    })
    seleccion
  })
}
