calendario_ui <- function(id, ns = shiny::NS(id)) {
  shiny::tagList(shiny::h3("Calendario de programaciones"), shiny::textOutput(ns("estado")),
    racafeForms::racafePanel("Filtros", .selectores(ns, .campos_cal),
      shiny::fluidRow(
        shiny::column(3, racafeForms::racafeInputSelect("vista", "Vista", c("Semana", "Mes", "Día"), empty = FALSE,
                                                        uppercase = FALSE, ns = ns)),
        shiny::column(3, racafeForms::racafeInputDate("fecha", "Fecha", ns = ns)),
        shiny::column(4, racafeForms::racafeInputText("buscar", "Buscar tarea, script o comando", ns = ns)),
        shiny::column(2, racafeForms::racafeButton("limpiar", "Limpiar", ns = ns)))),
    shiny::uiOutput(ns("kpis")),
    racafeForms::racafePanel("Periodo visible",
      racafeForms::racafeButton("anterior", "Anterior", ns = ns),
      racafeForms::racafeButton("hoy", "Hoy", ns = ns),
      racafeForms::racafeButton("siguiente", "Siguiente", ns = ns),
      racafeForms::racafeButton("actualizar", "Actualizar inventario", ns = ns),
      shiny::textOutput(ns("intervalo")), shiny::uiOutput(ns("matriz"))),
    racafeForms::racafePanel("Detalle de inicios previstos", shiny::textOutput(ns("cantidad")),
      racafeForms::racafeButton("todo", "Ver todo el periodo", ns = ns),
      racafeForms::racafeButtonDownload("excel", "Excel", ns = ns),
      racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE)),
    racafeForms::racafePanel("Inicios por hora · periodo completo", plotly::plotlyOutput(ns("horas"), height = "240px")),
    racafeForms::racafePanel("Ventanas y exclusiones", shiny::textOutput(ns("exclusiones")),
      racafeModulos::TablaVancouverUI(ns("diagnostico"), searchable = FALSE, descargable = FALSE, footer = .nota_cal)))
}

calendario_server <- function(id, usuario, corte, actualizar) {
  shiny::moduleServer(id, function(input, output, session) {
    marca <- shiny::reactiveVal("")
    vista <- shiny::reactive(shiny::req(input$vista))
    fecha <- shiny::reactive(as.Date(shiny::req(input$fecha)))
    periodo <- shiny::reactive(.periodo_cal(fecha(), vista()))
    ir <- function(x) racafeForms::racafeUpdateDate(session, "fecha", value = x)
    shiny::observeEvent(input$anterior, ir(.mover_cal(fecha(), vista(), -1)))
    shiny::observeEvent(input$siguiente, ir(.mover_cal(fecha(), vista(), 1)))
    shiny::observeEvent(input$hoy, ir(as.Date(Sys.time(), tz = .bogota)))
    shiny::observeEvent(input$actualizar, actualizar())
    shiny::observeEvent(periodo(), marca(""))
    shiny::observeEvent(input$todo, marca(""))
    shiny::observeEvent(input$celda, {
      if (vista() == "Mes") {
        ir(as.Date(input$celda))
        racafeForms::racafeUpdateSelect(session, "vista", selected = "Día")
      } else marca(input$celda)
    })
    shiny::observeEvent(input$limpiar, {
      for (k in names(.campos_cal)) racafeForms::racafeUpdateSelect(session, k, selected = character())
      shiny::updateTextInput(session, "buscar", value = "")
      marca("")
    })
    inv <- shiny::reactive({
      d <- shiny::req(corte()$datos)
      d$ESTADO <- .preparar(d)$ESTADO
      d$USUARIO[is.na(d$USUARIO)] <- "Sin confirmar"
      d
    })
    shiny::observeEvent(inv(), .llenar(session, input, .campos_cal, inv()))
    output$estado <- shiny::renderText({
      x <- corte()
      if (is.null(x$datos)) return("Inventario no disponible. Revise el acceso en Inicio.")
      paste(Sys.info()[["nodename"]], .bogota, .fecha_logs(x$fecha), if (x$fallo) "Desactualizado" else "", sep = " · ")
    })
    proy <- shiny::reactive({
      d <- .filtrar_panel(inv(), input, .campos_cal, c("DESCRIPCION", "SCRIPT", "COMANDO"))
      d$USUARIO[d$USUARIO == "Sin confirmar"] <- NA_character_
      tryCatch(proyectar_cron(d, periodo()[1], periodo()[2]), error = function(e) {
        shiny::validate(shiny::need(FALSE, if (is.null(conditionCall(e))) conditionMessage(e) else "Revise el intervalo."))
      })
    })
    resumen <- shiny::reactive(.resumen_cal(proy()))
    output$intervalo <- shiny::renderText(paste(format(range(resumen()$dias), "%d/%m/%Y"), collapse = " — "))
    output$kpis <- shiny::renderUI(.metricas_cal(proy(), resumen()))
    output$matriz <- shiny::renderUI(.matriz_cal(resumen(), vista(), session$ns, marca(), proy()$ocurrencias))
    fuente <- session$ns("distribucion")
    dibujado <- shiny::reactiveVal(FALSE)
    output$horas <- plotly::renderPlotly({
      p <- .barras_panel(sprintf("%02d h", 0:23), rowSums(resumen()$n), fuente)
      dibujado(TRUE)
      plotly::event_register(p, "plotly_click")
    })
    seleccion_hora <- shiny::reactive({
      shiny::req(dibujado())
      plotly::event_data("plotly_click", source = fuente, priority = "event")
    })
    shiny::observeEvent(seleccion_hora(), {
      clic <- seleccion_hora()
      marca(sprintf("%02d h", as.integer(substr(clic$x, 1, 2))))
    })
    detalle <- shiny::reactive({
      o <- proy()$ocurrencias
      if (!nzchar(marca())) return(o)
      formato <- if (endsWith(marca(), " h")) "%H h" else "%Y-%m-%d %H"
      o[format(o$FECHA_HORA_PREVISTA, formato, tz = .bogota) == marca(), , drop = FALSE]
    })
    output$cantidad <- shiny::renderText({
      o <- detalle()
      paste(nrow(o), if (nrow(o) == 1) "inicio" else "inicios", marca(), "·", sum(table(o$FECHA_HORA_PREVISTA) > 1), "minutos con varios inicios")
    })
    tabla <- shiny::reactive({
      d <- detalle()
      data.frame(Fecha = d$FECHA, Hora = sprintf("%02d:%02d", d$HORA, d$MINUTO), Usuario = d$USUARIO,
                 Tarea = d$DESCRIPCION, Frecuencia = d$FRECUENCIA, Cron = d$EXPRESION_CRON, Origen = d$ORIGEN,
                 Detalle = d$ID_OCURRENCIA)
    })
    racafeModulos::TablaVancouverServer("tabla", tabla, searchable = FALSE, descargable = FALSE, tabla_fn = .tabla_roja,
      col_specs = list(Detalle = list(cell = .boton_detalle(session$ns)),
                       Fecha = list(cell = function(valor) format(valor, "%d/%m/%Y"))))
    shiny::observeEvent(input$detalle, {
      o <- detalle()
      i <- match(input$detalle, o$ID_OCURRENCIA)
      shiny::req(!is.na(i))
      d <- proy()$tareas
      t <- d[match(o$ID_TAREA[i], d$ID), ]
      todas <- proy()$ocurrencias
      prox <- todas$FECHA_HORA_PREVISTA[todas$ID_TAREA == t$ID & todas$FECHA_HORA_PREVISTA > o$FECHA_HORA_PREVISTA[i]]
      t$PREVISTA <- o$FECHA_HORA_PREVISTA[i]
      t$SIGUIENTES_EN_PERIODO <- paste(.fecha_logs(head(prox, 5)), collapse = ", ")
      shiny::showModal(shiny::modalDialog(title = "Programación prevista", .ficha(t), size = "l", easyClose = TRUE))
    })
    output$exclusiones <- shiny::renderText({
      d <- proy()$diagnosticos
      paste(nrow(d), "excluidas ·", sum(d$VALIDA %in% FALSE), "inválidas ·",
            sum(d$TIPO_PROYECCION == "Ventana estimada"), "ventanas")
    })
    diagnostico <- shiny::reactive({
      d <- proy()$diagnosticos
      d[c("DESCRIPCION", "FRECUENCIA", "MOTIVO", "DESDE", "HASTA", "ALEATORIO", "DISPARADOR")]
    })
    racafeModulos::TablaVancouverServer("diagnostico", diagnostico, searchable = FALSE, descargable = FALSE,
                                       tabla_fn = .tabla_roja)
    exportar <- function(file) {
      .autorizar(usuario)
      o <- detalle()
      o$FECHA_HORA_PREVISTA <- format(o$FECHA_HORA_PREVISTA, "%Y-%m-%dT%H:%M:%S%z", tz = .bogota)
      meta <- .meta_panel(.campos_cal, input, Periodo = .fecha_logs(periodo()), Zona = .bogota, Seleccion = marca(),
                          Corte = .fecha_logs(corte()$fecha), Desactualizado = corte()$fallo, Nota = .nota_cal)
      writexl::write_xlsx(list(Ocurrencias = .excel_seguro(o), Diagnosticos = .excel_seguro(proy()$diagnosticos),
                               Metadatos = meta), file)
    }
    output$excel <- shiny::downloadHandler("Calendario.xlsx", exportar)
    exportar
  })
}
