procesos_server <- function(id, usuario, abierto, actualizar, inventario, eventos) {
  shiny::moduleServer(id, function(input, output, session) {
    autorizado <- tryCatch({ .autorizar(usuario)
                             TRUE }, error = function(e) FALSE)
    if (!autorizado) {
      output$estado <- shiny::renderText("Acceso restringido a Procesos activos.")
      return(function(file) .autorizar(usuario))
    }
    activo <- shiny::reactiveVal(0L)
    elegido <- shiny::reactiveVal(NULL)
    segundo <- shiny::reactive({
      n <- as.numeric(input$segundos)
      if (!length(n) || !is.finite(n)) 10 else max(5, min(n, 600))
    })
    solicitar <- function() .solicitar_ps(usuario, segundo(), TRUE)
    shiny::observeEvent(input$actualizar, solicitar())
    shiny::observeEvent(actualizar(), if (abierto()) solicitar(), ignoreInit = TRUE)
    shiny::observeEvent(abierto(), {
      if (abierto() && (is.null(.cache_ps$corte()) || isTRUE(input$auto))) .solicitar_ps(usuario, segundo())
    })
    shiny::observe({
      shiny::req(abierto(), isTRUE(input$auto))
      shiny::invalidateLater(1000, session)
      .solicitar_ps(usuario, segundo())
    })
    shiny::observeEvent(.cache_ps$error(), {
      if (abierto()) racafeForms::racafeNotify(session, "Procesos activos", .cache_ps$error(), type = "error")
    })
    corte <- shiny::reactive(shiny::req(.cache_ps$corte()))
    procesos <- shiny::reactive(.asociar_ps(corte(), inventario()$datos, eventos()))
    salida <- shiny::reactive({
      if (abierto()) shiny::invalidateLater(1000, session)
      r <- .cache_ps$corte()
      error <- .cache_ps$error()
      if (is.null(r)) return(if (is.null(error)) "Esperando captura…" else paste("No disponible ·", error))
      edad <- max(0, floor(as.numeric(difftime(Sys.time(), r$fecha, units = "secs"))))
      paste(r$servidor, r$original, r$estado, paste(edad, "s"),
            if (!is.null(error) || edad > segundo() + 8) "Desactualizado" else "Último corte válido",
            if (!is.null(error)) error else if (.cache_ps$ocupado()) "Consultando…" else "", sep = " · ")
    })
    output$estado <- shiny::renderUI(shiny::p(salida()))
    inicial <- TRUE
    shiny::observeEvent(list(abierto(), .cache_ps$corte()), {
      shiny::req(abierto())
      d <- procesos()
      for (k in names(.campos_ps)) {
        valores <- switch(k, AVISO = .avisos_ps, ORIGEN = c(.origen_cron, .origen_otro, .indeterminado),
                          sort(unique(d[[k]])))
        sel <- if (inicial && k == "ORIGEN") .origen_cron else input[[k]]
        racafeForms::racafeUpdateSelect(session, k, choices = unique(c(valores, sel)), selected = sel)
      }
      inicial <<- FALSE
    })
    shiny::observeEvent(input$limpiar, {
      for (k in names(.campos_ps)) {
        racafeForms::racafeUpdateSelect(session, k, selected = if (k == "ORIGEN") .origen_cron else character())
      }
      shiny::updateTextInput(session, "buscar", value = "")
      activo(0L)
    })
    base <- shiny::reactive({
      p <- .filtrar_panel(procesos(), input, .campos_ps[names(.campos_ps) != "AVISO"], c("COMM", "PID"))
      if (length(input$AVISO)) {
        indicadores <- lapply(intersect(input$AVISO, .avisos_ps), function(x) grepl(x, p$ALERTAS, fixed = TRUE))
        p <- p[Reduce(`|`, indicadores), , drop = FALSE]
      }
      p
    })
    for (j in 1:6) local({
      i <- j
      shiny::observeEvent(input[[paste0("k", i)]], activo(if (activo() == i) 0L else i), ignoreInit = TRUE)
    })
    seleccion <- shiny::reactive({
      p <- base()
      if (!activo()) return(p)
      cron <- !is.na(p$ID_INSTANCIA)
      mascara <- list(cron, cron, !is.na(p$USUARIO), p$EXCEDIDA, p$SOLAPADA, p$ZOMBI)[[activo()]]
      p[mascara, , drop = FALSE]
    })
    output$kpis <- shiny::renderUI({
      n <- .kpis_ps(base())
      tarjetas <- lapply(1:6, function(i) {
        valor <- if (!corte()$validado && i %in% c(1, 2, 4, 5)) "Sin verificar" else n[i]
        tarjeta <- racafeForms::racafeMetric(valor, .cajas_ps[i], padding = "compact",
                                               variant = if (activo() == i) "highlighted" else "default")
        shiny::actionLink(session$ns(paste0("k", i)), tarjeta)
      })
      do.call(racafeForms::racafeMetricGrid, c(tarjetas, list(columns = 3L)))
    })
    output$recursos <- shiny::renderUI(.recursos_ui(corte()))
    output$cpu <- plotly::renderPlotly(.ranking_ps(seleccion(), "CPU_PCT_PS"))
    output$rss <- plotly::renderPlotly(.ranking_ps(seleccion(), "RSS_MIB"))
    output$tiempos <- plotly::renderPlotly({
      minutos <- .instancias_ps(seleccion())$SEG_INSTANCIA / 60
      shiny::validate(shiny::need(length(minutos) > 0, "Sin instancias identificadas."))
      rangos <- cut(minutos, c(0, 5, 15, 30, 60, Inf), labels = c("0–5", "5–15", "15–30", "30–60", ">60"),
                    include.lowest = TRUE)
      .barras_panel(levels(rangos), as.numeric(table(rangos)), "duracion")
    })
    output$sesiones <- plotly::renderPlotly({
      n <- sort(table(corte()$sesiones$USUARIO))
      shiny::validate(shiny::need(length(n) > 0L, "Sin sesiones registradas."))
      .barras_panel(htmltools::htmlEscape(names(n)), as.numeric(n), "sesiones", TRUE)
    })
    calidad <- shiny::reactive({
      r <- corte()
      p <- procesos()
      paste(if (is.null(eventos())) "Sin corte de Ejecuciones para identificar tareas." else "Cruce con Ejecuciones.",
            if (r$validado) "Daemon verificado" else "Daemon no verificado. Cobertura Cron indeterminada",
            paste("Procesos sin tarea en ramas Cron", sum(!is.na(p$ID_INSTANCIA) & is.na(p$ID_TAREA))),
            paste("Filas omitidas", r$rechazadas, "procesos y", r$omitidas, "sesiones"),
            paste("Lectura", round(r$latencia, 2), "s"), sep = " · ")
    })
    output$calidad <- shiny::renderText(calidad())
    output$cantidad <- shiny::renderText({
      p <- seleccion()
      if (!nrow(p) && !corte()$validado) return("Sin evidencia de ramas Cron. Revise el estado del daemon.")
      paste(nrow(p), if (nrow(p) == 1) "proceso" else "procesos", "· RSS acumulada", round(sum(p$RSS_MIB), 2), "MiB")
    })
    tabla <- shiny::reactive(.tabla_ps(seleccion(), isTRUE(input$agrupar)))
    specs <- list(Detalle = list(cell = .boton_detalle(session$ns, "Consultar")),
                  Inicio = list(cell = function(x) .fecha_logs(x)), PID = list(format = list(digits = 0, separators = FALSE)),
                  PPID = list(format = list(digits = 0, separators = FALSE)), Segundos = list(format = list(digits = 0, separators = FALSE)))
    racafeModulos::TablaVancouverServer("tabla", tabla, col_specs = specs, col_labels = list(CPU = "CPU %", RSS = "MiB"),
                                       searchable = FALSE, descargable = FALSE, tabla_fn = .tabla_roja)
    shiny::observeEvent(input$detalle, {
      p <- procesos()
      i <- match(input$detalle, p$CLAVE)
      shiny::req(!is.na(i))
      elegido(p$CLAVE[i])
      shiny::showModal(shiny::modalDialog(title = "Proceso observado", size = "l", easyClose = TRUE,
        shiny::textOutput(session$ns("presencia")), .ficha(p[i, ]), shiny::strong("Padre → hijo"),
        shiny::pre(.arbol_texto(p, i)), shiny::p("CONFIGURADO proviene del inventario. El lector solo devuelve COMM."),
        footer = shiny::modalButton("Cerrar")))
    })
    output$presencia <- shiny::renderText({
      if (!is.null(.cache_ps$error())) return("Último corte válido. Presencia actual desconocida.")
      if (elegido() %in% procesos()$CLAVE) "Observado en el último corte." else "Ya no se observa en el último corte."
    })
    exportar <- function(file) {
      .autorizar(usuario)
      p <- seleccion()
      meta <- .meta_panel(.campos_ps, input, Captura = corte()$original, Estado = salida(), Calidad = calidad(),
                          Indicador = if (activo()) .cajas_ps[activo()] else "Todos", Nota = .nota_ps)
      writexl::write_xlsx(list(Procesos = .excel_seguro(p), Instancias = .excel_seguro(.instancias_ps(p)),
                               Recursos = corte()$recursos, Metadatos = meta), file)
    }
    output$excel <- shiny::downloadHandler("Procesos.xlsx", exportar)
    exportar
  })
}
