ejecuciones_ui <- function(id, ns = shiny::NS(id)) {
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(9, shiny::h3("Ejecuciones"), shiny::uiOutput(ns("estado"))),
      shiny::column(3, racafeForms::racafeButton("consultar", "Actualizar", icon = "sync", ns = ns,
                                                  title = "Volver a consultar el journal"))),
    racafeForms::racafePanel("Filtros",
      shiny::fluidRow(
        shiny::column(2, racafeForms::racafeInputSelect("periodo", "Periodo", .periodos_logs, empty = FALSE,
                                                        uppercase = FALSE, ns = ns)),
        lapply(names(.filtros_logs), function(k) {
          shiny::column(if (k %in% c("TAREA", "TIPO_EVENTO")) 3 else 2,
            racafeForms::racafeInputSelect(k, .filtros_logs[[k]], character(), multiple = TRUE,
                                           placeholder = "Todos", uppercase = FALSE, ns = ns))
        })),
      shiny::fluidRow(
        shiny::column(4, shiny::conditionalPanel("input.periodo === 'Personalizado'", ns = ns,
          racafeForms::racafeInputDateRange("fechas", "Desde / hasta", start = Sys.Date() - 30, end = Sys.Date(),
                                             ns = ns))),
        shiny::column(6, racafeForms::racafeInputText("buscar", "Búsqueda", ns = ns,
                                                      placeholder = "Tarea, usuario, PID, comando o mensaje")),
        shiny::column(2, racafeForms::racafeButton("limpiar", "Limpiar", icon = "rotate-left", ns = ns)))),
    shiny::uiOutput(ns("indicadores")),
    shiny::fluidRow(
      shiny::column(8, racafeForms::racafePanel("Evolución temporal",
        plotly::plotlyOutput(ns("evolucion"), height = "275px"))),
      shiny::column(4, racafeForms::racafePanel("Tipos de evento",
        plotly::plotlyOutput(ns("distribucion"), height = "275px")))),
    racafeForms::racafePanel("Registro de eventos",
      shiny::fluidRow(shiny::column(9, shiny::textOutput(ns("cantidad"))),
        shiny::column(3, racafeForms::racafeButtonDownload("excel", "Descargar Excel", ns = ns))),
      racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE)),
    shiny::uiOutput(ns("calidad")))
}

.tarjetas_logs <- function(d, global, activo, ns) {
  n <- .conteos_logs(d)
  tarjetas <- lapply(seq_along(n), function(i) {
    tarjeta <- racafeForms::racafeMetric(n[[i]], .kpi_logs[i], padding = "compact",
                                         variant = if (activo == i) "highlighted" else "default")
    shiny::actionLink(ns(paste0("k", i)), tarjeta, title = paste("Alternar selección", .kpi_logs[i]))
  })
  cobertura <- racafeForms::racafeMetric(nrow(global), "Eventos en la fuente", .cobertura_logs(global), padding = "compact")
  do.call(racafeForms::racafeMetricGrid, c(tarjetas, list(cobertura, columns = 3L)))
}

.modal_logs <- function(d, i) {
  fila <- d[i, ]
  grupo <- d[!is.na(d$ID_GRUPO) & d$ID_GRUPO == fila$ID_GRUPO & !is.na(fila$ID_GRUPO), ]
  final <- fila$TIPO_EVENTO == .tipos_logs[1] || any(grupo$TIPO_EVENTO == .tipos_logs[1])
  fila$FECHA_HORA <- .fecha_logs(fila$FECHA_HORA)
  etiqueta <- function(x) if (is.na(x) || !nzchar(x)) "Sin información" else as.character(x)
  campos <- lapply(setdiff(names(fila), c("MENSAJE", "COMANDO")), function(k) {
    racafeForms::racafeInfoItem(gsub("_", " ", k), shiny::tags$span(class = "text-break", etiqueta(fila[[k]])))
  })
  shiny::modalDialog(title = "Evento del journal de crond", size = "l", easyClose = TRUE,
    do.call(racafeForms::racafeInfoGrid, campos),
    shiny::strong("Mensaje"), shiny::pre(etiqueta(fila$MENSAJE)),
    shiny::strong("Comando"), shiny::pre(etiqueta(fila$COMANDO)),
    shiny::p(if (final) "Hay un CMDEND en la evidencia. No confirma éxito." else "Sin finalización registrada asociada."),
    if (nrow(grupo)) shiny::tagList(shiny::strong("Eventos relacionados del corte · agrupación orientativa"),
      shiny::tags$ul(lapply(seq_len(nrow(grupo)), function(j) {
        shiny::tags$li(paste(.fecha_logs(grupo$FECHA_HORA[j]), grupo$TIPO_EVENTO[j], grupo$MENSAJE[j]))
      }))),
    footer = shiny::modalButton("Cerrar"))
}
