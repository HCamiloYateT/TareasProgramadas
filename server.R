function(input, output, session) {
  usuario <- session$user
  if (!length(usuario) || !nzchar(usuario)) {
    usuario <- if (Sys.getenv("TP_LOCAL") == "1") "LOCAL" else "SIN IDENTIDAD"
  }
  output$user <- shiny::renderUI(shiny::tags$span(class = "template-user-identidad", usuario))
  output$groups <- shiny::renderUI(lapply(.template_groups(session$groups), function(g) {
    shiny::tags$span(class = "badge badge-secondary", g)
  }))
  datos <- shiny::reactiveVal()
  fallo <- shiny::reactiveVal()
  actualizar <- function(accion = "Consultar", ...) {
    tryCatch({
      d <- .consulta(usuario, accion, ...)
      datos(d)
      fallo(NULL)
      shiny::updateSelectizeInput(session, "filtro", choices = d$Tareas$Tarea,
                                  selected = shiny::isolate(input$filtro), server = TRUE)
      if (accion != "Consultar") racafeForms::racafeNotify(session, accion, "Solicitud registrada.", type = "success")
    }, error = function(e) {
      fallo(conditionMessage(e))
      shiny::showNotification(conditionMessage(e), type = "error")
    })
  }
  actualizar()
  shiny::observeEvent(input$BTN_Actualizar, actualizar())
  gestion_server("gestion", datos, actualizar)
  output$estado <- shiny::renderText({
    if (!is.null(fallo())) return(paste("Datos sin actualizar ·", fallo()))
    d <- shiny::req(datos())
    paste(d$modo, d$rol, d$estado, paste("Versión", d$v), d$fecha, "Bogotá", sep = "  ·  ")
  })
  tabla <- function(id) {
    t <- shiny::req(datos())[[id]]
    if (!is.data.frame(t)) return(data.frame(Información = "Sin registros disponibles"))
    if (length(input$filtro) && "Tarea" %in% names(t)) t <- t[t$Tarea %in% input$filtro, , drop = FALSE]
    t
  }
  for (vista in setdiff(names(.vistas), c("Inicio", "Administracion"))) local({
    id <- vista
    output[[id]] <- reactable::renderReactable({
      reactable::reactable(tabla(id), searchable = TRUE, striped = TRUE, highlight = TRUE, defaultPageSize = 15,
                           language = reactable::reactableLang(searchPlaceholder = "Buscar", noData = "Sin registros"))
    })
  })
  output$resumen <- shiny::renderUI({
    d <- shiny::req(datos())
    ids <- c("Tareas", "Ejecuciones", "Procesos", "Errores", "Alertas", "Respaldos")
    shiny::tagList(shiny::fluidRow(lapply(ids, function(id) {
      n <- if (is.data.frame(d[[id]])) nrow(tabla(id)) else 0
      shiny::column(4, shiny::h2(n), shiny::actionLink(paste0("ir", id), .vistas[[id]]))
    })), shiny::hr(), shiny::p("Últimas 500 ejecuciones y 50 versiones. Los procesos reflejan el último estado registrado."),
    shiny::p("Calendario muestra las cinco próximas ocurrencias por tarea administrada. Actualice con el botón superior."))
  })
  for (vista in names(.vistas)) local({
    id <- vista
    shiny::observeEvent(input[[paste0("ir", id)]], {
      bs4Dash::updateTabItems(session, "menu_principal", selected = id)
    })
  })
  output$BTN_Descargar <- shiny::downloadHandler("tareas.csv", function(file) {
    t <- tabla("Tareas")
    t[] <- lapply(t, function(x) sub("^([=+@-])", "'\\1", x))
    utils::write.csv(t, file, row.names = FALSE, fileEncoding = "UTF-8")
  })
  shiny::observeEvent(input$BTN_Ayuda, {
    racafeForms::racafeNotify(session, tit_app, "Filtre con el engranaje. Revise cambios en Administración y Auditoría.")
  })
  avisos <- shiny::reactive({
    a <- shiny::req(datos())$Alertas
    if (!length(a)) return(data.frame(id = "0", label = "Sin avisos"))
    data.frame(id = as.character(seq_len(nrow(a))), label = paste(a$Tarea, a$Aviso))
  })
  racafeModulos::MenuHeaderServer("menu_avisos", items_r = avisos, key_cols = "id", badgeStatus_r = "danger",
    headerText = "Avisos", modal_size = "m", modal_titulo_fn = function(sel) "Alertas",
    modal_contenido_fn = function(sel) shiny::p("Consulte Alertas para ver los eventos registrados."))
}
