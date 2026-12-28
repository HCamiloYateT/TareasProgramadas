gestion_ui <- function(id, ns = shiny::NS(id)) {
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4, shiny::selectInput(ns("accion"), "Acción",
        c("Crear", "Editar", "Pausar", "Habilitar", "Ejecutar", "Restaurar"))),
      shiny::column(4, shiny::selectInput(ns("existente"), "Tarea administrada", NULL)),
      shiny::column(4, racafeForms::racafeInputText(ns("id"), "ID nuevo · minúsculas, números y _"))),
    shiny::fluidRow(
      shiny::column(4, racafeForms::racafeInputText(ns("nombre"), "Nombre")),
      shiny::column(4, racafeForms::racafeInputText(ns("equipo"), "Equipo responsable")),
      shiny::column(4, shiny::selectInput(ns("programa"), "Programa autorizado", NULL))),
    shiny::fluidRow(
      shiny::column(4, racafeForms::racafeInputText(ns("regla"), "Minuto · hora · día · mes · semana", "0 7 * * 1-5")),
      shiny::column(4, shiny::numericInput(ns("version"), "Versión para restaurar", 0, min = 0)),
      shiny::column(4, racafeForms::racafeInputText(ns("motivo"), "Motivo obligatorio, sin secretos"))),
    racafeForms::racafeButton(ns("revisar"), "Revisar cambio", icon = "eye"),
    shiny::p("Restaurar reemplaza todas las tareas administradas. Consulte antes la vista Respaldos."))
}

gestion_server <- function(id, datos, actualizar) {
  shiny::moduleServer(id, function(input, output, session) {
    solicitud <- shiny::reactiveVal()
    shiny::observeEvent(datos(), {
      d <- datos()
      t <- d$Tareas
      ids <- t$Tarea[t$Estado != "Externa"]
      shiny::updateSelectInput(session, "existente", choices = ids)
      shiny::updateSelectInput(session, "programa", choices = d$catalogo)
    })
    shiny::observeEvent(list(input$existente, input$accion, datos()), {
      if (input$accion != "Editar") return()
      t <- datos()$Tareas
      i <- match(shiny::req(input$existente), t$Tarea)
      shiny::req(!is.na(i))
      shiny::updateTextInput(session, "nombre", value = t$Nombre[i])
      shiny::updateTextInput(session, "equipo", value = t$Equipo[i])
      shiny::updateTextInput(session, "regla", value = t$Horario[i])
      shiny::updateSelectInput(session, "programa", selected = t$Programa[i])
    })
    shiny::observeEvent(input$revisar, {
      d <- shiny::req(datos())
      q <- list(accion = input$accion, v = d$v, id = if (input$accion == "Crear") input$id else input$existente,
                motivo = input$motivo, regla = input$regla, nombre = input$nombre, equipo = input$equipo,
                programa = input$programa, version = input$version)
      solicitud(q)
      shiny::showModal(shiny::modalDialog(title = paste(input$accion, "·", d$modo),
        shiny::pre(jsonlite::toJSON(q, pretty = TRUE, auto_unbox = TRUE)),
        footer = shiny::tagList(shiny::modalButton("Cancelar"),
                                shiny::actionButton(session$ns("aplicar"), "Confirmar", class = "btn-danger"))))
    })
    shiny::observeEvent(input$aplicar, {
      q <- shiny::req(solicitud())
      solicitud(NULL)
      shiny::removeModal()
      do.call(actualizar, q)
    })
  })
}
