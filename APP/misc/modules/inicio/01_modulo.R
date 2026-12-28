inicio_ui <- function() {
  shiny::tagList(shiny::uiOutput("resumen"), shiny::hr(), shiny::h3("Inventario del servidor"),
                 racafeModulos::TablaReactable2UI("inventario_inicio"))
}

inicio_server <- function(input, output, session, datos, tabla) {
  racafeModulos::TablaReactable2("inventario_inicio", shiny::reactive(tabla("Tareas")),
                                modo_seleccion = "ninguno", mostrar_nota = FALSE, page_size = 10)
  output$resumen <- shiny::renderUI({
    d <- shiny::req(datos())
    if (!.usa_api) {
      t <- tabla("Tareas")
      return(shiny::tagList(
        racafeForms::racafeInfoGrid(
          racafeForms::racafeInfoItem("Servidor", d$host),
          racafeForms::racafeInfoItem("Cuenta Linux", d$rol),
          racafeForms::racafeInfoItem("Crontab de la cuenta", d$estado), columns = 3L),
        racafeForms::racafeMetricGrid(
          racafeForms::racafeMetric(sum(t$Estado == "Definida"), "Reglas visibles",
                                    shiny::actionLink("irTareas", "Ver reglas")),
          racafeForms::racafeMetric(sum(t$Estado == "Ejecución sin verificar"), "Scripts periódicos",
                                    shiny::actionLink("irCalendario", "Ver horarios")),
          racafeForms::racafeMetric(nrow(d$Alertas), "Fuentes por revisar",
                                    shiny::actionLink("irConfiguracion", "Ver cobertura"))),
        shiny::p("Solo se muestran fuentes legibles. Detectar un script no confirma su ejecución.")))
    }
    ids <- c("Tareas", "Ejecuciones", "Procesos", "Errores", "Alertas", "Respaldos")
    tarjetas <- lapply(ids, function(id) {
      n <- if (is.data.frame(d[[id]])) nrow(tabla(id)) else 0
      racafeForms::racafeMetric(n, .vistas[[id]], shiny::actionLink(paste0("ir", id), "Ver detalle"))
    })
    shiny::tagList(do.call(racafeForms::racafeMetricGrid, tarjetas),
                   shiny::p("Últimas 500 ejecuciones y 50 versiones. Actualice con el botón superior."))
  })
  for (vista in names(.vistas)) local({
    id <- vista
    shiny::observeEvent(input[[paste0("ir", id)]], {
      bs4Dash::updateTabItems(session, "menu_principal", selected = id)
    })
  })
}
