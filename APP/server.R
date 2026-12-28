server <- function(input, output, session) {
  usuario <- session$user
  if (!length(usuario) && interactive() && identical(Sys.getenv("RSTUDIO"), "1") &&
      isTRUE(session$request$REMOTE_ADDR %in% c("127.0.0.1", "::1"))) usuario <- Sys.info()[["effective_user"]]
  if (!length(usuario)) usuario <- "Sin sesión"
  output$user <- shiny::renderUI(shiny::tags$span(class = "template-user-identidad", usuario))
  output$groups <- shiny::renderUI(lapply(.template_groups(session$groups), function(g) {
    shiny::tags$span(class = "badge badge-secondary", g)
  }))
  session$userData$catalogo_cron <- shiny::reactiveVal()
  corte_cron <- shiny::reactiveVal(list(datos = NULL, fallo = FALSE))
  session$userData$publicar_cron <- function(d) {
    if (is.null(d)) {
      previo <- shiny::isolate(corte_cron())
      previo$fallo <- TRUE
      corte_cron(previo)
    } else corte_cron(list(datos = d, fecha = Sys.time(), fallo = FALSE))
  }
  en_cal <- shiny::reactive(identical(input$menu_principal, "Calendario"))
  en_logs <- shiny::reactive(identical(input$menu_principal, "Ejecuciones"))
  refrescar_inicio <- shiny::reactiveVal(0L)
  refrescar <- function() refrescar_inicio(shiny::isolate(refrescar_inicio()) + 1L)
  shiny::observeEvent(input$BTN_Actualizar, {
    if (!en_logs()) refrescar()
  })
  inventario <- inicio_server("inicio", usuario, refrescar_inicio)
  descargar_logs <- ejecuciones_server("ejecuciones", usuario, en_logs, shiny::reactive(input$BTN_Actualizar),
                                        session$userData$catalogo_cron)
  descargar_cal <- calendario_server("calendario", usuario, corte_cron, refrescar)
  output$BTN_Descargar <- shiny::downloadHandler(
    filename = function() paste0(if (en_cal()) "Calendario_" else if (en_logs()) "Ejecuciones_" else "Inventario_OEAPP_", Sys.Date(), ".xlsx"),
    content = function(file) {
      .autorizar(usuario)
      if (en_cal()) return(descargar_cal(file))
      if (en_logs()) return(descargar_logs(file))
      writexl::write_xlsx(inventario(), file)
    })
  shiny::observeEvent(input$BTN_Ayuda, {
    racafeForms::racafeNotify(session, tit_app, "Filtre por indicador, abra Detalle o descargue la selección en Excel.")
  })
}
