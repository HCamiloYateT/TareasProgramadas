server <- function(input, output, session) {
  usuario <- session$user
  if (!length(usuario) && interactive() && identical(Sys.getenv("RSTUDIO"), "1") &&
      isTRUE(session$request$REMOTE_ADDR %in% c("127.0.0.1", "::1"))) usuario <- Sys.info()[["effective_user"]]
  if (!length(usuario)) usuario <- "Sin sesión"
  output$user <- shiny::renderUI(shiny::tags$span(class = "template-user-identidad", usuario))
  output$groups <- shiny::renderUI(lapply(.template_groups(session$groups), function(g) {
    shiny::tags$span(class = "badge badge-secondary", g)
  }))
  inventario <- inicio_server("inicio", usuario, shiny::reactive(input$BTN_Actualizar))
  output$BTN_Descargar <- shiny::downloadHandler(
    filename = function() paste0("Inventario_OEAPP_", Sys.Date(), ".xlsx"),
    content = function(file) {
      .autorizar(usuario)
      writexl::write_xlsx(inventario(), file)
    })
  shiny::observeEvent(input$BTN_Ayuda, {
    racafeForms::racafeNotify(session, tit_app, "Filtre por indicador, abra Detalle o descargue la selección en Excel.")
  })
}
