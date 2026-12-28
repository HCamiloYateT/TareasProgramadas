body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE,
                             triggers = c(actualizar = "BTN_Actualizar", guardar = "gestion-aplicar")),
  shiny::textOutput("estado"),
  do.call(bs4Dash::bs4TabItems, lapply(names(.vistas), function(id) {
    contenido <- switch(id, Inicio = shiny::uiOutput("resumen"), Administracion = gestion_ui("gestion"),
                        reactable::reactableOutput(id))
    bs4Dash::bs4TabItem(tabName = id, shiny::tags$main(class = "template-main",
      shiny::h1(.vistas[[id]]), racafeForms::racafePanel("Equipo de analítica", contenido)))
  })))
