body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE,
                             triggers = c(actualizar = "BTN_Actualizar", guardar = "gestion-aplicar")),
  shiny::textOutput("estado"),
  do.call(bs4Dash::bs4TabItems, lapply(names(.vistas), function(id) {
    contenido <- switch(id, Inicio = inicio_ui(), Administracion = gestion_ui("gestion"),
                        racafeModulos::TablaReactable2UI(id))
    bs4Dash::bs4TabItem(tabName = id, shiny::tags$main(class = "template-main",
      shiny::h1(.vistas[[id]]), racafeForms::racafePanel("Equipo de analítica", contenido)))
  })))
