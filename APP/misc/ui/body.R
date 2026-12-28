body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE, triggers = c(actualizar = "BTN_Actualizar")),
  bs4Dash::bs4TabItems(bs4Dash::bs4TabItem(tabName = "Inicio",
    shiny::tags$main(class = "template-main", inicio_ui("inicio"))),
    bs4Dash::bs4TabItem(tabName = "Ejecuciones", shiny::tags$main(class = "template-main",
      ejecuciones_ui("ejecuciones")))))
