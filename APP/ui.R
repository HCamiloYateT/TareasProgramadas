# Layout bs4Dash; recursos externos opcionales desactivados ----
ui <- bs4Dash::bs4DashPage(title = tit_app, dark = NULL, help = NULL, scrollToTop = TRUE,
  preloader = preloader_inicio,
  header = header, sidebar = sidebar, body = body, controlbar = controlbar, footer = footer)
shiny::tagList(htmltools::suppressDependencies("ionicons", "googlefonts"), ui)
