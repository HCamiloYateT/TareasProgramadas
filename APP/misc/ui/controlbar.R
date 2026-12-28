controlbar <- bs4Dash::bs4DashControlbar(id = "controlbar", skin = "light", width = "450px",
  bs4Dash::controlbarMenu(id = "controlbarMenu", type = "tabs",
    bs4Dash::controlbarItem("Filtros", shiny::selectizeInput("filtro", "Tareas", NULL, multiple = TRUE),
                            shiny::p("Sin selección se incluyen todas las tareas."))))
