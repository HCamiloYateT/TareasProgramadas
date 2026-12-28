sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE, collapsed = TRUE,
  bs4Dash::bs4SidebarMenu(id = "menu_principal",
    bs4Dash::bs4SidebarMenuItem("Inicio", tabName = "Inicio", icon = shiny::icon("house"), selected = TRUE)))
