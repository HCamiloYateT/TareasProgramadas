# Navegación: inicio y grupos con subítems ----
sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE,
  # Con el sidebar colapsado, el nombre de la opción aparece a la derecha del icono, sin taparlo.
  shiny::tags$script(shiny::HTML(
    '$(function() { $(".main-sidebar").tooltip({selector: "[title]", placement: "right", container: "body",
      boundary: "window", trigger: "hover"}); });')),
  do.call(bs4Dash::bs4SidebarMenu, c(list(id = "menu_principal"), lapply(seq_along(.vistas), function(i) {
    iconos <- c("house", "list", "calendar", "clock", "play", "triangle-exclamation", "chart-line",
                "sliders", "clipboard", "bell", "database", "gear")
    if (!.usa_api) iconos <- c("house", "list", "calendar", "bell", "gear")
    bs4Dash::bs4SidebarMenuItem(.vistas[[i]], tabName = names(.vistas)[i], icon = shiny::icon(iconos[i]),
                                selected = i == 1)
  }))))
