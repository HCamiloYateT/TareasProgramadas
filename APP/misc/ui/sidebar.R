sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE, collapsed = TRUE,
  bs4Dash::bs4SidebarMenu(id = "menu_principal",
    bs4Dash::bs4SidebarMenuItem("Inicio", tabName = "Inicio", icon = shiny::icon("house"), selected = TRUE),
    bs4Dash::bs4SidebarMenuItem("Ejecuciones", tabName = "Ejecuciones", icon = shiny::icon("clock-rotate-left")),
    bs4Dash::bs4SidebarMenuItem("Calendario", tabName = "Calendario", icon = shiny::icon("calendar")),
    bs4Dash::bs4SidebarMenuItem("Procesos activos", tabName = "Procesos", icon = shiny::icon("microchip")),
    bs4Dash::bs4SidebarMenuItem("Auditoría y alertas", tabName="Hallazgos", icon=shiny::icon("bell")),
    bs4Dash::bs4SidebarMenuItem("Rendimiento e históricos", tabName="Historico", icon=shiny::icon("chart-line")),
    bs4Dash::bs4SidebarMenuItem("Administración de tareas", tabName="Solicitudes", icon=shiny::icon("clipboard")),
    bs4Dash::bs4SidebarMenuItem("Notificaciones", tabName="Avisos", icon=shiny::icon("envelope"))))
# El tooltip delegado de Compartido no debe interceptar el clic del enlace en el menú colapsado.
.tip_logs <- paste0('<div class="tooltip" role="tooltip" style="pointer-events:none">',
                    '<div class="arrow"></div><div class="tooltip-inner"></div></div>')
for (tab in c("Ejecuciones", "Calendario", "Procesos", names(.titulos_op))) {
  sidebar <- htmltools::tagQuery(sidebar)$find(paste0("#tab-", tab))$addAttrs(`data-template` = .tip_logs)$allTags()
}
