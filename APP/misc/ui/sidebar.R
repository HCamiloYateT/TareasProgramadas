sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE, collapsed = TRUE,
  bs4Dash::bs4SidebarMenu(id = "menu_principal",
    bs4Dash::bs4SidebarMenuItem("Inicio", tabName = "Inicio", icon = shiny::icon("house"), selected = TRUE),
    bs4Dash::bs4SidebarMenuItem("Ejecuciones", tabName = "Ejecuciones", icon = shiny::icon("clock-rotate-left"))))
# El tooltip delegado de Compartido no debe interceptar el clic del enlace en el menú colapsado.
.tip_logs <- paste0('<div class="tooltip" role="tooltip" style="pointer-events:none">',
                    '<div class="arrow"></div><div class="tooltip-inner"></div></div>')
sidebar <- htmltools::tagQuery(sidebar)$find("#tab-Ejecuciones")$addAttrs(`data-template` = .tip_logs)$allTags()
