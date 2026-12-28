.campos_ps <- c(USUARIO = "Usuario", ORIGEN = "Origen", TAREA = "Tarea", ESTADO = "Estado Linux", AVISO = "Alertas")
.avisos_ps <- c("Duración", "CPU", "Solapamiento", "Zombi", "Sin alertas")
.cajas_ps <- c("Instancias Cron", "Descendientes", "Usuarios", "Duración excedida", "Tareas solapadas", "Zombis")
.nota_ps <- paste("CPU de ps es la media desde el inicio del proceso y puede superar 100 %.",
                  "La suma RSS puede duplicar páginas compartidas. La carga no es un porcentaje de CPU.",
                  "Las sesiones registradas no equivalen a conexiones ni tareas.",
                  "Una rama hija directa de crond se cuenta una vez. Procesos desacoplados pueden quedar sin identificar.",
                  "Asociación limitada al último corte disponible en Ejecuciones. Umbrales informativos, sin acciones.")

procesos_ui <- function(id, ns = shiny::NS(id)) {
  shiny::tagList(shiny::h3("Procesos activos"),
    shiny::fluidRow(shiny::column(6, shiny::uiOutput(ns("estado"))),
      shiny::column(2, racafeForms::racafeInputSwitch("auto", "Automática", TRUE, ns = ns)),
      shiny::column(2, racafeForms::racafeInputNumeric("segundos", "Intervalo (s)", 10, format = "integer", min = 5, max = 600, ns = ns)),
      shiny::column(2, racafeForms::racafeButton("actualizar", "Actualizar", icon = "sync", ns = ns))),
    racafeForms::racafePanel("Filtros", .selectores(ns, .campos_ps),
      shiny::fluidRow(shiny::column(6, racafeForms::racafeInputText("buscar", "Ejecutable o PID", ns = ns)),
        shiny::column(3, racafeForms::racafeInputSwitch("agrupar", "Agrupar por instancia", FALSE, ns = ns)),
        shiny::column(3, racafeForms::racafeButton("limpiar", "Limpiar", ns = ns)))),
    shiny::uiOutput(ns("kpis")),
    racafeForms::racafePanel("Recursos globales del servidor", shiny::uiOutput(ns("recursos"))),
    shiny::fluidRow(
      shiny::column(6, racafeForms::racafePanel("10 procesos · CPU media desde inicio (%)",
                                                plotly::plotlyOutput(ns("cpu"), height = "255px"))),
      shiny::column(6, racafeForms::racafePanel("10 procesos · RSS (MiB)",
                                                plotly::plotlyOutput(ns("rss"), height = "255px")))),
    shiny::fluidRow(
      shiny::column(6, racafeForms::racafePanel("Duración de instancias · minutos",
                                                plotly::plotlyOutput(ns("tiempos"), height = "230px"))),
      shiny::column(6, racafeForms::racafePanel("Sesiones globales por usuario",
                                                plotly::plotlyOutput(ns("sesiones"), height = "230px")))),
    racafeForms::racafePanel("Procesos observados", shiny::textOutput(ns("cantidad")),
      racafeForms::racafeButtonDownload("excel", "Excel", ns = ns),
      shiny::tags$div(class = "table-responsive",
        racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE)),
      shiny::textOutput(ns("calidad")), racafeForms::racafeNoticeList(.nota_ps, variant = "footnote", font_size = 11)))
}

.recursos_ui <- function(r) {
  m <- round(r$recursos, 2)
  racafeForms::racafeInfoGrid(
    racafeForms::racafeInfoItem("RAM · usada / total", paste(m$USADA_GIB, "/", m$RAM_GIB, "GiB")),
    racafeForms::racafeInfoItem("RAM disponible", paste(m$DISPONIBLE_GIB, "GiB")),
    racafeForms::racafeInfoItem("Swap · usada / total", paste(m$SWAP_USADA_GIB, "/", m$SWAP_GIB, "GiB")),
    racafeForms::racafeInfoItem("Carga · 1 / 5 / 15 min", paste(m$CARGA_1, m$CARGA_5, m$CARGA_15, sep = " / ")),
    racafeForms::racafeInfoItem("CPU disponibles / reportadas", paste(m$CPU_DISPONIBLES, "/", m$CPU_REPORTADAS)),
    racafeForms::racafeInfoItem("Sesiones registradas", nrow(r$sesiones)), columns = 3L)
}

.arbol_texto <- function(p, i) {
  rama <- p$ID_INSTANCIA[i]
  if (is.na(rama)) return(paste(p$PPID[i], "→", p$PID[i], p$COMM[i]))
  x <- p[p$ID_INSTANCIA %in% rama, ]
  paste(sprintf("%s → %s · %s · %s", x$PPID, x$PID, x$USUARIO, x$COMM), collapse = "\n")
}

.ranking_ps <- function(p, campo) {
  shiny::validate(shiny::need(nrow(p) > 0, "Sin procesos en esta selección."))
  idx <- rev(head(order(-p[[campo]], p$PID), 10))
  etiqueta <- paste(p$USUARIO[idx], p$PID[idx], p$COMM[idx], sep = " · ")
  .barras_panel(htmltools::htmlEscape(etiqueta), round(p[[campo]][idx], 2), campo, horizontal = TRUE)
}

.tabla_ps <- function(p, agrupar) {
  if (agrupar) p <- p[order(p$ID_INSTANCIA, p$INICIO, p$PID), ]
  tabla <- data.frame(Usuario = p$USUARIO, Tarea = p$TAREA, PID = p$PID, PPID = p$PPID, Ejecutable = p$COMM,
                      Inicio = p$INICIO, Segundos = p$DURACION_SEG, CPU = p$CPU_PCT_PS, RSS = p$RSS_MIB,
                      Estado = p$STAT, Alertas = p$ALERTAS, Detalle = p$CLAVE)
  if (agrupar) tabla <- cbind(Rama = p$PID_RAIZ_CRON, tabla)
  tabla
}
