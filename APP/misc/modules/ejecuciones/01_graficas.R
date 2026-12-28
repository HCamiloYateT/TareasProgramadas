.colores_logs <- setNames(c("#37778A", "#16576D", "#B22222", "#E05043", "#A44235", "#C33329",
                            "#91251E", "#438997", "#78828A"), .tipos_logs)

.estilo_logs <- function(p, leyenda) {
  tema <- racafeGraph::tema_racafe_plotly()
  tema$margin <- list(l = 20, r = 20, t = 8, b = 45)
  tema$showlegend <- leyenda
  tema$barmode <- "stack"
  tema$xaxis$title <- tema$yaxis$title <- ""
  tema$legend <- list(orientation = "h", y = -0.26, font = list(size = 10))
  plotly::config(do.call(plotly::layout, c(list(p), tema)), displayModeBar = FALSE, displaylogo = FALSE)
}

.evolucion_logs <- function(serie) {
  p <- plotly::plot_ly()
  for (tipo in unique(serie$Evento)) {
    s <- serie[serie$Evento == tipo, ]
    p <- plotly::add_bars(p, x = s$Periodo, y = s$Cantidad, name = tipo, marker = list(color = .colores_logs[[tipo]]),
                          hovertext = paste(s$Periodo, tipo, s$Cantidad, sep = " · "), hoverinfo = "text")
  }
  .estilo_logs(p, TRUE)
}

.distribucion_logs <- function(d, fuente) {
  totales <- sort(table(d$TIPO_EVENTO))
  tipo <- names(totales)
  p <- plotly::plot_ly(source = fuente, type = "bar", orientation = "h", x = as.numeric(totales), y = tipo,
                       text = as.numeric(totales), textposition = "auto", hoverinfo = "x+y",
                       marker = list(color = unname(.colores_logs[tipo])))
  .estilo_logs(plotly::event_register(p, "plotly_click"), FALSE)
}
