.selectores <- function(ns, campos) {
  shiny::fluidRow(lapply(names(campos), function(k) {
    shiny::column(if (k %in% c("DESCRIPCION", "FRECUENCIA")) 3 else 2,
      racafeForms::racafeInputSelect(k, campos[[k]], character(), multiple = TRUE, placeholder = "Todos",
                                     uppercase = FALSE, ns = ns))
  }))
}

.llenar <- function(session, input, campos, d, iniciales = list()) {
  for (k in names(campos)) {
    opciones <- sort(unique(d[[k]]))
    elegidos <- if (!is.null(iniciales[[k]])) iniciales[[k]] else intersect(input[[k]], opciones)
    racafeForms::racafeUpdateSelect(session, k, choices = opciones, selected = elegidos)
  }
}

.filtrar_panel <- function(d, input, campos, buscar) {
  for (k in names(campos)) {
    if (length(input[[k]])) d <- d[d[[k]] %in% input[[k]], , drop = FALSE]
  }
  if (length(input$buscar) && nzchar(trimws(input$buscar))) {
    coincide <- lapply(d[buscar], function(x) grepl(tolower(trimws(input$buscar)), tolower(x), fixed = TRUE))
    d <- d[Reduce(`|`, coincide), , drop = FALSE]
  }
  d
}

.boton_detalle <- function(ns, etiqueta = "Detalle") {
  function(valor) {
    evento <- sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("detalle"), valor)
    shiny::tags$button(type = "button", class = "btn btn-link btn-sm", onclick = evento, etiqueta)
  }
}

.ficha <- function(d) {
  campos <- lapply(names(d), function(k) {
    valor <- d[[k]][1]
    if (inherits(valor, "POSIXct")) valor <- .fecha_logs(valor)
    racafeForms::racafeInfoItem(gsub("_", " ", k), shiny::tags$span(class = "text-break",
      if (is.na(valor) || !nzchar(valor)) "—" else as.character(valor)))
  })
  do.call(racafeForms::racafeInfoGrid, campos)
}

.meta_panel <- function(campos, input, ...) {
  filtros <- setNames(lapply(names(campos), function(k) input[[k]]), unname(campos))
  datos <- c(list(...), filtros, list(Búsqueda = .proteger_logs(input$buscar)))
  .excel_seguro(data.frame(Campo = names(datos), Valor = vapply(datos, function(x) {
    if (!length(x)) "Todos" else paste(x, collapse = ", ")
  }, character(1))))
}

.barras_panel <- function(etiquetas, cantidades, fuente, horizontal = FALSE) {
  p <- plotly::plot_ly(source = fuente, type = "bar", orientation = if (horizontal) "h" else "v",
    x = if (horizontal) cantidades else etiquetas, y = if (horizontal) etiquetas else cantidades,
    hoverinfo = "x+y", marker = list(color = "#18566D"))
  p <- .estilo_logs(p, FALSE)
  eje <- list(type = "category", categoryorder = "array", categoryarray = etiquetas, automargin = TRUE)
  if (horizontal) plotly::layout(p, yaxis = eje) else plotly::layout(p, xaxis = eje)
}
