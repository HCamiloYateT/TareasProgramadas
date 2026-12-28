.campos_cal <- c(USUARIO = "Usuario", TIPO_ORIGEN = "Origen", FRECUENCIA = "Frecuencia", DESCRIPCION = "Tarea",
                 ESTADO = "Estado")
.nota_cal <- paste("Proyección del inventario vigente, incluso para fechas pasadas. No acredita ejecución histórica.",
                   "Horas sin inicios no garantizan disponibilidad. El lector puede omitir fuentes sin advertirlo.",
                   "Ventanas y scripts periódicos se muestran aparte. Las gráficas cubren todo el periodo filtrado.")
.dias_cal <- c("Lun", "Mar", "Mié", "Jue", "Vie", "Sáb", "Dom")

.resumen_cal <- function(p) {
  o <- p$ocurrencias
  dias <- seq(as.Date(p$intervalo[1], tz = .bogota), as.Date(p$intervalo[2], tz = .bogota) - 1, by = "day")
  indice <- (match(o$FECHA, dias) - 1L) * 24L + o$HORA + 1L
  n <- length(dias) * 24L
  totales <- matrix(tabulate(indice, n), 24L)
  unicas <- !duplicated(data.frame(indice, o$ID_TAREA))
  list(dias = dias, n = totales, tareas = matrix(tabulate(indice[unicas], n), 24L))
}

.metricas_cal <- function(p, r) {
  pico <- "No aplica"
  if (max(r$n)) {
    i <- which(r$n == max(r$n))
    pico <- paste(format(p$intervalo[1] + (i[1] - 1) * 3600, "%d/%m %H h", tz = .bogota),
                  if (length(i) > 1) paste("·", length(i), "empates") else "")
  }
  d <- p$tareas
  racafeForms::racafeMetricGrid(
    racafeForms::racafeMetric(length(unique(d$ID)), "Tareas", paste(sum(d$TIPO_PROYECCION == "Exacta"), "proyectables")),
    racafeForms::racafeMetric(sum(r$n), "Inicios previstos"),
    racafeForms::racafeMetric(pico, "Hora pico", paste(max(r$n), "inicios")),
    racafeForms::racafeMetric(round(sum(r$n) / length(r$dias), 2), "Promedio diario"),
    racafeForms::racafeMetric(sum(r$n == 0), "Horas sin inicios"),
    racafeForms::racafeMetric(length(unique(na.omit(d$USUARIO))), "Usuarios"), columns = 3L)
}

.matriz_cal <- function(r, vista, ns, marca, o) {
  mensual <- vista == "Mes"
  conteo <- if (mensual) colSums(r$n) else r$n
  escala <- grDevices::colorRampPalette(c("#F1F3F5", "#F7B5AE", "#B22222"))(101)
  celda <- function(j, h = NULL) {
    if (j < 1 || j > length(r$dias)) return(shiny::tags$td())
    fecha <- r$dias[j]
    valor <- if (mensual) conteo[j] else r$n[h, j]
    distintas <- if (mensual) length(unique(o$ID_TAREA[o$FECHA == fecha])) else r$tareas[h, j]
    llave <- if (mensual) as.character(fecha) else sprintf("%s %02d", fecha, h - 1L)
    nivel <- round(valor / max(1, max(conteo)) * 100)
    estilo <- sprintf("background:%s;color:%s;box-shadow:%s", escala[nivel + 1L],
                      if (nivel > 66) "white" else "#222", if (identical(marca, llave)) "inset 0 0 0 3px #164C66" else "none")
    evento <- sprintf("Shiny.setInputValue('%s','%s',{priority:'event'})", ns("celda"), llave)
    shiny::tags$td(class = "p-0", shiny::tags$button(type = "button", class = "btn btn-block btn-sm", style = estilo,
      title = paste(llave, "·", valor, "inicios ·", distintas, "tareas"), onclick = evento,
      if (mensual) shiny::tagList(shiny::strong(format(fecha, "%d")), shiny::br(), paste(valor, "inicios")) else valor))
  }
  if (mensual) {
    offset <- (as.POSIXlt(r$dias[1])$wday + 6L) %% 7L
    cab <- .dias_cal
    filas <- lapply(seq_len(ceiling((length(r$dias) + offset) / 7)), function(i) {
      shiny::tags$tr(lapply(1:7 + (i - 1L) * 7L - offset, celda))
    })
  } else {
    cab <- c("Hora", paste(.dias_cal[(as.POSIXlt(r$dias)$wday + 6) %% 7 + 1], format(r$dias, "%d/%m")))
    filas <- lapply(1:24, function(h) {
      shiny::tags$tr(shiny::tags$th(sprintf("%02d:00", h - 1L)), lapply(seq_along(r$dias), celda, h = h))
    })
  }
  shiny::tagList(shiny::tags$div(class = "table-responsive",
    shiny::tags$table(class = "table table-sm text-center table-bordered",
      shiny::tags$thead(shiny::tags$tr(lapply(cab, shiny::tags$th))), shiny::tags$tbody(filas))),
    shiny::tags$small(paste("Gris · 0 inicios   /   Rojo · máximo del periodo", max(conteo),
                       "· Seleccione una celda para consultar el detalle.")))
}
