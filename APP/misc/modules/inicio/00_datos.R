.filtros <- c(USUARIO = "Usuario Linux", TIPO_ORIGEN = "Origen", TIPO = "Ejecutable", FRECUENCIA = "Frecuencia",
              ESTADO = "Habilitación", VALIDEZ = "Validez")
.kpi <- c("Total de tareas", "Usuarios con tareas", "Habilitadas", "Deshabilitadas", "Programaciones inválidas",
          "Tareas del sistema", "Tareas de usuario", "Con log identificado")

.preparar <- function(d) {
  d$TIPO <- basename(d$EJECUTABLE)
  d$TIPO[!nzchar(d$TIPO)] <- "Por identificar"
  d$USUARIO[is.na(d$USUARIO)] <- "Sin confirmar"
  d$ESTADO <- ifelse(is.na(d$HABILITADA), "Sin confirmar", ifelse(d$HABILITADA, "Habilitada", "Deshabilitada"))
  d$VALIDEZ <- ifelse(is.na(d$VALIDA), "Sin confirmar", ifelse(d$VALIDA, "Válida", "Inválida"))
  d
}

.grupos <- function(d) {
  list(rep(TRUE, nrow(d)), d$USUARIO != "Sin confirmar", d$HABILITADA %in% TRUE, d$HABILITADA %in% FALSE,
       d$VALIDA %in% FALSE, d$TIPO_ORIGEN != "Usuario", d$TIPO_ORIGEN == "Usuario", nzchar(d$LOG))
}

.filtrar <- function(d, filtros, buscar) {
  for (k in names(.filtros)) {
    if (length(filtros[[k]])) d <- d[d[[k]] %in% filtros[[k]], , drop = FALSE]
  }
  if (length(buscar) && nzchar(trimws(buscar))) {
    coincide <- lapply(d, function(x) grepl(tolower(trimws(buscar)), tolower(as.character(x)), fixed = TRUE))
    d <- d[Reduce(`|`, coincide), , drop = FALSE]
  }
  d
}
