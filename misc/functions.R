# Identidad de usuario: información de presentación, no autorización ----
.template_groups <- function(groups) {
  if (is.null(groups) || !length(groups)) return("SIN GRUPO")
  groups <- trimws(as.character(groups))
  groups <- groups[!is.na(groups) & nzchar(groups)]
  if (!length(groups)) return("SIN GRUPO")
  unique(stringr::str_to_upper(groups))
}

.vistas <- c(Inicio = "Inicio", Tareas = "Tareas programadas", Calendario = "Calendario",
             Ejecuciones = "Ejecuciones", Procesos = "Procesos activos", Errores = "Errores e incidencias",
             Rendimiento = "Rendimiento", Administracion = "Administración", Auditoria = "Auditoría",
             Alertas = "Alertas", Respaldos = "Respaldos", Configuracion = "Configuración")

.consulta <- function(usuario, accion = "Consultar", ...) {
  claves <- jsonlite::fromJSON(Sys.getenv("TP_CLAVES", "{}"), simplifyVector = FALSE)
  clave <- claves[[usuario]]
  if (is.null(clave)) stop("Identidad sin acceso al servicio.")
  solicitud <- httr2::request("http://127.0.0.1:8765/") |>
    httr2::req_headers(Authorization = paste("Bearer", clave)) |>
    httr2::req_options(followlocation = FALSE, proxy = "") |>
    httr2::req_timeout(60) |>
    httr2::req_body_json(list(usuario = usuario, accion = accion, ...), auto_unbox = TRUE)
  datos <- httr2::resp_body_json(httr2::req_perform(solicitud), simplifyVector = TRUE)
  if (!is.null(datos$error)) stop(datos$error)
  datos
}
