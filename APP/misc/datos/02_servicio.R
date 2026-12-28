
.consulta <- function(usuario, accion = "Consultar", ...) {
  if (!.usa_api) {
    if (accion != "Consultar") stop("El inventario local es de solo lectura.")
    return(.inventario_cron())
  }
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
