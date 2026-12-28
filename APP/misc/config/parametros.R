# Identidad y entorno ----
tit_app <- "Tareas programadas"
badge_estado <- "pruebas"
url_portal <- "https://analitica.racafe.com/PortalAnalitica/"

.vistas <- c(Inicio = "Inicio", Tareas = "Tareas programadas", Calendario = "Calendario",
             Ejecuciones = "Ejecuciones", Procesos = "Procesos activos", Errores = "Errores e incidencias",
             Rendimiento = "Rendimiento", Administracion = "Administración", Auditoria = "Auditoría",
             Alertas = "Alertas", Respaldos = "Respaldos", Configuracion = "Configuración")

.usa_api <- nzchar(Sys.getenv("TP_CLAVES")) || Sys.getenv("TP_API") == "1"
if (!.usa_api) {
  .vistas <- .vistas[c("Inicio", "Tareas", "Calendario", "Alertas", "Configuracion")]
  badge_estado <- "lectura"
}
