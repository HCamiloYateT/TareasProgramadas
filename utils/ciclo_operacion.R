# Ejecución única. Configuración y programación externas a la aplicación.
source("APP/misc/config/parametros.R")
for (f in list.files("APP/misc/datos",full.names=TRUE)) source(f)
source("APP/misc/modules/ejecuciones/00_calculos.R")
modo <- commandArgs(trailingOnly=TRUE)
stopifnot(length(modo)==1,modo %in% c("capturar","simular"),!is.null(.ruta_op()))
usuario <- Sys.info()[["effective_user"]]
.autorizar(usuario)
if (modo=="capturar") {
  d <- tryCatch(leer_inventario(usuario),error=function(e) NULL)
  e <- tryCatch(leer_logs_cron(usuario)$eventos,error=function(e) NULL)
  if (!is.null(e)) {
    catalogo <- if(NROW(d)) .catalogo_logs(d)
    if(NROW(d)) catalogo$HUELLA <- attr(d,"huellas")
    e <- .etiquetas_logs(.asociar_logs(e,catalogo))
  }
  r <- tryCatch(leer_procesos(usuario),error=function(e) NULL)
  invisible(.transaccion(function(s) {
    s <- .ingerir(s,d,e,r)
    faltan <- c("Inventario","Journal","Procesos")[vapply(list(d,e,r),is.null,TRUE)]
    for (f in faltan) s$Cobertura <- rbind(s$Cobertura,data.frame(ID=.clave_op(f,Sys.time()),
      FUENTE=f,FECHA=Sys.time(),N=NA_integer_,ESTADO="Error de lectura"))
    s
  }))
  if (any(vapply(list(d,e,r),is.null,TRUE))) stop("Captura parcial. Consulte cobertura.")
} else {
  invisible(.transaccion(function(s) .encolar_op(s)))
  invisible(.transaccion(function(s) .simular_op(s)))
}
