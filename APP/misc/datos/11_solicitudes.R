.acciones_op <- c("Nueva","Horario","Metadatos","Habilitar","Deshabilitar","Eliminar")
.pasos_op <- list(Borrador="Enviada",Enviada="En revisión","En revisión"=c("Aprobada","Rechazada"),
  Aprobada="Pendiente manual","Pendiente manual"="Aplicada sin verificar",
  "Aplicada sin verificar"=c("Verificada","Fallida","Revertida"),Fallida="Revertida")

.perfil_op <- function(session) {
  validar <- getOption("racafe.identidad")
  if (!is.function(validar)) return(NULL)
  p <- validar(session)
  if (!is.list(p) || !isTRUE(p$autenticada) || !identical(p$id,session$user) ||
      !isTRUE(p$id %in% .autorizados)) return(NULL)
  p
}

.version_op <- function(d) {
  .clave_op(attr(d,"revision"),unclass(d[c("ID","HABILITADA","EXPRESION_CRON","DESCRIPCION","USUARIO","TIPO_ORIGEN")]))
}
.propuesta <- function(d,p,accion,id,valor,motivo,confirmar=FALSE,ahora=Sys.time()) {
  stopifnot("solicitante" %in% p$roles, isTRUE(accion %in% .acciones_op),is.data.frame(d),
            isTRUE(nchar(trimws(motivo))>=8),isTRUE(nchar(motivo)<=500),
            isTRUE(nchar(valor)<=200),!grepl("[[:cntrl:]]",paste(valor,motivo)),
            !accion %in% c("Eliminar","Deshabilitar") || isTRUE(confirmar))
  nueva <- accion=="Nueva"
  if (nueva) {
    id <- NA_character_
    usuario <- p$id
    antes <- "Sin tarea"
    stopifnot(usuario %in% p$usuarios)
  } else {
    x <- d[d$ID %in% id,,drop=FALSE]
    stopifnot(nrow(x)==1L,length(id)==1L,x$USUARIO %in% p$usuarios,x$USUARIO!="root",x$TIPO_ORIGEN=="Usuario")
    usuario <- x$USUARIO
    antes <- switch(accion,Horario=x$EXPRESION_CRON,Metadatos=x$DESCRIPCION,as.character(x$HABILITADA))
  }
  proxima <- NA_character_
  coincidencias <- NA_integer_
  if (accion=="Horario") {
    stopifnot(grepl("^[a-zA-Z0-9@*,/ -]+$",valor))
    proxima <- .horario(valor,ahora,x$ZONA)$fecha
    escenario <- d
    escenario$EXPRESION_CRON[d$ID==id] <- valor
    o <- tryCatch(proyectar_cron(escenario,ahora,ahora+86400)$ocurrencias,error=function(e) NULL)
    if (NROW(o) && any(o$ID_TAREA==id)) {
      minutos <- o$FECHA_HORA_PREVISTA[o$ID_TAREA==id]
      coincidencias <- sum(o$ID_TAREA!=id & o$FECHA_HORA_PREVISTA %in% minutos)
    }
  } else if (accion %in% c("Nueva","Metadatos")) {
    stopifnot(nchar(trimws(valor))>2,grepl("^[[:alnum:] áéíóúÁÉÍÓÚñÑ.,_-]+$",valor))
  } else valor <- accion
  version <- .version_op(d)
  data.frame(ID=.clave_op(p$id,accion,id,valor,version,motivo),ACCION=accion,ID_TAREA=id,USUARIO=usuario,
    ORIGEN=if(nueva) "Revisión manual" else "Usuario",VERSION=version,ANTES=antes,PROPUESTA=.limpiar(valor),
    PROXIMA=proxima,COINCIDENCIAS_24H=coincidencias,MOTIVO=.limpiar(motivo),SOLICITANTE=p$id,APROBADOR=NA_character_,FECHA=ahora,ESTADO="Borrador")
}

.registrar_op <- function(s,x,actor,nota,ahora=Sys.time()) {
  s$Solicitudes <- .unir_op(s$Solicitudes,x,"ID")
  s$Historial <- rbind(s$Historial,data.frame(ID=x$ID,FECHA=ahora,ACTOR=actor,ESTADO=x$ESTADO,NOTA=.limpiar(nota)))
  s
}
.crear_op <- function(s,x) {
  stopifnot(!x$ID %in% s$Solicitudes$ID)
  .registrar_op(s,x,x$SOLICITANTE,x$MOTIVO)
}
.avanzar_op <- function(s,id,d,p,destino,nota) {
  x <- s$Solicitudes[s$Solicitudes$ID %in% id,]
  stopifnot(nrow(x)==1L,x$USUARIO %in% p$usuarios,isTRUE(destino %in% .pasos_op[[x$ESTADO]]),
            isTRUE(nchar(trimws(nota))>=5),isTRUE(nchar(nota)<=300),is.data.frame(d))
  if (destino=="Enviada") stopifnot(p$id==x$SOLICITANTE,"solicitante" %in% p$roles)
  else {
    rol <- if (destino %in% c("En revisión","Aprobada","Rechazada")) "aprobador" else "operador"
    stopifnot(rol %in% p$roles,p$id!=x$SOLICITANTE)
  }
  if (x$ESTADO %in% c("Borrador","Enviada","En revisión","Aprobada")) {
    if (!identical(.version_op(d),x$VERSION)) destino <- "Conflicto"
    else if (x$ACCION=="Horario") .horario(x$PROPUESTA,Sys.time(),d$ZONA[match(x$ID_TAREA,d$ID)])
  } else {
    verificar <- getOption("racafe.verificar.manual")
    stopifnot(is.function(verificar),isTRUE(verificar(x,d,destino,nota)))
  }
  if (destino %in% c("Aprobada","Rechazada")) x$APROBADOR <- p$id
  x$ESTADO <- destino
  .registrar_op(s,x,p$id,nota)
}
