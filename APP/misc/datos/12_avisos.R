.suscripciones <- function() getOption("racafe.suscripciones",data.frame())
.encolar_op <- function(s,ahora=Sys.time(),sus=.suscripciones(),permitidos=getOption("racafe.destinos",character())) {
  for (i in seq_len(NROW(sus))) {
    u <- sus[i,]
    if (!isTRUE(u$ACTIVA && u$DESTINO %in% permitidos && u$CANAL=="Simulación" &&
                ahora>=u$DESDE && ahora<u$HASTA && u$ZONA %in% OlsonNames())) next
    h <- s$Hallazgos
    if(NROW(h)) h <- h[c("ID_HALLAZGO","ID_REGLA","CATEGORIA","SEVERIDAD","USUARIO","FECHA")]
    if(NROW(s$Cobertura)) {
      c <- s$Cobertura
      c <- c[order(c$FECHA),]
      c <- c[!duplicated(c$FUENTE,fromLast=TRUE) & c$ESTADO=="Error de lectura",]
      if(nrow(c)) h <- rbind(h,data.frame(ID_HALLAZGO=paste0("Fuente-",c$FUENTE),ID_REGLA="Fuente",
        CATEGORIA="Cobertura",SEVERIDAD="Alta",USUARIO=NA_character_,FECHA=c$FECHA))
    }
    if (!NROW(h)) next
    h <- h[which((u$REGLA=="*" | h$ID_REGLA==u$REGLA) &
        (u$CATEGORIA=="*" | h$CATEGORIA==u$CATEGORIA) & (u$USUARIO=="*" | h$USUARIO==u$USUARIO) &
        match(h$SEVERIDAD,.niveles)>=match(u$MINIMA,.niveles) & h$FECHA>=u$DESDE),]
    for (j in seq_len(nrow(h))) {
      a <- h[j,]
      formato <- switch(u$FRECUENCIA,Diaria="%F",Semanal="%G-%V",Inmediata="%s",stop("Frecuencia inválida"))
      periodo <- format(a$FECHA,formato,tz=u$ZONA)
      if (u$FRECUENCIA=="Inmediata") periodo <- floor(as.numeric(a$FECHA)/max(1,u$VENTANA))
      id <- .clave_op(u$DESTINO,u$CANAL,a$ID_HALLAZGO,a$SEVERIDAD,periodo)
      if (id %in% s$Avisos$ID) next
      mensaje <- paste("OEAPP",a$ID_REGLA,a$SEVERIDAD,substr(a$ID_HALLAZGO,1,12),"Consultar Auditoría")
      s$Avisos <- rbind(s$Avisos,data.frame(ID=id,SUSCRIPCION=u$ID,ID_REGLA=a$ID_REGLA,SEVERIDAD=a$SEVERIDAD,
        FECHA=ahora,POLITICA=.clave_op(as.list(u)),DESTINO=u$DESTINO,CANAL=u$CANAL,PLANTILLA=1L,MENSAJE=as.character(htmltools::htmlEscape(mensaje)),
        ESTADO="Pendiente",INTENTOS=0L,PROXIMO=ahora,RECIBO=NA_character_))
    }
  }
  s
}

.simular_op <- function(s,ahora=Sys.time(),sus=.suscripciones(),permitidos=getOption("racafe.destinos",character()),
                        proveedor=function(x) "Simulada",maximo=getOption("racafe.intentos",4L)) {
  a <- s$Avisos
  for (i in which(a$ESTADO %in% c("Pendiente","Transitorio") & a$PROXIMO<=ahora)) {
    u <- sus[sus$ID %in% a$SUSCRIPCION[i],,drop=FALSE]
    if (!isTRUE(nrow(u)==1 && u$ACTIVA && u$DESTINO %in% permitidos && u$DESTINO==a$DESTINO[i] &&
                u$CANAL=="Simulación" && identical(a$POLITICA[i],.clave_op(as.list(u))) && ahora>=u$DESDE && ahora<u$HASTA)) {
      a$ESTADO[i] <- "Cancelada"
      next
    }
    hora <- as.integer(format(ahora,"%H",tz=u$ZONA))
    if (if (u$INICIO<u$FIN) hora<u$INICIO || hora>=u$FIN else hora<u$INICIO && hora>=u$FIN) next
    a$INTENTOS[i] <- a$INTENTOS[i]+1L
    resultado <- tryCatch(proveedor(a[i,]),error=function(e) "Reconciliar")
    if (!isTRUE(resultado %in% c("Simulada","Transitorio","Definitivo"))) resultado <- "Reconciliar"
    if (resultado=="Transitorio" && a$INTENTOS[i]>=maximo) resultado <- "Definitivo"
    a$ESTADO[i] <- resultado
    a$PROXIMO[i] <- ahora+min(3600,60*2^(a$INTENTOS[i]-1))
    s$Intentos <- rbind(s$Intentos,data.frame(ID=a$ID[i],FECHA=ahora,ESTADO=resultado))
  }
  s$Avisos <- a
  s$Ultimo <- ahora
  s
}
