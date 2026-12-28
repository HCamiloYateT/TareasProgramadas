# Directorio preexistente, local, privado y autorizado por infraestructura.
.ruta_op <- function() {
  dir <- Sys.getenv("RACAFE_ESTADO")
  if (!nzchar(dir)) return(NULL)
  dir <- normalizePath(dir,mustWork=TRUE)
  info <- file.info(dir)
  stopifnot(info$isdir, info$uname == Sys.info()[["effective_user"]], bitwAnd(info$mode,63L)==0,
            !startsWith(paste0(dir,"/"),paste0(normalizePath("."),"/")))
  file.path(dir,"operacion.rds")
}
.leer_op <- function() {
  ruta <- .ruta_op()
  if (is.null(ruta) || !file.exists(ruta)) return(list())
  stopifnot(!nzchar(Sys.readlink(ruta)))
  readRDS(ruta)
}
.transaccion <- function(fn) {
  ruta <- .ruta_op()
  stopifnot(!is.null(ruta))
  llave <- paste0(ruta,".lock")
  if (!dir.create(llave,showWarnings=FALSE,mode="0700")) stop("Escritor ocupado")
  on.exit(unlink(llave,recursive=TRUE))
  nuevo <- fn(.leer_op())
  tmp <- tempfile(tmpdir=dirname(ruta))
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(nuevo,tmp,compress=FALSE)
  stopifnot(Sys.chmod(tmp,"0600"),identical(readRDS(tmp),nuevo),file.rename(tmp,ruta),
            identical(.leer_op(),nuevo))
  nuevo
}

.unir_op <- function(a,b,clave) {
  if (!NROW(b)) return(a)
  x <- rbind(a,b)
  x[!duplicated(x[[clave]],fromLast=TRUE),,drop=FALSE]
}

.ingerir <- function(s,d,e,r,ahora=Sys.time()) {
  a <- .auditar(d,e,r,ahora,muestras=s$Muestras)
  s$Reglas <- a$Reglas
  h <- a$Hallazgos
  if (NROW(h)) {
    h$CORTE <- paste(h$ID_HALLAZGO,as.numeric(h$FECHA),h$SEVERIDAD)
    s$Detecciones <- .unir_op(s$Detecciones,h,"CORTE")
    z <- s$Detecciones
    z <- z[order(z$FECHA),]
    z$PRIMERA_DETECCION <- z$FECHA[match(z$ID_HALLAZGO,z$ID_HALLAZGO)]
    z$N_OCURRENCIAS <- as.integer(table(z$ID_HALLAZGO)[z$ID_HALLAZGO])
    z$ULTIMA_DETECCION <- z$FECHA
    z$ESTADO_EVALUACION <- "Detección registrada"
    z$ESTADO_GESTION <- "Nuevo"
    z$RESPONSABLE <- NA_character_
    z$FECHA_OBJETIVO <- as.Date(NA_character_)
    s$Hallazgos <- z[!duplicated(z$ID_HALLAZGO,fromLast=TRUE),]
  }
  cobertura <- function(fuente,fecha,n,estado) {
    fila <- data.frame(ID=paste(fuente,as.numeric(fecha)),FUENTE=fuente,FECHA=fecha,N=n,ESTADO=estado)
    s$Cobertura <<- .unir_op(s$Cobertura,fila,"ID")
  }
  if (!is.null(d)) cobertura("Inventario",ahora,nrow(d),"Disponible")
  if (!is.null(e)) {
    salto <- NROW(s$Eventos)>0 && !any(e$ID_EVENTO %in% s$Eventos$ID_EVENTO)
    cobertura("Journal",ahora,nrow(e),if (salto) "Sin continuidad comprobada" else "Corte disponible")
    if (NROW(e)) {
      b <- e[c("ID_EVENTO","FECHA_HORA","HOST","BOOT_ID","PID","USUARIO","ID_TAREA","TIPO_EVENTO","ESTADO_ASOCIACION")]
      s$Eventos <- .unir_op(s$Eventos,b[!b$ID_EVENTO %in% s$Eventos$ID_EVENTO,],"ID_EVENTO")
    }
  }
  if (!is.null(r)) {
    cobertura("Procesos",r$fecha,nrow(r$procesos),if (r$validado) "Muestra" else "Daemon no validado")
    b <- data.frame(ID=paste(r$servidor,as.numeric(r$fecha)),FECHA=r$fecha,r$recursos,SESIONES=nrow(r$sesiones))
    s$Recursos <- .unir_op(s$Recursos,b,"ID")
    p <- .asociar_ps(r,d,e)
    p <- p[!is.na(p$ID_INSTANCIA),]
    if (nrow(p)) {
      p$ID <- paste(p$SNAPSHOT_ID,p$CLAVE)
      p$ID_INSTANCIA <- paste(r$servidor,p$ID_INSTANCIA)
      b <- p[c("ID","FECHA_CAPTURA","PID","PPID","INICIO","USUARIO","ID_TAREA","ID_INSTANCIA","SEG_INSTANCIA",
               "CPU_PCT_PS","RSS_MIB","HILOS","STAT")]
      s$Muestras <- .unir_op(s$Muestras,b,"ID")
    }
  }
  s
}

.historico <- function(s) {
  e <- s$Eventos
  p <- s$Muestras
  a <- b <- NULL
  if (NROW(e)) a <- data.frame(ID=e$ID_EVENTO,FECHA=e$FECHA_HORA,USUARIO=e$USUARIO,ID_TAREA=e$ID_TAREA,
    ORIGEN="Journal",EVIDENCIA=e$TIPO_EVENTO,RSS_MIB=NA_real_,CPU_MEDIA=NA_real_,SEG_MIN=NA_real_)
  if (NROW(p)) b <- data.frame(ID=p$ID_INSTANCIA,FECHA=p$FECHA_CAPTURA,USUARIO=p$USUARIO,ID_TAREA=p$ID_TAREA,
    ORIGEN="Procesos",EVIDENCIA="Censurada",RSS_MIB=p$RSS_MIB,CPU_MEDIA=p$CPU_PCT_PS,SEG_MIN=p$SEG_INSTANCIA)
  x <- rbind(a,b)
  if (!NROW(x)) return(s$Verificadas)
  if (NROW(x)) {
    if (is.null(x$DURACION)) x$DURACION <- NA_real_
    if (is.null(x$EXIT_CODE)) x$EXIT_CODE <- NA_integer_
    x <- rbind(x,s$Verificadas)
  }
  x
}

.metricas <- function(x) {
  dur <- x$DURACION[x$EVIDENCIA=="Verificada" & is.finite(x$DURACION)]
  cod <- x$EXIT_CODE[x$EVIDENCIA=="Verificada" & !is.na(x$EXIT_CODE)]
  n <- length(unique(x$ID[x$EVIDENCIA %in% c("Censurada","Verificada")]))
  data.frame(Invocaciones=sum(x$EVIDENCIA=="Invocación"),Instancias=n,
    Censuradas=length(setdiff(x$ID[x$EVIDENCIA=="Censurada"],x$ID[x$EVIDENCIA=="Verificada"])),
    Duraciones=length(dur),Mediana=median(dur),P90=unname(quantile(dur,.9)),P95=unname(quantile(dur,.95)),
    Resultados=length(cod),Cobertura=if(n) length(cod)/n else NA_real_,
    Exito=if(length(cod)) mean(cod==0) else NA_real_,
    Pico_MiB=if(any(is.finite(x$RSS_MIB))) max(x$RSS_MIB,na.rm=TRUE) else NA_real_)
}
