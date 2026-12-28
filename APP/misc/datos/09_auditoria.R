.clave_op <- function(...) digest::digest(list(...), algo = "sha256")
.niveles <- c("Informativa", "Baja", "Media", "Alta", "Crítica")

.reglas_op <- function() {
  d <- data.frame(ID_REGLA = sprintf("A%02d", 1:18), VERSION_REGLA = 1L,
    CATEGORIA = rep(c("Acceso","Configuración","Planificación","Procesos","Observabilidad",
                      "Inventario","Recursos"), c(3,3,2,2,4,2,2)),
    SEVERIDAD = .niveles[c(4,4,4,4,4,5,3,3,4,3,3,3,3,1,2,1,3,3)],
    FUENTE = rep(c("Journal","Inventario","Calendario","Procesos","Inventario","Journal","Inventario",
                   "Procesos"), c(3,4,1,2,2,2,2,2)),
    DESCRIPCION = c("Contraseña vencida","Fallo de autorización","Límite de sesiones",
      "Configuración inválida","Archivo ausente","Permisos amplios","Programación duplicada",
      "Concentración prevista por minuto","Instancias solapadas","Duración sobre umbral",
      "Log compartido","Sin log declarado","Ventana disponible corta","Invocaciones sin CMDEND en el corte",
      "Falta descripción o ID","Rutas de R distintas","Conteo de sesiones elevado","Zombi de Cron"),
    RECOMENDACION = paste("Revisar con el responsable de", rep(c("accesos","programaciones","operación",
      "registros","inventario","servidor"), c(3,5,2,4,2,2))), ACTIVA = TRUE)
  getOption("racafe.reglas", identity)(d)
}

.auditar <- function(d, e, r, ahora = Sys.time(), reglas = .reglas_op(), muestras = NULL) {
  registros <- list()
  reglas$EVALUACION <- "Sin fuente"
  umbral <- getOption("racafe.inicios", 10)
  sesiones <- getOption("racafe.sesiones", 20)
  horas <- getOption("racafe.horas", 24)
  reglas$PARAMETRO <- NA_real_
  reglas$PARAMETRO[c(8,10,13,17)] <- c(umbral,.umbral_ps(NA_character_)[1],horas,sesiones)
  agregar <- function(i, entidad, usuario = NA_character_, tarea = NA_character_, fecha = ahora,
                      evidencia = reglas$DESCRIPCION[i]) {
    if (!length(entidad) || !reglas$ACTIVA[i]) return()
    x <- reglas[rep(i,length(entidad)), c("ID_REGLA","VERSION_REGLA","CATEGORIA","SEVERIDAD","FUENTE","RECOMENDACION")]
    x$ID_ENTIDAD <- vapply(as.character(entidad), .clave_op, "")
    x$ID_HALLAZGO <- paste(x$ID_REGLA,x$ID_ENTIDAD,sep="-")
    x$ID_TAREA <- tarea
    x$USUARIO <- usuario
    x$FECHA <- fecha
    x$EVIDENCIA_SANITIZADA <- evidencia
    registros[[length(registros)+1]] <<- x
  }
  if (!is.null(d)) {
    reglas$EVALUACION[reglas$FUENTE=="Inventario"] <- "Evaluada"
    tarea <- function(i, ok) {
      j <- which(ok)
      agregar(i,d$ID[j],d$USUARIO[j],d$ID[j])
    }
    tarea(4,!d$VALIDA)
    riesgo <- attr(d,"riesgo")
    if (is.null(riesgo)) riesgo <- grepl("\\b(chmod|chown)\\s+(-R\\b|777\\b|a\\+rwx)",d$COMANDO,perl=TRUE)
    tarea(6,riesgo)
    if (any(grepl("^\\[", d$COMANDO))) reglas$EVALUACION[6] <- "Parcial por redacción"
    expr <- trimws(gsub(" +"," ",d$EXPRESION_CRON))
    macro <- expr %in% names(.macros)
    expr[macro] <- .macros[expr[macro]]
    duplicada <- function(x) duplicated(x) | duplicated(x,fromLast=TRUE)
    expr <- vapply(expr,.calendario_equivalente,"",USE.NAMES=FALSE)
    huellas <- attr(d,"huellas")
    if(is.null(huellas)) huellas <- .huella_cmd(ifelse(startsWith(d$COMANDO,"["),NA,d$COMANDO))
    tarea(7,d$HABILITADA & d$VALIDA & !is.na(huellas) &
      duplicada(paste(d$USUARIO,huellas,expr,d$ZONA,d$HABILITADA)))
    log <- gsub("/+","/",d$LOG)
    tarea(11,nzchar(log) & !grepl("^\\[",log) & duplicada(log))
    tarea(12,!nzchar(log))
    tarea(15,d$DESCRIPCION=="Sin descripción" | !nzchar(d$ID_CRONR))
    rutas <- unique(d$EJECUTABLE[grepl("(^|/)R(script)?$",d$EJECUTABLE)])
    if (length(rutas)>1) agregar(16,"R",evidencia="Rutas distintas, versiones sin verificar")
    inicio <- as.POSIXct(format(ahora,"%Y-%m-%d 00:00:00",tz=.bogota),tz=.bogota)
    cal <- tryCatch(proyectar_cron(d,inicio,inicio+86400),error=function(e) NULL)
    if (!is.null(cal)) {
      reglas$EVALUACION[8] <- "Hoy · exactas"
      t <- table(format(cal$ocurrencias$FECHA_HORA_PREVISTA,"%F %H:%M",tz=.bogota))
      t <- t[t>=umbral]
      agregar(8,names(t),evidencia=paste(names(t),as.numeric(t),"inicios previstos"))
    }
  }
  reglas$EVALUACION[5] <- "Sin verificación autorizada"
  if (NROW(e)) {
    reglas$EVALUACION[c(1:3,13,14)] <- "Evaluada"
    for (i in 1:3) {
      z <- e[e$TIPO_EVENTO %in% .tipos_logs[c(5,3,4)[i]],]
      if (i==1) z <- z[!is.na(z$USUARIO) & !z$USUARIO %in% c("Desconocido","Sin identificar","No identificado"),]
      if (!nrow(z)) next
      z <- z[order(z$FECHA_HORA),]
      k <- paste(z$HOST,z$BOOT_ID,z$PID,z$USUARIO)
      k[!complete.cases(z[c("HOST","BOOT_ID","PID","USUARIO")])] <- z$ID_EVENTO[!complete.cases(z[c("HOST","BOOT_ID","PID","USUARIO")])]
      for (j in split(seq_len(nrow(z)),k)) {
        a <- j[c(TRUE,diff(as.numeric(z$FECHA_HORA[j]))>5)]
        agregar(i,z$ID_EVENTO[a],z$USUARIO[a],fecha=z$FECHA_HORA[a])
      }
    }
    if (diff(range(as.numeric(e$FECHA_HORA)))<3600*horas) agregar(13,"journal")
    if (any(e$TIPO_EVENTO=="Invocación") && !any(e$TIPO_EVENTO=="Finalización registrada")) agregar(14,"CMD")
  }
  if (!is.null(r)) {
    reglas$EVALUACION[17] <- "Solo conteo"
    t <- table(r$sesiones$USUARIO)
    agregar(17,names(t)[t>=sesiones],names(t)[t>=sesiones],fecha=r$fecha)
    if (isTRUE(r$validado)) {
      reglas$EVALUACION[c(9,10,18)] <- c("Solo identificadas","Umbral provisional","Solo zombis")
      p <- .asociar_ps(r,d,e)
      if (NROW(muestras)) {
        recientes <- as.numeric(r$fecha)-as.numeric(muestras$FECHA_CAPTURA)
        for (j in which(p$CPU_ALTA & !is.na(p$ID_INSTANCIA))) {
          previa <- muestras[which(muestras$PID==p$PID[j] & muestras$INICIO==p$INICIO[j] &
            muestras$ID_INSTANCIA==paste(r$servidor,p$ID_INSTANCIA[j]) & recientes>0 & recientes<=180),]
          if (nrow(previa)<2) next
          previa <- previa[order(previa$FECHA_CAPTURA),]
          tiempos <- as.numeric(c(previa$FECHA_CAPTURA,r$fecha))
          if(diff(range(tiempos))>=120 && max(diff(tiempos))<=90 &&
             all(previa$CPU_PCT_PS>=.umbral_ps(p$ID_TAREA[j])["cpu"])) {
            agregar(18,paste("CPU",p$CLAVE[j]),p$USUARIO[j],p$ID_TAREA[j],r$fecha,
                    "Media de CPU elevada en muestras durante al menos 120 s")
            reglas$EVALUACION[18] <- "Zombis y CPU media repetida"
          }
        }
      }
      for (i in c(9,10,18)) {
        z <- p[which(!is.na(p$ID_INSTANCIA) & p[[c("SOLAPADA","EXCEDIDA","ZOMBI")[match(i,c(9,10,18))]]]),]
        k <- if (i==9) z$ID_TAREA else if (i==10) z$ID_INSTANCIA else z$CLAVE
        j <- !duplicated(k)
        agregar(i,k[j],z$USUARIO[j],z$ID_TAREA[j],r$fecha)
      }
    }
  }
  reglas$EVALUACION[!reglas$ACTIVA] <- "Desactivada"
  list(Hallazgos=do.call(rbind,registros),Reglas=reglas)
}

.calendario_equivalente <- function(expr) {
  p <- strsplit(expr," ",fixed=TRUE)[[1]]
  if(length(p)!=5L) return(expr)
  tryCatch(.clave_op(.campo(p[1],0,59),.campo(p[2],0,23),.campo(p[3],1,31),
    .campo(p[4],1,12,toupper(month.abb)),sort(unique(.campo(p[5],0,7,
      c("SUN","MON","TUE","WED","THU","FRI","SAT")) %% 7)),
    any(startsWith(p[c(3,5)],"*"))),error=function(e) expr)
}
