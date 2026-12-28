source("tests/calendario.R")
source("tests/procesos.R")
source("tests/ejecuciones.R")
source("APP/misc/modules/inicio/01_modulo.R")
source("APP/misc/compartido/01_paneles.R")
for (f in list.files("APP/misc/modules/operacion",full.names=TRUE)) source(f)
rechaza <- function(expr) inherits(try(force(expr),silent=TRUE),"try-error")
inv <- .reglas(c("@daily","0 0 * * *"))
eventos <- .etiquetas_logs(.asociar_logs(prueba$eventos,catalogo))
t <- snap$fecha
s <- .ingerir(list(),inv,eventos,snap,t)
s2 <- .ingerir(s,inv,eventos,snap,t)
stopifnot(nrow(s$Reglas)==18,sum(s$Hallazgos$ID_REGLA=="A07")==2,
  nrow(s$Eventos)==nrow(s2$Eventos),nrow(s$Muestras)==nrow(s2$Muestras),
  all(s2$Hallazgos$N_OCURRENCIAS==1),!NROW(.auditar(NULL,NULL,NULL)$Hallazgos))
x <- .historico(s)
stopifnot(is.na(.metricas(x)$P95),.metricas(x)$Censuradas>0)
x$EVIDENCIA[1:2] <- "Verificada"
x$DURACION[1:2] <- c(10,20)
stopifnot(.metricas(x)$Mediana==15,is.na(.metricas(x)$Exito))
p <- list(id="ana",usuarios="ana",roles=c("solicitante","aprobador"))
q <- .propuesta(inv,p,"Horario",inv$ID[1],"0 8 * * *","Prueba de horario")
stopifnot(rechaza(.propuesta(inv,NULL,"Horario",inv$ID[1],"@daily","Prueba válida")),
          rechaza(.propuesta(inv,p,"Horario",inv$ID[1],"* * * * *;id","Prueba de horario")),
          rechaza(.propuesta(inv,p,"Eliminar",inv$ID[1],"","Prueba de proceso")))
s <- .crear_op(s,q)
paso <- function(destino,perfil=p,datos=inv) .avanzar_op(s,q$ID,datos,perfil,destino,"Prueba manual")
stopifnot(rechaza(.crear_op(s,q)),rechaza(paso("Aprobada")))
s <- paso("Enviada")
revisor <- modifyList(p,list(id="otro"))
stopifnot(rechaza(paso("En revisión")),paso("En revisión",revisor,inv[1,])$Solicitudes$ESTADO=="Conflicto")
s <- paso("En revisión",revisor)
stopifnot(rechaza(paso("Aprobada")),paso("Aprobada",revisor)$Solicitudes$ESTADO=="Aprobada")
u <- data.frame(ID="u",ACTIVA=TRUE,DESTINO="grupo",CANAL="Simulación",DESDE=t-10,HASTA=t+86400,
  ZONA=.bogota,REGLA="A07",CATEGORIA="*",USUARIO="*",MINIMA="Media",INICIO=0,FIN=24,
  FRECUENCIA="Diaria",VENTANA=60)
stopifnot(!NROW(.encolar_op(s,t,u,character())$Avisos))
s <- .encolar_op(s,t,u,"grupo")
s <- .encolar_op(s,t,u,"grupo")
stopifnot(nrow(s$Avisos)==2)
s <- .simular_op(s,t,u,"grupo",function(x) "Transitorio")
stopifnot(all(.simular_op(s,t+5,u,"grupo")$Avisos$INTENTOS==1),
  all(.simular_op(s,t+60,u,"grupo",function(x) stop("timeout"))$Avisos$ESTADO=="Reconciliar"))
s <- .simular_op(s,t+60,u,"grupo")
stopifnot(all(s$Avisos$ESTADO=="Simulada"))
dir <- tempfile()
dir.create(dir,mode="0700")
Sys.setenv(RACAFE_ESTADO=dir)
invisible(.transaccion(function(previo) s))
stopifnot(identical(s,.leer_op()),rechaza(.transaccion(function(a) .transaccion(identity))))
Sys.unsetenv("RACAFE_ESTADO")
for (id in names(.titulos_op)) {
  stopifnot(nzchar(as.character(.operacion_ui(id))))
  datos <- if(id=="Historico") .historico(s) else s[[id]]
  writexl::write_xlsx(.libro_op(id,datos,s),tempfile(fileext=".xlsx"))
}
shiny::testServer(.operacion_server,args=list(id="Hallazgos",usuario="ana",estado=function() s,corte=function() NULL),{
  session$setInputs(ID_REGLA="A07")
  stopifnot(nrow(sel())==2,nrow(tabla())==2)
  session$setInputs(detalle=tabla()$Detalle[1])
  stopifnot(elegido()$ID_REGLA=="A07")
})

# No reinterpretar una serie de muestras como finalización.
cuatro <- .ingerir(s,inv,eventos,NULL,t+120)
stopifnot(.metricas(.historico(cuatro))$Resultados==0)
e2 <- eventos
e2$ID_EVENTO <- paste0("otro-",seq_len(nrow(e2)))
rotado <- .ingerir(s,NULL,e2,NULL,t+1)
stopifnot(any(rotado$Cobertura$ESTADO=="Sin continuidad comprobada"))
base <- eventos[1:2,]
base$TIPO_EVENTO <- "Fallo de autorización"
base$PID <- "123"
base$USUARIO <- "ana"
base$FECHA_HORA <- t+c(0,2)
stopifnot(sum(.auditar(NULL,base,NULL)$Hallazgos$ID_REGLA=="A02")==1)
base$BOOT_ID[2] <- "nuevo"
stopifnot(sum(.auditar(NULL,base,NULL)$Hallazgos$ID_REGLA=="A02")==2)
silencio <- u
silencio$INICIO <- 13
silencio$FIN <- 17
cola <- .encolar_op(list(Hallazgos=s$Hallazgos),t,silencio,"grupo")
stopifnot(all(.simular_op(cola,t,silencio,"grupo")$Avisos$INTENTOS==0),
          all(.simular_op(cola,t,silencio,character())$Avisos$ESTADO=="Cancelada"))
fallo <- list(Cobertura=data.frame(FUENTE="Journal",ESTADO="Error de lectura",FECHA=t))
u$REGLA <- "Fuente"
stopifnot(nrow(.encolar_op(fallo,t,u,"grupo")$Avisos)==1)
