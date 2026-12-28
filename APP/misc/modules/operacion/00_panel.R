.titulos_op <- c(Hallazgos="Auditoría y alertas",Historico="Rendimiento e históricos",
                 Solicitudes="Administración de tareas",Avisos="Notificaciones")
.campos_op <- list(
  Hallazgos=c(SEVERIDAD="Severidad",CATEGORIA="Categoría",USUARIO="Usuario",ID_REGLA="Regla",ESTADO_GESTION="Gestión"),
  Historico=c(ID_TAREA="Tarea",USUARIO="Usuario",ORIGEN="Origen",EVIDENCIA="Evidencia"),
  Solicitudes=c(USUARIO="Usuario",ORIGEN="Origen",ESTADO="Estado",ACCION="Acción",SOLICITANTE="Solicitante"),
  Avisos=c(SEVERIDAD="Severidad",ID_REGLA="Regla",CANAL="Canal",DESTINO="Destino",ESTADO="Estado"))
.notas_op <- c(Hallazgos="Última detección conocida. Sin cierre automático ni seguimiento manual. Consulte Ejecuciones y Procesos para ampliar la evidencia.",
  Historico="Muestras parciales. CPU media desde el inicio. RSS observado en MiB. Una desaparición no acredita fin ni éxito.",
  Solicitudes="Solo propuestas. Esta aplicación nunca modifica Cron. Requiere identidad validada y almacenamiento privado.",
  Avisos="Modo simulación. Sin envío real. Suscripciones y destinatarios administrados por infraestructura.")

.operacion_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(shiny::h3(.titulos_op[[id]]),shiny::p(.notas_op[[id]]),shiny::textOutput(ns("estado")),
    racafeForms::racafePanel("Filtros",.selectores(ns,.campos_op[[id]]),
      shiny::fluidRow(shiny::column(4,shiny::dateRangeInput(ns("periodo"),"Periodo",language="es",
          start=Sys.Date()-30,end=Sys.Date())),
        shiny::column(3,racafeForms::racafeInputText("buscar","Buscar",ns=ns)),
        shiny::column(2,racafeForms::racafeButton("limpiar","Limpiar",ns=ns)),
        shiny::column(3,if(id=="Historico") shiny::selectInput(ns("unidad"),"Agrupar por",c("Día","Hora","Mes"))))),
    shiny::uiOutput(ns("formulario")),shiny::uiOutput(ns("indicadores")),
    shiny::fluidRow(shiny::column(6,plotly::plotlyOutput(ns("barras"),height="230px")),
      shiny::column(6,plotly::plotlyOutput(ns("serie"),height="230px"))),
    racafeForms::racafePanel("Detalle filtrado",
      racafeModulos::TablaVancouverUI(ns("tabla"),searchable=FALSE,descargable=FALSE)),
    if(id=="Historico") racafeForms::racafePanel("Observaciones por hora y métricas por tarea",
      plotly::plotlyOutput(ns("mapa"),height="240px"),shiny::tableOutput(ns("ranking"))),
    racafeForms::racafePanel("Cobertura y contexto",shiny::tableOutput(ns("contexto")),shiny::tableOutput(ns("extra"))))
}

.libro_op <- function(id,x,s) {
  filtrar <- function(z) if(NROW(z)) z[z$ID %in% x$ID,]
  hojas <- switch(id,
    Hallazgos=list(Hallazgos=x,Reglas=s$Reglas,Cobertura=s$Cobertura),
    Historico=list(Agregados=.metricas(x),Instancias=x,Cobertura=s$Cobertura,
      Metodologia=data.frame(Nota=.notas_op[[id]])),
    Solicitudes=list(Solicitudes=x,Historial=filtrar(s$Historial)),
    Avisos=list(Avisos=x,Intentos=filtrar(s$Intentos)))
  lapply(Filter(is.data.frame,hojas),.excel_seguro)
}

.operacion_server <- function(id,usuario,estado,corte,revision=NULL) {
  shiny::moduleServer(id,function(input,output,session) {
    ns <- session$ns
    campos <- .campos_op[[id]]
    datos <- shiny::reactive({
      s <- estado()
      x <- if(id=="Historico") .historico(s) else s[[id]]
      if (id=="Solicitudes" && NROW(x)) x <- x[x$USUARIO %in% .perfil_op(session)$usuarios,]
      if (id=="Avisos" && NROW(x)) x <- x[x$DESTINO %in% getOption("racafe.destinos",character()),]
      x
    })
    output$estado <- shiny::renderText({
      s <- estado()
      paste(if(is.null(.ruta_op())) "Sin persistencia · cortes de sesión" else "Archivo privado y cortes de sesión",
            "· Registros disponibles",NROW(datos()),
            if(!NROW(datos())) "· Sin registros disponibles",
            if(id=="Avisos" && !is.null(s$Ultimo)) paste("· Última simulación",.fecha_logs(s$Ultimo)),
            if(id=="Hallazgos") "· Reglas y fuentes al pie")
    })
    shiny::observeEvent(datos(),.llenar(session,input,campos,datos()))
    shiny::observeEvent(input$limpiar,{
      for(k in names(campos)) racafeForms::racafeUpdateSelect(session,k,selected=character())
      shiny::updateTextInput(session,"buscar",value="")
      shiny::updateDateRangeInput(session,"periodo",start=Sys.Date()-30,end=Sys.Date())
    })
    sel <- shiny::reactive({
      x <- datos()
      shiny::req(NROW(x)>0)
      x <- .filtrar_panel(x,input,campos,names(x))
      if(length(input$periodo)==2) {
        f <- as.Date(x$FECHA,tz=.bogota)
        x <- x[which(f>=input$periodo[1] & f<=input$periodo[2]),]
      }
      x[order(x$FECHA,decreasing=TRUE),,drop=FALSE]
    })
    output$indicadores <- shiny::renderUI({
      x <- sel()
      if(!nrow(x)) return(shiny::p("Sin coincidencias para estos filtros"))
      k <- switch(id,Hallazgos=as.list(table(factor(x$SEVERIDAD,levels=.niveles))),
        Historico=as.list(.metricas(x)),as.list(table(x$ESTADO)))
      if(id=="Avisos") k$Reintentos <- sum(pmax(x$INTENTOS-1,0))
      if(id=="Hallazgos") {
        r <- estado()$Reglas
        k$No_evaluables_global <- sum(startsWith(r$EVALUACION,"Sin "))
        k$Evaluadas_global <- sum(r$ACTIVA & !startsWith(r$EVALUACION,"Sin "))
      }
      k <- c(list(Filtrados=nrow(x)),k)
      do.call(racafeForms::racafeInfoGrid,c(lapply(names(k),function(n)
        racafeForms::racafeInfoItem(n,if(is.na(k[[n]])) "N/D" else as.character(round(k[[n]],3)))),list(columns=4L)))
    })
    grafica <- function(v,clave) {
      t <- table(v)
      shiny::req(length(t)>0)
      .barras_panel(names(t),as.numeric(t),ns(clave))
    }
    output$barras <- plotly::renderPlotly(grafica(sel()[[switch(id,Hallazgos="CATEGORIA",
      Historico="EVIDENCIA","ESTADO")]],"barras"))
    output$serie <- plotly::renderPlotly({
      formato <- if(identical(input$unidad,"Hora")) "%F %H" else if(identical(input$unidad,"Mes")) "%Y-%m" else "%F"
      grafica(format(sel()$FECHA,formato,tz=.bogota),"serie")
    })
    output$ranking <- shiny::renderTable({
      x <- sel()
      if(id=="Historico" && nrow(x)) {
        grupos <- split(x,ifelse(is.na(x$ID_TAREA),"Sin asociación",x$ID_TAREA))
        do.call(rbind,lapply(names(grupos),function(k) data.frame(Tarea=k,.metricas(grupos[[k]]))))
      }
    })
    output$mapa <- plotly::renderPlotly({
      x <- sel()
      shiny::req(id=="Historico",nrow(x)>0)
      t <- table(format(x$FECHA,"%F",tz=.bogota),format(x$FECHA,"%H",tz=.bogota))
      plotly::plot_ly(x=colnames(t),y=rownames(t),z=unclass(t),type="heatmap",colors="Blues")
    })
    output$contexto <- shiny::renderTable({
      s <- estado()
      switch(id,Hallazgos=s$Reglas[c("ID_REGLA","DESCRIPCION","EVALUACION","PARAMETRO")],
        Historico=tail(s$Recursos[setdiff(names(s$Recursos),"ID")],10),Avisos={
          u <- .suscripciones()
          if(nrow(u)) u[u$DESTINO %in% getOption("racafe.destinos",character()),c("ID","CANAL","FRECUENCIA","ACTIVA")]
        })
    })
    output$extra <- shiny::renderTable({
      if(id=="Hallazgos") as.data.frame.matrix(table(sel()$CATEGORIA,sel()$SEVERIDAD))
      else if(id=="Historico") tail(estado()$Cobertura[setdiff(names(estado()$Cobertura),"ID")],10)
    },rownames=TRUE)
    tabla <- shiny::reactive({
      x <- sel()
      z <- x[c("FECHA",names(campos),intersect("EVIDENCIA_SANITIZADA",names(x)))]
      z$FECHA <- .fecha_logs(z$FECHA)
      z$Detalle <- vapply(seq_len(nrow(x)),function(i) .clave_op(x[i,]),"")
      z
    })
    racafeModulos::TablaVancouverServer("tabla",tabla,col_specs=list(Detalle=list(cell=.boton_detalle(ns,"Consultar"))),
      searchable=FALSE,descargable=FALSE,tabla_fn=.tabla_roja)
    elegido <- shiny::reactiveVal()
    shiny::observeEvent(input$detalle,{
      x <- sel()[match(input$detalle,tabla()$Detalle),]
      shiny::req(!is.na(x$FECHA))
      elegido(x)
      s <- estado()
      y <- switch(id,Solicitudes=s$Historial,Avisos=s$Intentos,Historico=sel(),Hallazgos=s$Detecciones)
      if(NROW(y)) y <- if(id=="Hallazgos") y[y$ID_HALLAZGO==x$ID_HALLAZGO,] else y[y$ID==x$ID,]
      shiny::showModal(shiny::modalDialog(title=.titulos_op[[id]],.ficha(x),shiny::p(.notas_op[[id]]),
        if(NROW(y)) shiny::tags$pre(paste(.fecha_logs(tail(y$FECHA,10)),tail(y$ESTADO,10),collapse="\n")),
        if(id=="Solicitudes" && length(.pasos_op[[x$ESTADO]])) shiny::tagList(
          shiny::selectInput(ns("paso"),"Transición",.pasos_op[[x$ESTADO]]),
          shiny::textInput(ns("nota"),"Evidencia de revisión"),shiny::actionButton(ns("avanzar"),"Registrar")),
        easyClose=TRUE,size="l"))
    })
    if(id=="Solicitudes") .formulario_op(input,output,session,corte,elegido,usuario,revision)
    function(file) {
      .autorizar(usuario)
      writexl::write_xlsx(.libro_op(id,sel(),estado()),file)
    }
  })
}
