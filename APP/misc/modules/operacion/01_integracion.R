.formulario_op <- function(input,output,session,corte,elegido,usuario,revision) {
  ns <- session$ns
  borrador <- shiny::reactiveVal()
  output$formulario <- shiny::renderUI({
    p <- .perfil_op(session)
    if(is.null(p) || is.null(.ruta_op())) return(shiny::p("Gestión deshabilitada por falta de autorización o almacenamiento"))
    shiny::req("solicitante" %in% p$roles)
    d <- corte()$datos
    d <- d[d$USUARIO %in% p$usuarios & d$USUARIO!="root" & d$TIPO_ORIGEN=="Usuario",]
    racafeForms::racafePanel("Propuesta",
      shiny::fluidRow(shiny::column(4,shiny::selectInput(ns("accion"),"Acción",.acciones_op)),
        shiny::column(4,shiny::selectInput(ns("tarea"),"Tarea",setNames(d$ID,d$DESCRIPCION))),
        shiny::column(4,shiny::textInput(ns("valor"),"Horario o descripción"))),
      shiny::textInput(ns("motivo"),"Justificación"),
      shiny::checkboxInput(ns("confirmar"),"Confirmo la solicitud de eliminación o deshabilitación"),
      racafeForms::racafeButton("previa","Revisar propuesta",ns=ns))
  })
  proteger <- function(fn) tryCatch({
    .autorizar(usuario)
    p <- .perfil_op(session)
    stopifnot(!is.null(p),!is.null(.ruta_op()),!corte()$fallo)
    fn(p)
  },error=function(e) shiny::showNotification("Operación rechazada. Verifique permisos, datos, versión y estado.",type="error"))
  generar <- function(p,d) .propuesta(d,p,input$accion,input$tarea,input$valor,input$motivo,input$confirmar)
  shiny::observeEvent(input$previa,proteger(function(p) {
    x <- generar(p,corte()$datos)
    borrador(x)
    shiny::showModal(shiny::modalDialog(title="Antes y después",.ficha(x),
      shiny::actionButton(ns("crear"),"Guardar borrador"),easyClose=TRUE))
  }))
  guardar <- function(fn) proteger(function(p) {
    d <- leer_inventario(usuario)
    .transaccion(function(s) fn(s,p,d))
    revision(revision()+1L)
    shiny::removeModal()
    shiny::showNotification("Registro actualizado")
  })
  shiny::observeEvent(input$crear,guardar(function(s,p,d) {
    x <- generar(p,d)
    stopifnot(identical(x$ID,borrador()$ID))
    .crear_op(s,x)
  }))
  shiny::observeEvent(input$avanzar,guardar(function(s,p,d)
    .avanzar_op(s,elegido()$ID,d,p,input$paso,input$nota)))
}

.operaciones <- function(usuario,corte,eventos,menu) {
  revision <- shiny::reactiveVal(0L)
  estado <- shiny::reactive({
    revision()
    shiny::req(menu() %in% names(.titulos_op))
    tryCatch({
      .autorizar(usuario)
      shiny::invalidateLater(60000)
      s <- .leer_op()
      if(menu() %in% c("Solicitudes","Avisos")) return(s)
      c <- corte()
      r <- .cache_ps$corte()
      if(!is.null(.cache_ps$error())) r <- NULL
      .ingerir(s,if(!c$fallo) c$datos,eventos(),r,if(length(c$fecha)) c$fecha else Sys.time())
    },error=function(e) shiny::validate(shiny::need(FALSE,"No se pudo validar el acceso o leer el corte operativo.")))
  })
  lapply(setNames(names(.titulos_op),names(.titulos_op)),function(k)
    .operacion_server(k,usuario,estado,corte,revision))
}
