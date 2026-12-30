function(input, output, session) {
  # Identidad y navegación por sesión ----
  identidad <- .identidad(session$user, session$groups)
  secciones <- .secciones_permitidas(identidad$grupos)
  if (es_admin(identidad$usuario, identidad$grupos)) secciones <- c(secciones, admin = "Admin")
  output$menu_sesion <- bs4Dash::renderMenu(.menu_ui(secciones))
  output$informe_sesion <- shiny::renderUI(.informe_ui(input$menu_principal, secciones))

  output$user <- shiny::renderUI(shiny::tags$span(class = "template-user-identidad", identidad$usuario))
  output$groups <- shiny::renderUI(lapply(identidad$grupos, function(grupo) {
    shiny::tags$span(class = "badge badge-secondary", grupo)
  }))

  # Acciones de presentación ----
  ayuda <- "Seleccione un informe disponible en el menú lateral."
  aviso <- "El prototipo aún no tiene datos para actualizar o descargar."
  shiny::observeEvent(input$BTN_Ayuda, racafeForms::racafeNotify(session, tit_app, ayuda))
  shiny::observeEvent(input$BTN_Actualizar, racafeForms::racafeNotify(session, tit_app, aviso))
  shiny::observeEvent(input$BTN_Descargar, racafeForms::racafeNotify(session, tit_app, aviso))

  avisos <- data.frame(id = "guia", label = "Cómo consultar los informes")
  racafeModulos::MenuHeaderServer("menu_avisos", items_r = avisos, key_cols = "id", badgeStatus_r = "danger",
                                 headerText = "Avisos", modal_size = "m",
                                 modal_titulo_fn = function(sel) avisos$label,
                                 modal_contenido_fn = function(sel) shiny::p(ayuda))
}
