function(input, output, session) {
  # Estado de cada sesión ----
  usuario <- shiny::reactive({
    user <- session$user
    if (is.null(user) || !length(user) || is.na(user[[1]]) || !nzchar(trimws(user[[1]]))) return("INVITADO")
    stringr::str_to_upper(trimws(as.character(user[[1]])))
  })
  grupos <- shiny::reactive(.template_groups(session$groups))
  # Identidad del encabezado: usuario como texto y un badge por cada grupo ----
  output$user <- shiny::renderUI(shiny::tags$span(class = "template-user-identidad", usuario()))
  output$groups <- shiny::renderUI(lapply(grupos(), function(grupo) {
    shiny::tags$span(class = "badge badge-secondary", grupo)
  }))

  # Acciones de presentación ----
  ayuda <- "Seleccione el consolidado o una sucursal en el menú lateral."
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
