function(input, output, session) {
  # Identidad y navegación por sesión ----
  identidad <- .identidad(session$user, session$groups)
  secciones <- .secciones_permitidas(identidad$grupos)
  if (es_admin(identidad$usuario, identidad$grupos)) secciones <- c(secciones, .secciones_admin)
  output$menu_sesion <- bs4Dash::renderMenu(.menu_ui(secciones))
  output$informe_sesion <- shiny::renderUI(.informe_ui(input$menu_principal, secciones))

  output$user <- shiny::renderUI(
    shiny::tags$span(class = "template-user-identidad", stringr::str_to_upper(identidad$usuario)))
  output$groups <- shiny::renderUI(lapply(identidad$grupos, function(grupo) {
    shiny::tags$span(class = "badge badge-secondary", stringr::str_to_upper(grupo))
  }))

  # Filtros comunes y vistas ----
  if (.hay_datos) {
    mes <- shiny::reactive(racafeCore::PrimerDia(shiny::req(input$FT_Mes)))
    if ("consolidado" %in% names(secciones)) .consolidado_server("consolidado", mes)
  }

  # Actualizar: su lógica está por definir ----
  shiny::observeEvent(input$BTN_Actualizar,
    racafeForms::racafeNotify(session, tit_app, "La actualización de datos aún no está disponible."))
}
