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
    mes <- shiny::reactive(racafeCore::PrimerDia(as.Date(shiny::req(input$FT_Mes))))

    # Vista abierta; Admin no cuenta. El server de cada una se crea la primera vez que se abre ----
    vista <- shiny::reactive({
      id <- input$menu_principal
      if (!length(id) || !nzchar(id)) id <- names(secciones)[1]
      if (id %in% intersect(names(secciones), names(.secciones))) id
    })
    creadas <- character()
    shiny::observeEvent(vista(), {
      if (vista() %in% creadas) return()
      creadas <<- c(creadas, vista())
      servidor <- switch(vista(), consolidado = .consolidado_server, arenales = .arenales_server, .trilladora_server)
      servidor(vista(), mes)
    })

    # Descarga de la vista abierta ----
    shiny::observe(racafeForms::racafeToggle("BTN_Descargar", !is.null(vista())))
    output$BTN_Descargar <- shiny::downloadHandler(
      filename = function() {
        sprintf("InformeTrilladoras_%s_%s.xlsx", toupper(substr(vista(), 1, 3)), format(Sys.time(), "%Y%m%d_%H%M%S"))
      },
      content = function(file) {
        shiny::req(vista())
        sin_fila <- tryCatch(.descargar_informe(vista(), mes(), file), error = function(e) {
          racafeForms::racafeNotify(session, "No se generó el Excel", type = "error", duration = NULL,
                                    text = paste("Revise la plantilla:", conditionMessage(e)))
          stop(e)
        })
        if (length(sin_fila)) {
          faltan <- paste(sub("|", ": ", sin_fila, fixed = TRUE), collapse = "; ")
          racafeForms::racafeNotify(session, "Excel incompleto", type = "warning", duration = NULL,
                                    text = paste("La plantilla no tiene fila para:", faltan))
        }
      })
  }

  # Actualizar: su lógica está por definir ----
  shiny::observeEvent(input$BTN_Actualizar,
    racafeForms::racafeNotify(session, tit_app, "La actualización de datos aún no está disponible."))
}
