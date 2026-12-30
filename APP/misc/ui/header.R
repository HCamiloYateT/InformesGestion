# Encabezado: identidad, botón de actualizar y mes de análisis ----
header <- bs4Dash::bs4DashNavbar(status = "white", border = FALSE,
  # Solo el logo enlaza al portal; dashboardBrand() enlazaría también el título.
  title = shiny::tags$div(class = "brand-link template-brand",
    shiny::tags$a(href = url_portal, target = "_blank",
      shiny::tags$img(src = paste0(.url_compartido, "/img/logo2.png"), alt = "Portal de analítica")),
    shiny::tags$span(class = "brand-text", tit_app)),
  leftUi = shiny::tags$li(class = "dropdown template-user",
    shiny::uiOutput("user", inline = TRUE),
    shiny::tags$span(class = "template-user-separador", `aria-hidden` = "true", "|"),
    shiny::uiOutput("groups", inline = TRUE),
    shiny::tags$div(class = "template-acciones",
      shiny::tagAppendAttributes(
        racafeForms::racafeButton("BTN_Actualizar", NULL, icon = "sync", variant = "ghost", size = "md",
                                  title = "Actualizar"),
        `aria-label` = "Actualizar"))),
  # Va fuera de rightUi: las listas dentro del menú de la barra se abren vacías
  if (.hay_datos) shiny::tags$div(class = "ml-auto d-flex align-items-center",
    shiny::tags$label(`for` = "FT_Mes", class = "mb-0 mr-2 text-muted d-none d-md-inline", "Mes de análisis"),
    htmltools::tagAppendAttributes(class = "mb-0",
      racafeForms::racafeInputSelect("FT_Mes", NULL, choices = .meses_analisis(fecha_ej), search = FALSE,
                                     empty = FALSE, uppercase = FALSE, size = 12, width = "160px"))))
# bs4Dash siempre dibuja el botón del panel derecho; se retira porque la app no lo usa
header[[1]] <- htmltools::tagQuery(header[[1]])$find(".navbar-right")$remove()$allTags()
