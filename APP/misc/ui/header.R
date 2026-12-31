# Calendario de meses del año del último cierre, porque el anterior se usa para comparar ----
.mes_analisis <- if (.hay_datos) {
  calendario <- racafeForms::racafeInputMonth("FT_Mes", NULL, value = fecha_ej, max = fecha_ej, width = "110px",
                                              min = racafeCore::PrimerDia(fecha_ej, uni = "year"))
  dependencias <- htmltools::findDependencies(calendario)
  # El campo está en el borde derecho: se abre hacia adentro. Se cierra al elegir el mes
  calendario <- gsub('"autoClose":false', '"autoClose":true,"position":"bottom right"',
                     as.character(htmltools::tagAppendAttributes(calendario, class = "mb-0")), fixed = TRUE)
  # El mes con su abreviatura, no con su número
  calendario <- gsub('"dateFormat":"MM/yyyy"', '"dateFormat":"MMM yyyy"', calendario, fixed = TRUE)
  htmltools::attachDependencies(shiny::HTML(calendario), dependencias)
}

# Encabezado: identidad, botones de actualizar y descargar y mes de análisis ----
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
        `aria-label` = "Actualizar"),
      if (.hay_datos) shiny::tagAppendAttributes(
        racafeForms::racafeButtonDownload("BTN_Descargar", NULL, icon = "circle-down", variant = "ghost", size = "md"),
        title = "Descargar en Excel", `aria-label` = "Descargar en Excel"))),
  # Va fuera de rightUi: las listas dentro del menú de la barra se abren vacías
  if (.hay_datos) shiny::tags$div(class = "ml-auto d-flex align-items-center",
    shiny::tags$label(`for` = "FT_Mes", class = "mb-0 mr-2 text-muted d-none d-md-inline", "Mes de análisis"),
    .mes_analisis,
    # Los botones de solo icono cambian al pasar el cursor; los meses del calendario, no
    shiny::tags$style(shiny::HTML(paste(
      ".rf-btn.rf-btn--ghost:not(.disabled):not(:disabled):hover{background:#6C757D!important;color:#fff!important;}",
      "#FT_Mes{text-align:center;}",
      ".rf-calendar.air-datepicker{--adp-cell-background-color-hover:transparent;",
      "--adp-background-color-hover:transparent;}",
      ".air-datepicker-cell.-month-:not(.-selected-):hover{background:transparent;color:inherit;}",
      ".air-datepicker-cell.-month-.-selected-:hover{background:var(--color-red-secondary)!important;}")))))
# bs4Dash siempre dibuja el botón del panel derecho; se retira porque la app no lo usa
header[[1]] <- htmltools::tagQuery(header[[1]])$find(".navbar-right")$remove()$allTags()
