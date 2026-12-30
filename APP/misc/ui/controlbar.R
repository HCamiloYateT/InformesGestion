# Panel derecho: filtros ----
controlbar <- bs4Dash::bs4DashControlbar(id = "controlbar", skin = "light", pinned = NULL, overlay = FALSE,
  width = "450px",
  bs4Dash::controlbarMenu(id = "controlbarMenu", type = "tabs",
    bs4Dash::controlbarItem("Filtros", if (.hay_datos) shiny::tagList(
      # Solo el año del último cierre: el anterior se usa para comparar
      racafeForms::racafeInputMonth("FT_Mes", "Mes de análisis", value = fecha_ej, max = fecha_ej,
                                    min = racafeCore::PrimerDia(fecha_ej, uni = "year")),
      racafeForms::racafeInputRadio("FT_Periodo", "Periodo", choices = c("Acumulado", "Mensual"),
                                    selected = "Acumulado")) else shiny::p("Sin filtros disponibles."))))
