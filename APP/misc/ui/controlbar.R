# Panel derecho: filtros ----
controlbar <- bs4Dash::bs4DashControlbar(id = "controlbar", skin = "light", pinned = NULL, overlay = FALSE,
  width = "450px",
  bs4Dash::controlbarMenu(id = "controlbarMenu", type = "tabs",
    bs4Dash::controlbarItem("Filtros", shiny::p("Sin filtros disponibles."))))
