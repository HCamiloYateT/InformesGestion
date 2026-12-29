# Panel derecho: filtros y acciones del proyecto ----
controlbar <- bs4Dash::bs4DashControlbar(id = "controlbar", skin = "light", pinned = NULL, overlay = FALSE,
  width = "450px",
  bs4Dash::controlbarMenu(id = "controlbarMenu", type = "tabs",
    bs4Dash::controlbarItem("Filtros", shiny::p("Sin filtros disponibles.")),
    bs4Dash::controlbarItem("Acciones", shiny::p("Sin acciones disponibles."))))
