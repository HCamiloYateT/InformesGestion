# Vistas de gestión ----
.vistas <- lapply(names(.secciones), function(id) {
  bs4Dash::bs4TabItem(tabName = id, shiny::tags$main(class = "template-main",
    shiny::h1(.secciones[[id]]),
    racafeForms::racafePanel("Informe de gestión de trilladoras",
      racafeForms::racafeInfoGrid(
        racafeForms::racafeInfoItem("Cobertura", if (id == "consolidado") "Todas las sucursales" else .secciones[[id]]),
        racafeForms::racafeInfoItem("Estado", "Sin datos cargados")))))
})

body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE, triggers = c(actualizar = "BTN_Actualizar")),
  do.call(bs4Dash::bs4TabItems, .vistas))
