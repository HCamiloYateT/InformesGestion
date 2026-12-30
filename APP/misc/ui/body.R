# Solo se construye la vista solicitada si pertenece a la sesión ----
.informe_ui <- function(id, secciones) {
  if (!length(secciones)) return(shiny::p("Sus grupos no tienen informes asignados."))
  if (!length(id) || !nzchar(id)) id <- names(secciones)[1]
  if (!id %in% names(secciones)) return(shiny::p("Informe no autorizado."))

  cobertura <- if (id == "consolidado") "Todas las sucursales" else secciones[[id]]
  shiny::tags$main(class = "template-main",
    shiny::h1(secciones[[id]]),
    racafeForms::racafePanel("Informe de gestión de trilladoras",
      racafeForms::racafeInfoGrid(
        racafeForms::racafeInfoItem("Cobertura", cobertura),
        racafeForms::racafeInfoItem("Estado", "Sin datos cargados"))))
}

body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE, triggers = c(actualizar = "BTN_Actualizar"),
    animaciones = list(
      calculando = racafeShiny::racafePreloaderAnimado("general"),
      actualizar = racafeShiny::racafePreloaderAnimado("actualizar")
    )),
  shiny::uiOutput("informe_sesion"))
