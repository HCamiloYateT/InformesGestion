# Recursos corporativos, loader e informe de la sesión ----
body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  # El preloader corporativo reemplaza los círculos y la barra superior de Shiny
  shiny::useBusyIndicators(spinners = FALSE, pulse = FALSE),
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE, triggers = c(actualizar = "BTN_Actualizar"),
    animaciones = list(
      calculando = racafeShiny::racafePreloaderAnimado("general", "Cargando datos"),
      actualizar = racafeShiny::racafePreloaderAnimado("actualizar")
    )),
  .preloader_descarga("BTN_Descargar"),
  shiny::uiOutput("informe_sesion"))
