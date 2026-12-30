# Recursos corporativos, loader e informe de la sesión ----
body <- bs4Dash::bs4DashBody(
  .recursos_compartidos,
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = TRUE, triggers = c(actualizar = "BTN_Actualizar"),
    animaciones = list(
      calculando = racafeShiny::racafePreloaderAnimado("general"),
      actualizar = racafeShiny::racafePreloaderAnimado("actualizar")
    )),
  shiny::uiOutput("informe_sesion"))
