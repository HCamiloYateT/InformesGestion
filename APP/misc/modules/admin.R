# Vista exclusiva de administradores; el acceso se valida en server.R con es_admin() ----
.admin_ui <- function() {
  shiny::tags$main(class = "template-main",
    shiny::h1("Admin"),
    racafeForms::racafePanel("Administración", shiny::p("Sin opciones disponibles.")))
}
