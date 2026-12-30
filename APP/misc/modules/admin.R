# Vista exclusiva de administradores; el acceso se valida en server.R con es_admin() ----
.admin_ui <- function() {
  subseccion <- function(titulo, descripcion) {
    shiny::tabPanel(titulo, racafeForms::racafePanel(titulo, shiny::p(descripcion), shiny::p("Sin datos cargados.")))
  }
  shiny::tags$main(class = "template-main",
    shiny::h1("Admin"),
    racafeForms::racafeTabs(id = "admin_subseccion", engine = "bs4dash",
      subseccion("Preparaciones superiores",
                 "Marcación por marca, nombre, preparación y defecto del lote."),
      subseccion("Ajustes manuales", "Ajustes por validar antes de aplicarlos al informe."),
      subseccion("Cuentas sin clasificar",
                 "Cuentas de Arenales sin grupo o subgrupo y su valor. Se corrigen en el ERP.")))
}
