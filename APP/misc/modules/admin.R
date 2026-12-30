# Subsecciones de Admin; el acceso se valida en server.R con es_admin() ----
.admin_ui <- function(id) {
  descripcion <- switch(id,
    admin_superiores = "Marcación por marca, nombre, preparación y defecto del lote.",
    admin_ajustes = "Ajustes por validar antes de aplicarlos al informe.",
    admin_cuentas = "Cuentas de Arenales sin grupo o subgrupo y su valor. Se corrigen en el ERP.")
  shiny::tags$main(class = "template-main",
    shiny::h1(.secciones_admin[[id]]),
    racafeForms::racafePanel("Admin", shiny::p(descripcion), shiny::p("Sin datos cargados.")))
}
