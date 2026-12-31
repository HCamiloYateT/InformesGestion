# Solo se construye la vista solicitada si pertenece a la sesión ----
.informe_ui <- function(id, secciones) {
  if (!length(secciones)) return(shiny::p("Sus grupos no tienen informes asignados."))
  if (!length(id) || !nzchar(id)) id <- names(secciones)[1]
  if (!id %in% names(secciones)) return(shiny::p("Informe no autorizado."))
  if (id %in% names(.secciones_admin)) return(.admin_ui(id))
  if (.hay_datos) return(switch(id, consolidado = .consolidado_ui(id), arenales = .arenales_ui(id),
                                .trilladora_ui(id)))

  cobertura <- if (id == "consolidado") "Todas las sucursales" else secciones[[id]]
  shiny::tags$main(class = "template-main",
    shiny::h1(secciones[[id]]),
    racafeForms::racafePanel("Informe de gestión de trilladoras",
      racafeForms::racafeInfoGrid(
        racafeForms::racafeInfoItem("Cobertura", cobertura),
        racafeForms::racafeInfoItem("Estado", "Sin datos cargados"))))
}
