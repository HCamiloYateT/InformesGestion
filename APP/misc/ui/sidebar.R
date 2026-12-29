# Una entrada por informe ----
.opciones <- lapply(names(.secciones), function(id) {
  icono <- if (id == "consolidado") "chart-column" else "industry"
  bs4Dash::bs4SidebarMenuItem(.secciones[[id]], tabName = id, icon = shiny::icon(icono),
                              selected = id == names(.secciones)[1])
})

sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE,
  # Con el sidebar colapsado, el nombre de la opción aparece a la derecha del icono, sin taparlo.
  shiny::tags$script(shiny::HTML(
    '$(function() { $(".main-sidebar").tooltip({selector: "[title]", placement: "right", container: "body",
      boundary: "window", trigger: "hover"}); });')),
  do.call(bs4Dash::bs4SidebarMenu, c(list(id = "menu_principal"), .opciones)))
