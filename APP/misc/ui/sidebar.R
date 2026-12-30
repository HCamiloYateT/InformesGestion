# Navegación de la sesión ----
.menu_ui <- function(secciones) {
  if (!length(secciones)) return(shiny::tags$p(class = "p-3", "Sin sucursales asignadas"))
  opciones <- lapply(names(secciones), function(id) {
    icono <- switch(id, consolidado = "chart-column", admin = "user-shield", "industry")
    bs4Dash::bs4SidebarMenuItem(secciones[[id]], tabName = id, icon = shiny::icon(icono),
                               selected = id == names(secciones)[1])
  })
  do.call(bs4Dash::bs4SidebarMenu, c(list(id = "menu_principal"), opciones))
}

sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE, collapsed = TRUE,
  # Con el sidebar colapsado, el nombre de la opción aparece a la derecha del icono, sin taparlo.
  shiny::tags$script(shiny::HTML(
    '$(function() { $(".main-sidebar").tooltip({selector: "[title]", placement: "right", container: "body",
      boundary: "window", trigger: "hover"}); });')),
  bs4Dash::sidebarMenuOutput("menu_sesion"))
