# Navegación de la sesión ----
# Cada sucursal se identifica con sus tres primeras letras, visibles con el sidebar colapsado
.icono_menu <- function(id) {
  if (id %in% names(.iconos)) return(shiny::icon(.iconos[[id]], class = "fa-fw"))
  shiny::tags$i(`aria-hidden` = "true", shiny::tags$span(toupper(substr(id, 1, 3)),
    style = "font-size: .7rem; font-style: normal; font-weight: 700;"))
}

.menu_ui <- function(secciones) {
  if (!length(secciones)) return(shiny::tags$p(class = "p-3", "Sin sucursales asignadas"))
  opcion <- function(id, constructor) {
    constructor(secciones[[id]], tabName = id, icon = .icono_menu(id), selected = id == names(secciones)[1])
  }
  es_subseccion <- names(secciones) %in% names(.secciones_admin)
  opciones <- lapply(names(secciones)[!es_subseccion], opcion, constructor = bs4Dash::bs4SidebarMenuItem)
  if (any(es_subseccion)) {
    subsecciones <- lapply(names(secciones)[es_subseccion], opcion, constructor = bs4Dash::bs4SidebarMenuSubItem)
    opciones <- c(opciones, list(bs4Dash::bs4SidebarMenuItem("Admin", icon = shiny::icon("user-shield"),
                                                             .list = subsecciones)))
  }
  do.call(bs4Dash::bs4SidebarMenu, c(list(id = "menu_principal"), opciones))
}

sidebar <- bs4Dash::bs4DashSidebar(status = "danger", expandOnHover = FALSE, collapsed = TRUE,
  # Con el sidebar colapsado, el nombre de la opción aparece a la derecha del icono, sin taparlo.
  shiny::tags$script(shiny::HTML(
    '$(function() { $(".main-sidebar").tooltip({selector: "[title]", placement: "right", container: "body",
      boundary: "window", trigger: "hover"}); });')),
  # AdminLTE abre el sidebar colapsado si la ventana inicia angosta y luego se agranda; sin esta marca no lo hace
  shiny::tags$script(shiny::HTML(
    '$(document).on("collapsed.lte.pushmenu", function() { $("body").removeClass("sidebar-closed"); });')),
  bs4Dash::sidebarMenuOutput("menu_sesion"))
