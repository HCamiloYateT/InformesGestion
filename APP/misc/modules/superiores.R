# Detalle de preparaciones superiores: combinaciones despachadas y su marca ----

# Datos ----
## Sacos por marca, nombre comercial, preparación y defecto. Sin marca en Admin no cuentan como superiores
.detalle_superiores <- function(periodo, sucursal) {
  datos <- as.data.frame(.universo(despachos_superiores, periodo, sucursal))
  if (!nrow(datos)) return(NULL)
  columnas <- c("MrcNom", "MCNom", "NomPre", "DefNom")
  datos[columnas] <- lapply(datos[columnas], function(x) ifelse(is.na(x) | !nzchar(trimws(x)), "\u2014", trimws(x)))
  datos$Tipo <- ifelse(is.na(datos$Superior), "Sin marcar", ifelse(datos$Superior == 1, "Superior", "Estándar"))
  datos <- stats::aggregate(list(Kilos = datos$Total), datos[c(columnas, "Tipo")], sum)
  datos$Origen <- do.call(paste, datos[columnas])
  datos <- .clasificar(datos[datos$Kilos != 0, ])
  names(datos)[names(datos) == "Kilos"] <- "Sacos"
  datos
}

# UI ----
.cajas_superiores <- list(total = c("Despachos sin consumos (sacos)", "truck"),
                          superiores = c("Preparaciones superiores (sacos)", "award"),
                          parte = c("% de superiores", "gauge-high"),
                          sin_marca = c("Sin marcar (sacos)", "circle-question"))

.superiores_ui <- function(id) {
  ns <- shiny::NS(id)
  .detalle_ui(ns, .cajas_superiores,
    shiny::tagList(.buscador(ns, "Buscar preparación o marca"),
                   .botones(ns("tipo"), c("Todas", "Superior", "Estándar", "Sin marcar"))),
    .tabla_ui(ns("tabla")))
}

# Server ----
.superiores_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    detalle <- shiny::reactive(.detalle_superiores(periodo(), shiny::req(universo())$sucursal))
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)
    ## Los filtros no cambian la participación, que es sobre todos los despachos del detalle
    visibles <- shiny::reactive({
      datos <- shiny::req(detalle())
      datos[.contiene(buscar(), datos$Origen) & (.texto(input$tipo) %in% c("", "Todas") | datos$Tipo %in% input$tipo), ]
    })
    sacos <- shiny::reactive({
      tipo <- function(x) sum(detalle()$Sacos[detalle()$Tipo == x])
      list(total = sum(detalle()$Sacos), superiores = tipo("Superior"), sin_marca = tipo("Sin marcar"))
    })
    parte <- shiny::reactive(.dividir(sacos()$superiores, sacos()$total))

    .cajas_server(names(.cajas_superiores), shiny::reactive({
      if (is.null(detalle())) return(NULL)
      c(lapply(sacos(), .formatear, "coma"),
        list(parte = .resaltar(.porcentaje(parte()), .color_meta(parte(), meta_superiores))))
    }), shiny::reactive({
      anterior <- function(columna) .anterior(despachos_superiores, periodo(), universo()$sucursal, columna)
      list(total = .nota_anterior(sacos()$total, anterior("Total"), periodo()),
           superiores = .nota_anterior(sacos()$superiores, anterior("Superiores"), periodo()),
           parte = paste0("Meta: ", .porcentaje(meta_superiores), ". ", periodo()$anho_ant, ": ",
                          .porcentaje(.dividir(anterior("Superiores"), anterior("Total")))),
           sin_marca = "No cuentan como superiores")
    }))

    especificaciones <- list(
      MrcNom = .especificar("Marca", align = "left"), MCNom = .especificar("Nombre comercial", align = "left"),
      NomPre = .especificar("Preparación", align = "left"), DefNom = .especificar("Defecto", align = "left"),
      Tipo = .especificar("Tipo", align = "left", style = function(valor, ...) {
        color <- c(Superior = "#1A7A5E", "Sin marcar" = "#C0392B")
        if (valor %in% names(color)) list(color = color[[valor]], fontWeight = "bold")
      }),
      Sacos = .especificar("Sacos", "kilos", align = "right"),
      Participacion = .especificar("Participación (%)", "porcentaje", align = "right"))
    racafeModulos::TablaVancouver("tabla", data = shiny::reactive(visibles()[names(especificaciones)]),
      col_specs = especificaciones, searchable = FALSE, descargable = FALSE, page_size = 15,
      footer = shiny::reactive({
        filas <- visibles()
        sprintf("Se muestran %s de %s combinaciones, con %s sacos (%s del total).", .formatear(nrow(filas), "coma"),
                .formatear(nrow(detalle()), "coma"), .formatear(sum(filas$Sacos), "coma"),
                .formatear(sum(filas$Participacion), "porcentaje"))
      }))

    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("PreparacionesSuperiores", universo()$sucursal),
      content = function(file) {
        tabla <- stats::setNames(visibles()[names(especificaciones)], vapply(especificaciones, `[[`, "", "name"))
        .guardar_excel(list(Preparaciones = tabla, Nota = .nota_excel(periodo(), universo()$sucursal,
          paste("Despachos sin consumos (sacos):", .formatear(sacos()$total, "coma")),
          paste("Preparaciones superiores:", .porcentaje(parte())), paste("Filtro:", input$tipo),
          paste("Búsqueda:", .texto(buscar())), "La participación es sobre todos los despachos sin consumos.")), file)
      })
  })
}
