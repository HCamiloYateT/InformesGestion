# Detalle de utilidad neta: formación y estructura financiera ----
.costos_pyg <- c("CostosFijos", "CostosVariables", "OtrosCostos", "PuntosCompra")
.subtotales_pyg <- c(UtOperacional = "Ingresos menos costos fijos y costos variables.",
                     UtAntesCorte = paste("Utilidad operacional más otros ingresos, menos otros costos",
                                          "y menos costos de puntos de compra."),
                     UtNeta = "Utilidad antes del corte más el resultado del corte.")

# Datos ----
## Todos los conceptos con su signo, en pesos, por trilladora y en total: única fuente del detalle
.resultado_pyg <- function(periodo) {
  datos <- .en_periodo(utilidad, periodo$desde, periodo$hasta)
  valor <- vapply(names(.conceptos_pyg), function(x) .valores(datos, x), numeric(length(.trilladoras) + 1))
  valor[, .costos_pyg] <- -valor[, .costos_pyg]
  valor
}

## Pasos de la cascada de una sucursal, con el saldo antes y después de cada movimiento
.pasos_pyg <- function(valor) {
  subtotal <- names(valor) %in% names(.subtotales_pyg)
  saldo <- cumsum(ifelse(subtotal, 0, valor))
  data.frame(Clave = names(valor), Concepto = unname(.conceptos_pyg[names(valor)]), Subtotal = subtotal,
             Valor = unname(valor), Parte = .dividir(unname(valor), valor[["Ingresos"]]),
             Anterior = unname(saldo - ifelse(subtotal, 0, valor)), Saldo = unname(saldo))
}

## Cargas de costos en positivo y márgenes con su signo, sobre los ingresos
.indicadores_pyg <- function(valor) {
  operacionales <- -valor[["CostosFijos"]] - valor[["CostosVariables"]]
  numerador <- c("Costos fijos / ingresos" = -valor[["CostosFijos"]],
                 "Costos variables / ingresos" = -valor[["CostosVariables"]],
                 "Costos operacionales / ingresos" = operacionales, "Margen operacional" = valor[["UtOperacional"]],
                 "Margen antes del corte" = valor[["UtAntesCorte"]], "Margen neto" = valor[["UtNeta"]])
  data.frame(Indicador = names(numerador), Valor = .dividir(unname(numerador), valor[["Ingresos"]]))
}

## Composición contable de un concepto. Otros ingresos y cortes solo tienen total: se abren por mes
.componentes_pyg <- function(clave, periodo, sucursal) {
  variables <- costos_variables[costos_variables$Item %in% c("ENERGÍA ELÉCTRICA", "MOVILIZACIONES"), ]
  fuente <- switch(clave,
    Ingresos = list(ingresos, c(Producto = "Item")),
    CostosFijos = list(costos_fijos, c(Grupo = "Grupo", Subgrupo = "Subgrupo")),
    CostosVariables = list(variables, c(Concepto = "Item")),
    OtrosIngresos = list(otros_ingresos, c(Mes = "Fecha")),
    OtrosCostos = list(otros_costos, c(Concepto = "Item")),
    PuntosCompra = list(costos_puntos, c("Punto de compra" = "PuntoCompra", Grupo = "Grupo")),
    Cortes = list(cortes, c(Mes = "Fecha")))
  if (is.null(fuente)) return(NULL)
  datos <- .en_periodo(fuente[[1]], periodo$desde, periodo$hasta)
  datos <- as.data.frame(datos[sucursal == "TOTAL" | datos$Sucursal == sucursal, ])
  columnas <- fuente[[2]][fuente[[2]] %in% names(datos)]
  if (!nrow(datos)) return(NULL)
  if (clave %in% .costos_pyg) datos$Valor <- -datos$Valor
  datos[columnas] <- lapply(datos[columnas], .sin_clasificar)
  suma <- stats::aggregate(datos["Valor"], datos[columnas], sum, na.rm = TRUE)
  suma <- suma[suma$Valor != 0, ]
  if (!nrow(suma)) return(NULL)
  if ("Fecha" %in% columnas) {
    suma <- suma[order(suma$Fecha), ]
    suma$Fecha <- vapply(as.Date(suma$Fecha), function(x) .definir_periodo(x, FALSE)$titulo, "")
  } else {
    # Los grupos van por magnitud y, dentro de cada uno, sus componentes
    grupo <- suma[[columnas[1]]]
    suma <- suma[order(-abs(stats::ave(suma$Valor, grupo, FUN = sum)), grupo, -abs(suma$Valor)), ]
  }
  stats::setNames(suma, c(names(columnas), "Valor"))
}

# Presentación ----
.color_signo <- function(x) ifelse(!is.finite(x) | x == 0, "#212529", ifelse(x > 0, "#1A7A5E", "#C0392B"))

## Cascada corporativa con valores, participación y saldos; el resultado final lleva su propio color
.cascada_pyg <- function(pasos, origen) {
  valor <- pasos$Valor / 1000
  grafica <- plotly::plotly_build(racafeGraph::racafeWaterfallChart(
    pasos$Concepto, valor, ifelse(pasos$Subtotal, "total", "relative"), unidad = "Miles de $COP"))
  traza <- grafica$x$data[[1]]
  traza$text <- .con_signo(pasos$Valor, "miles0")
  traza$textposition <- "outside"
  traza$cliponaxis <- FALSE
  traza$hovertemplate <- NULL
  traza$hoverinfo <- "text"
  traza$hovertext <- paste0(pasos$Concepto, "<br><b>", .formatear(pasos$Valor, "miles"), "</b> miles de $COP<br>",
    .porcentaje(pasos$Parte), " de los ingresos", ifelse(pasos$Subtotal, "", paste0(
      "<br>Saldo: ", .formatear(pasos$Anterior, "miles"), " \u2192 ", .formatear(pasos$Saldo, "miles"))))
  final <- list(type = "bar", x = list(utils::tail(pasos$Concepto, 1)), y = list(utils::tail(valor, 1)),
                marker = list(color = "#212529"), hoverinfo = "text", hovertext = utils::tail(traza$hovertext, 1),
                xaxis = "x", yaxis = "y")
  grafica$x$data <- list(traza, final)
  extremos <- range(0, pasos$Saldo, pasos$Anterior) / 1000
  holgura <- max(diff(extremos), 1) * 0.12
  grafica$x$layout$yaxis <- utils::modifyList(grafica$x$layout$yaxis, list(
    range = c(extremos[1] - if (extremos[1] < 0 || any(valor < 0 & pasos$Saldo <= 0)) holgura else 0,
              extremos[2] + holgura),
    tickformat = ",.0f", zeroline = TRUE, zerolinecolor = "#212529", zerolinewidth = 1.5))
  grafica$x$source <- origen
  plotly::event_register(grafica, "plotly_click")
}

# UI ----
.cajas_utilidad <- list(Ingresos = c("Ingresos", "coins"), UtOperacional = c("Utilidad operacional", "gears"),
                        UtAntesCorte = c("Utilidad antes del corte", "scissors"),
                        UtNeta = c("Utilidad neta", "chart-line"))
.margenes <- c(UtOperacional = "Margen operacional", UtAntesCorte = "Margen antes del corte", UtNeta = "Margen neto")

.utilidad_neta_ui <- function(id) {
  ns <- shiny::NS(id)
  conceptos <- c("Consultar un concepto" = "", stats::setNames(names(.conceptos_pyg), .conceptos_pyg))
  lista <- racafeForms::racafeInputSelect("concepto", NULL, choices = conceptos, selected = "", uppercase = FALSE,
                                          width = "300px", ns = ns)
  .detalle_ui(ns, .cajas_utilidad, htmltools::tagAppendAttributes(lista, class = "mb-0"),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      shiny::tabPanel("Formación de la utilidad", value = "formacion",
        plotly::plotlyOutput(ns("cascada"), height = "400px"),
        .nota("Seleccione una barra o un concepto de la lista para ver su detalle.")),
      shiny::tabPanel("Estructura financiera", value = "estructura",
        shiny::fluidRow(class = "mt-3",
          shiny::column(12, class = "col-lg-7", .tabla_ui(ns("estructura"), "Estado de resultados",
            c("Los costos restan.", "Los porcentajes son sobre los ingresos de la columna elegida."))),
          shiny::column(12, class = "col-lg-5", .tabla_ui(ns("indicadores"), "Indicadores financieros",
            "Los costos van en positivo; un valor negativo es un reverso contable."))))),
    shiny::uiOutput(ns("concepto_detalle")))
}

# Server ----
.utilidad_neta_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    sucursal <- shiny::reactive(shiny::req(universo())$sucursal)
    valor <- shiny::reactive(.resultado_pyg(periodo())[sucursal(), ])
    pasos <- shiny::reactive(.pasos_pyg(valor()))
    # El orden de los conceptos es el del estado de resultados
    tabla <- function(nombre, datos, especificaciones, ...) {
      racafeModulos::TablaVancouver(nombre, data = datos, col_specs = especificaciones, sortable = FALSE,
        searchable = FALSE, descargable = FALSE, page_size = 500, tabla_fn = .tabla_base, ...)
    }

    .cajas_server(names(.cajas_utilidad), shiny::reactive({
      x <- valor()
      colores <- c(Ingresos = "#212529", vapply(x[names(.margenes)], .color_signo, ""))
      sapply(names(.cajas_utilidad), function(clave) .resaltar(.formatear(x[[clave]], "miles"), colores[[clave]]),
             simplify = FALSE)
    }), shiny::reactive({
      margen <- function(clave) paste0(.margenes[[clave]], ": ", .porcentaje(.dividir(valor()[[clave]],
                                                                                      valor()[["Ingresos"]])))
      c(list(Ingresos = .nota_anterior(valor()[["Ingresos"]], .anterior(utilidad, periodo(), sucursal(), "Ingresos"),
                                       periodo(), "miles")),
        sapply(names(.margenes), margen, simplify = FALSE))
    }))

    ## Formación: la lista guarda el concepto elegido y la barra de la gráfica solo la cambia
    origen <- session$ns("cascada")
    dibujada <- shiny::reactiveVal(FALSE)
    output$cascada <- racafeShiny::racafeRenderPlotly({
      dibujada(TRUE)
      .cascada_pyg(pasos(), origen)
    })
    shiny::observe({
      # El evento solo existe después de dibujar la gráfica por primera vez
      shiny::req(dibujada())
      barra <- plotly::event_data("plotly_click", source = origen, priority = "event")
      clave <- names(.conceptos_pyg)[match(barra$x, .conceptos_pyg)]
      if (length(clave) && !is.na(clave[1])) racafeForms::racafeUpdateSelect(session, "concepto", selected = clave[1])
    })

    ## Estructura financiera
    resaltado <- function(valor, indice, columna) {
      x <- pasos()[indice, ]
      if (x$Subtotal) list(fontWeight = "bold", color = if (columna != "Concepto") .color_signo(x$Valor))
    }
    tabla("estructura", shiny::reactive(pasos()[c("Concepto", "Valor", "Parte")]),
          list(Concepto = .especificar("Concepto", style = resaltado),
               Valor = .especificar("Miles de $COP", "miles", style = resaltado),
               Parte = .especificar("% de ingresos", "porcentaje", style = resaltado)))
    tabla("indicadores", shiny::reactive(.indicadores_pyg(valor())),
          list(Indicador = .especificar("Indicador"), Valor = .especificar("% de ingresos", "porcentaje")))

    ## Detalle del concepto elegido, visible en las dos pestañas
    paso <- shiny::reactive(pasos()[pasos()$Clave == .texto(input$concepto), ])
    componentes <- shiny::reactive({
      if (nrow(paso())) .componentes_pyg(paso()$Clave, periodo(), sucursal())
    })
    output$concepto_detalle <- racafeShiny::racafeRenderUI({
      x <- paso()
      if (!nrow(x)) return(NULL)
      detalle <- componentes()
      diferencia <- if (!is.null(detalle)) x$Valor - sum(detalle$Valor) else 0
      notas <- c(
        if (x$Subtotal) .subtotales_pyg[[x$Clave]],
        if (!x$Subtotal) sprintf("El saldo pasa de %s a %s.", .formatear(x$Anterior, "miles"),
                                 .formatear(x$Saldo, "miles")),
        if (!x$Subtotal && is.null(detalle)) "No hay registros de este concepto en el periodo.",
        if (abs(diferencia) >= 1) sprintf("El detalle difiere del concepto en %s.", .con_signo(diferencia)))
      titulo <- sprintf("%s: %s (%s de los ingresos)", x$Concepto, .formatear(x$Valor, "miles"), .porcentaje(x$Parte))
      shiny::div(class = "mt-3",
        if (is.null(detalle)) shiny::tags$strong(titulo) else .tabla_ui(session$ns("componentes"), titulo),
        .nota(notas))
    })
    racafeModulos::TablaVancouver("componentes", data = shiny::reactive({
      x <- shiny::req(componentes())
      x$Parte <- .dividir(x$Valor, valor()[["Ingresos"]])
      x
    }), col_specs = list(Valor = .especificar("Miles de $COP", "miles", align = "right"),
                         Parte = .especificar("% de ingresos", "porcentaje", align = "right")),
      sortable = FALSE, searchable = FALSE, descargable = FALSE, page_size = 500,
      tabla_fn = function(datos, ...) {
        racafeShiny::racafeTableVancouver(datos, header_color = "#495057", header_width = 1.5, decimals = NULL,
                                          align = ifelse(names(datos) %in% c("Valor", "Parte"), "right", "left"), ...)
      })

    ## Descarga: valores en pesos, todos numéricos
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("UtilidadNeta", sucursal()),
      content = function(file) {
        hojas <- list(
          Estructura = stats::setNames(pasos()[c("Concepto", "Valor", "Parte")],
                                       c("Concepto", "Valor ($COP)", "% de ingresos")),
          Indicadores = stats::setNames(.indicadores_pyg(valor()), c("Indicador", "% de ingresos")))
        if (!is.null(componentes())) {
          hojas$Detalle <- stats::setNames(componentes(), sub("^Valor$", "Valor ($COP)", names(componentes())))
        }
        hojas$Nota <- .nota_excel(periodo(), sucursal(), "Los costos restan.",
                                  if (nrow(paso())) paste("Concepto de la hoja Detalle:", paso()$Concepto))
        .guardar_excel(hojas, file)
      })
  })
}
