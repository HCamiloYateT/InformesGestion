# Detalle de utilidad neta: formación, estructura financiera y comparación entre sucursales ----
.costos_pyg <- c("CostosFijos", "CostosVariables", "OtrosCostos", "PuntosCompra")
.subtotales_pyg <- c(UtOperacional = "Ingresos menos costos fijos y costos variables.",
                     UtAntesCorte = paste("Utilidad operacional más otros ingresos, menos otros costos",
                                          "y menos costos de puntos de compra."),
                     UtNeta = "Utilidad antes del corte más el resultado del corte.")

# Datos ----
## Todos los conceptos con su signo, en pesos, por trilladora y en total: única fuente de las tres pestañas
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
    pasos$Concepto, valor, ifelse(pasos$Subtotal, "total", "relative"), unidad = "Miles de COP"))
  traza <- grafica$x$data[[1]]
  traza$text <- .con_signo(pasos$Valor, "miles0")
  traza$textposition <- "outside"
  traza$cliponaxis <- FALSE
  traza$hovertemplate <- NULL
  traza$hoverinfo <- "text"
  traza$hovertext <- paste0(pasos$Concepto, "<br><b>", .formatear(pasos$Valor, "miles"), "</b> miles de COP<br>",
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

## Ingresos repartidos entre costos y utilidad. Con pérdida o signos atípicos no son partes de 100 %: barras con signo
.composicion_pyg <- function(valor) {
  partes <- c("Costos fijos" = -valor[["CostosFijos"]], "Costos variables" = -valor[["CostosVariables"]],
              "Utilidad operacional" = valor[["UtOperacional"]])
  sobre <- .dividir(partes, valor[["Ingresos"]])
  texto <- paste0(.formatear(partes, "miles0"), " (", .porcentaje(sobre), ")")
  colores <- c("#6C757D", "#ADB5BD", "#1A7A5E")
  if (!all(is.finite(sobre)) || any(partes < 0)) {
    con_parte <- all(is.finite(sobre))
    if (partes[[3]] < 0) colores[3] <- "#C0392B"
    return(.barras(names(partes), unname(if (con_parte) sobre else partes / 1000), texto,
                   paste0(names(partes), "<br>", texto), colores,
                   if (con_parte) "Sobre los ingresos" else "Miles de COP", con_parte))
  }
  grafica <- plotly::plot_ly(height = 170)
  for (i in seq_along(partes)) {
    grafica <- plotly::add_bars(grafica, x = sobre[[i]], y = "Ingresos", orientation = "h",
      text = .porcentaje(sobre[[i]]), name = paste0(names(partes)[i], ": ", texto[i]),
      textposition = "inside", insidetextanchor = "middle",
      marker = list(color = colores[i]), hoverinfo = "name", hoverlabel = list(namelength = -1))
  }
  grafica <- plotly::layout(grafica, barmode = "stack", margin = list(t = 10, l = 10, r = 10),
    xaxis = list(title = "", tickformat = ",.0%", range = c(0, 1)), yaxis = list(title = "", showticklabels = FALSE),
    legend = list(orientation = "h", y = -0.35, traceorder = "normal"))
  plotly::config(grafica, displayModeBar = FALSE)
}

# UI ----
.cajas_utilidad <- list(Ingresos = c("Ingresos", "coins"), UtOperacional = c("Utilidad operacional", "gears"),
                        UtAntesCorte = c("Utilidad antes del corte", "scissors"),
                        UtNeta = c("Utilidad neta", "chart-line"))
.margenes <- c(UtOperacional = "Margen operacional", UtAntesCorte = "Margen antes del corte", UtNeta = "Margen neto")

.utilidad_neta_ui <- function(id) {
  ns <- shiny::NS(id)
  tabla <- function(nombre, titulo = NULL) {
    racafeModulos::TablaVancouverUI(ns(nombre), titulo, searchable = FALSE, descargable = FALSE, sortable = FALSE)
  }
  lista <- function(nombre, opciones, ...) {
    htmltools::tagAppendAttributes(class = "mb-0", racafeForms::racafeInputSelect(
      nombre, NULL, choices = opciones, uppercase = FALSE, width = "300px", ns = ns, ...))
  }
  conceptos <- stats::setNames(names(.conceptos_pyg), .conceptos_pyg)
  ordenes <- c("Orden original" = "original", "Mayor utilidad" = "utilidad", "Mayor pérdida" = "perdida")
  shiny::tagList(
    racafeForms::racafeActionBar(left = shiny::uiOutput(ns("contexto")),
      right = .boton_descarga(ns)),
    .cajas_ui(ns, .cajas_utilidad, nota = TRUE),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      shiny::tabPanel("Formación de utilidad", value = "formacion",
        plotly::plotlyOutput(ns("cascada"), height = "400px"),
        shiny::div(class = "d-flex flex-wrap align-items-center my-3", style = "gap:10px;",
          lista("concepto", c("Consultar un concepto" = "", conceptos), selected = ""),
          shiny::span(class = "text-muted", "o seleccione una barra de la gráfica")),
        shiny::uiOutput(ns("concepto_resumen")),
        shiny::h5(class = "mt-4", "Composición operacional sobre ingresos"),
        plotly::plotlyOutput(ns("composicion"), height = "auto")),
      shiny::tabPanel("Estructura financiera", value = "estructura",
        shiny::fluidRow(class = "mt-3",
          shiny::column(7, tabla("estructura", "Estado de resultados")),
          shiny::column(5, tabla("indicadores", "Indicadores financieros")))),
      shiny::tabPanel("Sucursales", value = "sucursales",
        shiny::div(class = "my-3", lista("orden", ordenes, selected = "original")),
        plotly::plotlyOutput(ns("comparacion"), height = "auto"),
        tabla("sucursales"))),
    racafeForms::racafeNoticeList(variant = "footnote", items = c(
      "Valores en miles de COP; los costos restan. Los porcentajes son sobre los ingresos de la sucursal y el periodo.",
      "Los indicadores de costos se expresan en positivo; un valor negativo es un reverso contable.",
      "El consolidado suma las trilladoras y sus márgenes salen de esos totales, no del promedio de las sucursales.")))
}

# Server ----
.utilidad_neta_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    resultado <- shiny::reactive(.resultado_pyg(periodo()))
    sucursal <- shiny::reactive(shiny::req(universo())$sucursal)
    valor <- shiny::reactive(resultado()[sucursal(), ])
    pasos <- shiny::reactive(.pasos_pyg(valor()))
    tabla <- function(nombre, datos, especificaciones, ..., tabla_fn = .tabla_base) {
      racafeModulos::TablaVancouver(nombre, data = datos, col_specs = especificaciones, sortable = FALSE,
        searchable = FALSE, descargable = FALSE, page_size = 500, tabla_fn = tabla_fn, ...)
    }

    output$contexto <- racafeShiny::racafeRenderUI(.contexto(
      Sucursal = .nombre_universo(sucursal()), Periodo = periodo()$titulo))
    .cajas_server(names(.cajas_utilidad), shiny::reactive({
      x <- valor()
      colores <- c(Ingresos = "#212529", vapply(x[names(.margenes)], .color_signo, ""))
      sapply(names(.cajas_utilidad), function(clave) .resaltar(.formatear(x[[clave]], "miles"), colores[[clave]]),
             simplify = FALSE)
    }))
    output$Ingresos_nota <- shiny::renderText("Base de los márgenes")
    lapply(names(.margenes), function(clave) {
      output[[paste0(clave, "_nota")]] <- shiny::renderText(
        paste0(.margenes[[clave]], ": ", .porcentaje(.dividir(valor()[[clave]], valor()[["Ingresos"]]))))
    })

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
    paso <- shiny::reactive(pasos()[pasos()$Clave == .texto(input$concepto), ])
    componentes <- shiny::reactive({
      if (nrow(paso())) .componentes_pyg(paso()$Clave, periodo(), sucursal())
    })
    output$concepto_resumen <- racafeShiny::racafeRenderUI({
      x <- paso()
      if (!nrow(x)) return(NULL)
      tarjetas <- c(stats::setNames(.formatear(x$Valor, "miles"), x$Concepto), "Sobre ingresos" = .porcentaje(x$Parte),
                    if (!x$Subtotal) c("Saldo anterior" = .formatear(x$Anterior, "miles"),
                                       "Saldo resultante" = .formatear(x$Saldo, "miles")))
      detalle <- componentes()
      diferencia <- if (!is.null(detalle)) x$Valor - sum(detalle$Valor) else 0
      notas <- c(
        if (x$Subtotal) .subtotales_pyg[[x$Clave]],
        if (!x$Subtotal && is.null(detalle)) "No hay registros de este concepto en el periodo.",
        if (x$Clave %in% c("OtrosIngresos", "Cortes") && !is.null(detalle)) {
          "La fuente publicada solo tiene el valor de cada mes, sin su composición."
        },
        if (abs(diferencia) >= 1) sprintf("El detalle difiere del concepto en %s miles de COP.",
                                          .con_signo(diferencia)))
      shiny::tagList(do.call(.indicadores, as.list(tarjetas)),
        if (length(notas)) racafeForms::racafeNoticeList(notas),
        if (!is.null(detalle)) racafeModulos::TablaVancouverUI(session$ns("componentes"), searchable = FALSE,
                                                               descargable = FALSE, sortable = FALSE))
    })
    tabla("componentes", shiny::reactive({
      x <- shiny::req(componentes())
      x[["% de ingresos"]] <- .porcentaje(.dividir(x$Valor, valor()[["Ingresos"]]))
      x$Valor <- .formatear(x$Valor, "miles")
      x
    }), NULL, tabla_fn = function(datos, ...) {
      textos <- !names(datos) %in% c("Valor", "% de ingresos")
      racafeShiny::racafeTableVancouver(datos, header_color = "#495057", header_width = 1.5, decimals = NULL,
                                        align = ifelse(textos, "left", "right"), ...)
    })
    output$composicion <- racafeShiny::racafeRenderPlotly(.composicion_pyg(valor()))

    ## Estructura financiera
    estructura <- shiny::reactive(pasos()[c("Concepto", "Valor", "Parte")])
    resaltado <- function(valor, indice, columna) {
      x <- pasos()[indice, ]
      if (x$Subtotal) list(fontWeight = "bold", color = if (columna != "Concepto") .color_signo(x$Valor))
    }
    tabla("estructura", shiny::reactive(transform(estructura(), Valor = .formatear(Valor, "miles"),
                                                  Parte = .porcentaje(Parte))),
          list(Concepto = list(style = resaltado), Valor = list(style = resaltado),
               Parte = list(name = "% de ingresos", style = resaltado)))
    tabla("indicadores", shiny::reactive(transform(.indicadores_pyg(valor()), Valor = .porcentaje(Valor))), list())

    ## Sucursales: la gráfica y la tabla comparten el orden
    sucursales <- shiny::reactive({
      x <- resultado()[.trilladoras, c("UtAntesCorte", "Cortes", "UtNeta")]
      orden <- switch(.texto(input$orden), utilidad = order(-x[, "UtNeta"]), perdida = order(x[, "UtNeta"]),
                      seq_len(nrow(x)))
      data.frame(Sucursal = c(.trilladoras[orden], "TOTAL"), rbind(x[orden, ], resultado()["TOTAL", colnames(x)]),
                 row.names = NULL)
    })
    output$comparacion <- racafeShiny::racafeRenderPlotly({
      x <- sucursales()[sucursales()$Sucursal != "TOTAL", ]
      nombre <- ifelse(x$Sucursal == sucursal(), paste0("<b>\u25b8 ", x$Sucursal, "</b>"), x$Sucursal)
      .barras(nombre, x$UtNeta / 1000, .formatear(x$UtNeta, "miles0"),
        sprintf("%s<br>Antes del corte: %s<br>Resultado del corte: %s<br>Utilidad neta: %s", x$Sucursal,
                .formatear(x$UtAntesCorte, "miles"), .formatear(x$Cortes, "miles"), .formatear(x$UtNeta, "miles")),
        .color_signo(x$UtNeta), "Utilidad neta (miles de COP)", porcentaje = FALSE)
    })
    estilo_sucursal <- function(valor, indice, columna) {
      x <- sucursales()[indice, ]
      color <- if (columna != "Sucursal") .color_signo(x[[columna]])
      if (x$Sucursal == sucursal() && x$Sucursal != "TOTAL") {
        return(list(background = "#FBE3E1", fontWeight = "bold", color = color))
      }
      if (!is.null(color)) list(color = color)
    }
    tabla("sucursales", shiny::reactive({
      x <- sucursales()
      x[-1] <- lapply(x[-1], .formatear, "miles")
      x
    }), Map(function(nombre) list(name = nombre, style = estilo_sucursal),
            c(Sucursal = "Sucursal", UtAntesCorte = "Utilidad antes del corte", Cortes = "Resultado del corte",
              UtNeta = "Utilidad neta")), id_col = "Sucursal")

    ## Descarga: importes en miles y porcentajes, todos numéricos
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("UtilidadNeta", sucursal()),
      content = function(file) {
        hoja <- transform(estructura(), Valor = Valor / 1000)
        comparacion <- sucursales()
        comparacion[-1] <- comparacion[-1] / 1000
        .guardar_excel(list(
          Estructura = stats::setNames(hoja, c("Concepto", "Valor (miles de COP)", "% de ingresos")),
          Indicadores = stats::setNames(.indicadores_pyg(valor()), c("Indicador", "% de ingresos")),
          Sucursales = stats::setNames(comparacion, c("Sucursal", "Utilidad antes del corte", "Resultado del corte",
                                                      "Utilidad neta")),
          Nota = data.frame(Nota = c(paste("Sucursal:", .nombre_universo(sucursal())),
            paste("Periodo:", periodo()$titulo), "Importes en miles de COP; los costos restan.",
            "La hoja Sucursales trae todas las trilladoras del mismo periodo."))), file)
      })
  })
}
