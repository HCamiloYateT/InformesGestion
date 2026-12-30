# Detalle de costos fijos: ejecución del presupuesto, año anterior y composición por subgrupo ----
.limite_ejecucion <- 1.01  # Sobre este cumplimiento el valor va en rojo

# Datos ----
## Subgrupos de un rubro en pesos, con el total de última fila. La proyección repite el mes en los que faltan del año
.detalle_costos_fijos <- function(periodo, rubro, sucursal) {
  datos <- costos_fijos[(sucursal == "TOTAL" | costos_fijos$Sucursal == sucursal) &
                          (rubro == "TOTAL" | .sin_clasificar(costos_fijos$Grupo) == rubro), ]
  datos$Subgrupo <- .sin_clasificar(datos$Subgrupo)
  anual <- .definir_periodo(periodo$mes, TRUE)
  datos <- datos[datos$Fecha >= anual$desde_ant & datos$Fecha <= anual$hasta, ]
  if (!nrow(datos)) return(NULL)
  sumar <- function(desde, hasta, columna = "Valor") {
    x <- .en_periodo(datos, desde, hasta)
    tapply(x[[columna]], factor(x$Subgrupo, sort(unique(datos$Subgrupo))), sum, na.rm = TRUE, default = 0)
  }
  valores <- cbind(Mes = sumar(anual$hasta, anual$hasta), Acum = sumar(anual$desde, anual$hasta),
                   MesAnt = sumar(anual$hasta_ant, anual$hasta_ant), AcumAnt = sumar(anual$desde_ant, anual$hasta_ant),
                   Ppto = sumar(anual$hasta, anual$hasta, "Presupuesto"),
                   PptoAcum = sumar(anual$desde, anual$hasta, "Presupuesto"))
  valores <- valores[order(-valores[, "Acum"]), , drop = FALSE]
  valores <- as.data.frame(rbind(valores, TOTAL = colSums(valores)))
  faltan <- 12 - as.integer(format(periodo$mes, "%m"))
  data.frame(Subgrupo = rownames(valores), valores, row.names = NULL,
             CumpMes = .dividir(valores$Mes, valores$Ppto), CumpAcum = .dividir(valores$Acum, valores$PptoAcum),
             CumpProy = .dividir(valores$Acum + valores$Mes * faltan, valores$PptoAcum + valores$Ppto * faltan))
}

## Las columnas del mes o del acumulado, con los mismos nombres
.corte_costos <- function(datos, acumulado) {
  columnas <- if (acumulado) c("Acum", "AcumAnt", "PptoAcum", "CumpAcum") else c("Mes", "MesAnt", "Ppto", "CumpMes")
  stats::setNames(datos[c("Subgrupo", columnas)], c("Subgrupo", "Valor", "Anterior", "Presupuesto", "Cumplimiento"))
}

# Presentación ----
.color_ejecucion <- function(x) ifelse(is.finite(x) & x > .limite_ejecucion, "#C0392B", "#1A7A5E")

## Avance del presupuesto; lo que pasa del 100 % se muestra aparte, en rojo
.barra_ejecucion <- function(x) {
  if (!is.finite(x) || x < 0) return(NULL)
  tramo <- function(ancho, color, texto = NULL) {
    shiny::div(class = "progress-bar", style = sprintf("width:%.2f%%;background-color:%s;", 100 * ancho, color), texto)
  }
  escala <- max(x, 1)
  shiny::div(class = "progress my-2", role = "img", `aria-label` = paste("Ejecución:", .formatear(x, "porcentaje")),
    tramo(min(x, 1) / escala, "#6C757D", if (x > 1) "100% del presupuesto"),
    if (x > 1) tramo((x - 1) / escala, "#C0392B", if (x > 1.1) paste("+", .formatear(x - 1, "porcentaje"))))
}

## Barras horizontales, de la mayor a la menor, con su valor al final
.barras <- function(nombres, valores, textos, ayudas, colores, titulo, porcentaje = TRUE) {
  nombres <- factor(nombres, rev(nombres))
  extremos <- range(0, valores)
  holgura <- max(diff(extremos), 1e-9) * 0.3
  grafica <- plotly::plot_ly(x = valores, y = nombres, type = "bar", orientation = "h", text = textos,
    textposition = "outside", cliponaxis = FALSE, hovertext = ayudas, hoverinfo = "text",
    marker = list(color = colores), height = max(200, 30 * length(valores) + 80))
  grafica <- plotly::layout(grafica, showlegend = FALSE, margin = list(l = 10, r = 10, t = 10),
    xaxis = list(title = titulo, tickformat = if (porcentaje) ",.0%" else ",.0f", zeroline = TRUE,
                 zerolinecolor = "#495057",
                 range = c(if (extremos[1] < 0) extremos[1] - holgura else 0, extremos[2] + holgura)),
    yaxis = list(title = ""))
  plotly::config(grafica, displayModeBar = FALSE)
}

# UI ----
.cajas_costos <- list(ejecutado = c("Costo ejecutado", "coins"), presupuesto = c("Presupuesto", "file-invoice-dollar"),
                      saldo = c("Saldo presupuestal", "scale-balanced"),
                      ejecucion = c("Ejecución presupuestal", "gauge-high"))

.costos_fijos_ui <- function(id) {
  ns <- shiny::NS(id)
  ordenes <- c("Orden original" = "original", "Mayor costo" = "costo", "Mayor ejecución" = "ejecucion")
  compacto <- function(x) htmltools::tagAppendAttributes(x, class = "mb-0")
  shiny::tagList(
    racafeForms::racafeActionBar(
      left = shiny::uiOutput(ns("contexto")),
      right = shiny::div(class = "d-flex flex-wrap align-items-center", style = "gap:10px;",
        .botones(ns("corte"), c("Acumulado", "Mes")),
        racafeForms::racafeButton("restablecer", "Restablecer", variant = "secondary", ns = ns))),
    .cajas_ui(ns, .cajas_costos),
    shiny::uiOutput(ns("resumen"), class = "mb-3"),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      shiny::tabPanel("Detalle por subgrupo", value = "detalle",
        shiny::div(class = "d-flex flex-wrap align-items-center my-3", style = "gap:10px;",
          compacto(racafeForms::racafeInputText("buscar", NULL, placeholder = "Buscar subgrupo", width = "240px",
                                                ns = ns)),
          compacto(racafeForms::racafeInputSelect("orden", NULL, choices = ordenes, selected = "original",
                                                  uppercase = FALSE, width = "200px", ns = ns)),
          shiny::div(compacto(racafeForms::racafeInputCheckbox("ocultar", "Ocultar subgrupos sin ejecución", ns = ns))),
          shiny::uiOutput(ns("copiar"), class = "ml-auto")),
        shiny::div(style = "overflow-x:auto;",
          racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE, sortable = FALSE))),
      shiny::tabPanel("Composición", value = "composicion",
        plotly::plotlyOutput(ns("composicion"), height = "auto"), shiny::uiOutput(ns("composicion_nota"))),
      shiny::tabPanel("Cumplimiento", value = "cumplimiento",
        plotly::plotlyOutput(ns("cumplimiento"), height = "auto"), shiny::uiOutput(ns("cumplimiento_nota")))),
    racafeForms::racafeNoticeList(variant = "footnote", items = c(
      "Valores en miles de COP. Presupuesto anual de costos fijos repartido por igual en los doce meses.",
      paste("El saldo es presupuesto menos ejecutado: positivo es presupuesto sin ejecutar y negativo, exceso.",
            "En rojo, la ejecución que pasa del 101%."))))
}

# Server ----
.costos_fijos_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    detalle <- shiny::reactive({
      elegido <- shiny::req(universo())
      .detalle_costos_fijos(periodo(), elegido$rubro, elegido$sucursal)
    })
    acumulado <- shiny::reactive(!identical(input$corte, "Mes"))
    corte <- shiny::reactive(.definir_periodo(periodo()$mes, acumulado()))
    datos <- shiny::reactive(.corte_costos(shiny::req(detalle()), acumulado()))
    subgrupos <- shiny::reactive(datos()[datos()$Subgrupo != "TOTAL", ])
    total <- shiny::reactive(datos()[datos()$Subgrupo == "TOTAL", ])
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)

    output$contexto <- racafeShiny::racafeRenderUI(.contexto(
      Grupo = if (universo()$rubro == "TOTAL") "Todos los grupos" else universo()$rubro,
      Sucursal = .nombre_universo(universo()$sucursal), Periodo = corte()$titulo))

    shiny::observeEvent(input$restablecer, {
      shinyWidgets::updateRadioGroupButtons(session, "corte", selected = "Acumulado")
      shiny::updateTextInput(session, "buscar", value = "")
      racafeForms::racafeUpdateSelect(session, "orden", selected = "original")
      shiny::updateCheckboxInput(session, "ocultar", value = FALSE)
      shiny::updateTabsetPanel(session, "pestana", selected = "detalle")
    })

    .cajas_server(names(.cajas_costos), shiny::reactive({
      if (is.null(detalle())) return(NULL)
      x <- total()
      list(ejecutado = .formatear(x$Valor, "miles"), presupuesto = .formatear(x$Presupuesto, "miles"),
           saldo = .formatear(x$Presupuesto - x$Valor, "miles"),
           ejecucion = .resaltar(.porcentaje(x$Cumplimiento), .color_ejecucion(x$Cumplimiento)))
    }))
    output$resumen <- racafeShiny::racafeRenderUI({
      if (is.null(detalle())) return(racafeForms::racafeNoticeList("No hay costos ni presupuesto en el periodo."))
      x <- total()
      variacion <- x$Valor - x$Anterior
      shiny::tagList(
        .barra_ejecucion(x$Cumplimiento),
        shiny::div(class = "text-muted mt-2", sprintf(
          "%s: %s. Variación: %s (%s).", corte()$titulo_ant, .formatear(x$Anterior, "miles"),
          .con_signo(variacion), .porcentaje(.dividir(variacion, x$Anterior)))))
    })

    ## Detalle: los filtros no cambian el total ni los indicadores
    visibles <- shiny::reactive({
      tabla <- shiny::req(detalle())
      filas <- tabla$Subgrupo != "TOTAL"
      texto <- toupper(trimws(.texto(buscar())))
      if (nzchar(texto)) filas <- filas & grepl(texto, toupper(tabla$Subgrupo), fixed = TRUE)
      if (isTRUE(input$ocultar)) filas <- filas & datos()$Valor != 0
      orden <- switch(.texto(input$orden), costo = order(-datos()$Valor), ejecucion = order(-datos()$Cumplimiento),
                      seq_len(nrow(tabla)))
      tabla[c(orden[filas[orden]], nrow(tabla)), ]
    })
    titulos <- shiny::reactive({
      corto <- function(x) {
        nombre <- paste(meses_abrev_es[as.integer(format(x, "%m"))], format(x, "%Y"))
        sub("^(.)", "\\U\\1", nombre, perl = TRUE)
      }
      anual <- .definir_periodo(periodo()$mes, TRUE)
      anho <- format(anual$hasta, "%Y")
      c(Subgrupo = "Subgrupo", Mes = corto(anual$hasta), Acum = paste("Acum.", anho), MesAnt = corto(anual$hasta_ant),
        AcumAnt = paste("Acum.", anual$anho_ant), Ppto = "Presupuesto mes",
        CumpMes = paste("Cump.", corto(anual$hasta)), CumpAcum = paste("Cump. acum.", anho),
        CumpProy = paste("Cump. proy.", anho))
    })
    textos <- shiny::reactive({
      tabla <- visibles()[names(titulos())]
      es_cumplimiento <- startsWith(names(tabla), "Cump")
      tabla[-1] <- Map(.formatear, tabla[-1], ifelse(es_cumplimiento, "porcentaje", "miles")[-1])
      tabla
    })
    estilo <- function(valor, indice, columna) {
      if (columna %in% c("MesAnt", "AcumAnt")) return(list(color = "#6C757D"))
      x <- visibles()[[columna]][indice]
      if (startsWith(columna, "Cump") && is.finite(x)) {
        list(color = .color_ejecucion(x), fontWeight = if (x > .limite_ejecucion) "bold")
      }
    }
    # Las columnas cambian de título con el periodo: el encabezado se pone al dibujar la tabla
    especificaciones <- stats::setNames(rep(list(list(style = estilo)), 9),
      c("Subgrupo", "Mes", "Acum", "MesAnt", "AcumAnt", "Ppto", "CumpMes", "CumpAcum", "CumpProy"))
    racafeModulos::TablaVancouver("tabla", data = textos, col_specs = especificaciones,
      etiquetas_fn = function(x) as.list(titulos()[x]), id_col = "Subgrupo", sortable = FALSE, searchable = FALSE,
      descargable = FALSE, page_size = 500, tabla_fn = function(...) .tabla_base(..., min_width = "900px"),
      footer = shiny::reactive({
        ocultos <- nrow(shiny::req(detalle())) - nrow(visibles())
        if (ocultos > 0) sprintf("%s subgrupos no se muestran por los filtros; el TOTAL los incluye.", ocultos)
      }))
    output$copiar <- racafeShiny::racafeRenderUI({
      contenido <- apply(rbind(unname(titulos()), as.matrix(textos())), 1, paste, collapse = "\t")
      racafeForms::racafeCopyButton("copia", "Copiar tabla", ns = session$ns,
                                    text = paste(c("Miles de COP", contenido), collapse = "\n"))
    })

    ## Composición: participación de cada subgrupo en el total; con total cero, sus valores
    output$composicion <- racafeShiny::racafeRenderPlotly({
      x <- subgrupos()[subgrupos()$Valor != 0, ]
      shiny::validate(shiny::need(nrow(x), "No hay ejecución en el periodo."))
      x <- x[order(-x$Valor), ]
      parte <- .dividir(x$Valor, total()$Valor)
      con_parte <- all(is.finite(parte))
      texto <- paste0(.formatear(x$Valor, "miles0"), if (con_parte) paste0(" (", .porcentaje(parte), ")"))
      .barras(x$Subgrupo, if (con_parte) parte else x$Valor / 1000, texto,
              paste0(x$Subgrupo, "<br>", corte()$titulo, "<br>", texto), ifelse(x$Valor < 0, "#C0392B", "#25658A"),
              if (con_parte) "Participación en el costo ejecutado" else "Miles de COP", con_parte)
    })
    output$composicion_nota <- racafeShiny::racafeRenderUI(racafeForms::racafeNoticeList(variant = "footnote",
      items = c("La participación es sobre el total del grupo. Los subgrupos sin ejecución no se grafican.",
      if (total()$Valor <= 0) "El total no es positivo: la participación no aplica y se muestran los valores.",
      if (any(subgrupos()$Valor < 0)) {
        "Hay reversos contables: van a la izquierda de cero y las demás participaciones pueden sumar más de 100%."
      })))

    ## Cumplimiento: solo se grafica lo que tiene presupuesto; el resto se informa
    output$cumplimiento <- racafeShiny::racafeRenderPlotly({
      x <- subgrupos()[is.finite(subgrupos()$Cumplimiento), ]
      shiny::validate(shiny::need(nrow(x), "Ningún subgrupo tiene presupuesto en el periodo."))
      x <- x[order(-x$Cumplimiento), ]
      grafica <- .barras(x$Subgrupo, x$Cumplimiento, .porcentaje(x$Cumplimiento),
        sprintf("%s<br>Ejecutado: %s<br>Presupuesto: %s<br>Diferencia: %s<br>Cumplimiento: %s", x$Subgrupo,
                .formatear(x$Valor, "miles"), .formatear(x$Presupuesto, "miles"),
                .con_signo(x$Valor - x$Presupuesto), .porcentaje(x$Cumplimiento)),
        .color_ejecucion(x$Cumplimiento), "Ejecutado sobre presupuesto")
      plotly::layout(grafica, shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1, yref = "paper",
                                                 line = list(color = "#212529", dash = "dash", width = 1.5))),
                     xaxis = list(range = c(min(0, 1.2 * x$Cumplimiento), 1.2 * max(1, x$Cumplimiento))))
    })
    output$cumplimiento_nota <- racafeShiny::racafeRenderUI({
      x <- subgrupos()[!is.finite(subgrupos()$Cumplimiento), ]
      gasto <- x[x$Valor != 0, ]
      racafeForms::racafeNoticeList(variant = "footnote", items = c(
        sprintf("Cumplimiento proyectado al cierre de %s: %s. Repite el mes de análisis en los meses que faltan.",
                format(periodo()$mes, "%Y"), .porcentaje(utils::tail(detalle()$CumpProy, 1))),
        "La línea punteada marca el 100% del presupuesto.",
        if (nrow(gasto)) paste("Gasto sin presupuesto:", paste0(
          gasto$Subgrupo, " (", .formatear(gasto$Valor, "miles"), ")", collapse = "; ")),
        if (any(x$Valor == 0)) paste("Sin presupuesto ni ejecución:", toString(x$Subgrupo[x$Valor == 0]))))
    })
  })
}
