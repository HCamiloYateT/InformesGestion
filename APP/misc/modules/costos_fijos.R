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
             PptoAnual = valores$PptoAcum + valores$Ppto * faltan,
             CumpProy = .dividir(valores$Acum + valores$Mes * faltan, valores$PptoAcum + valores$Ppto * faltan))
}

## Las columnas del mes o del acumulado, con los mismos nombres
.corte_costos <- function(datos, acumulado) {
  columnas <- if (acumulado) c("Acum", "AcumAnt", "PptoAcum", "CumpAcum") else c("Mes", "MesAnt", "Ppto", "CumpMes")
  stats::setNames(datos[c("Subgrupo", columnas)], c("Subgrupo", "Valor", "Anterior", "Presupuesto", "Cumplimiento"))
}

# Presentación ----
.color_ejecucion <- function(x) ifelse(is.finite(x) & x > .limite_ejecucion, "#C0392B", "#1A7A5E")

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

## Títulos de la tabla y de la descarga, con el mes y el año del periodo
.titulos_costos <- function(periodo) {
  corto <- function(x) paste(meses_abrev_es[as.integer(format(x, "%m"))], format(x, "%Y"))
  mayuscula <- function(x) sub("^(.)", "\\U\\1", x, perl = TRUE)
  anho <- format(periodo$mes, "%Y")
  c(Subgrupo = "Subgrupo", Mes = mayuscula(corto(periodo$hasta)), Acum = paste("Acum.", anho),
    MesAnt = mayuscula(corto(periodo$hasta_ant)), AcumAnt = paste("Acum.", periodo$anho_ant),
    Ppto = "Ppto. mes", CumpMes = paste("Cump.", corto(periodo$hasta)), CumpAcum = paste("Cump. acum.", anho),
    PptoAnual = paste("Ppto. anual", anho), CumpProy = paste("Cump. proy.", anho))
}

# UI ----
.cajas_costos <- list(ejecutado = c("Costo ejecutado", "coins"), presupuesto = c("Presupuesto", "file-invoice-dollar"),
                      saldo = c("Saldo del presupuesto", "scale-balanced"),
                      ejecucion = c("Cumplimiento", "gauge-high"))

.costos_fijos_ui <- function(id) {
  ns <- shiny::NS(id)
  .detalle_ui(ns, .cajas_costos,
    shiny::tagList(.buscador(ns, "Buscar subgrupo"), .botones(ns("ejecucion"), c("Todos", "Con ejecución"))),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      shiny::tabPanel("Detalle por subgrupo", value = "detalle",
        shiny::div(class = "mt-3", style = "overflow-x:auto;", .tabla_ui(ns("tabla")))),
      shiny::tabPanel("Composición", value = "composicion",
        plotly::plotlyOutput(ns("composicion"), height = "auto"), shiny::uiOutput(ns("composicion_nota"))),
      shiny::tabPanel("Cumplimiento", value = "cumplimiento",
        plotly::plotlyOutput(ns("cumplimiento"), height = "auto"), shiny::uiOutput(ns("cumplimiento_nota")))))
}

# Server ----
.costos_fijos_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    detalle <- shiny::reactive({
      elegido <- shiny::req(universo())
      .detalle_costos_fijos(periodo(), elegido$rubro, elegido$sucursal)
    })
    corte <- shiny::reactive(.corte_costos(shiny::req(detalle()), periodo()$acumulado))
    total <- shiny::reactive(corte()[corte()$Subgrupo == "TOTAL", ])
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)

    ## Los filtros eligen las filas de la tabla, las gráficas y la descarga; no cambian el total ni las cajas
    filtradas <- shiny::reactive({
      datos <- corte()
      datos$Subgrupo != "TOTAL" & .contiene(buscar(), datos$Subgrupo) &
        (.texto(input$ejecucion) != "Con ejecución" | datos$Valor != 0)
    })
    visibles <- shiny::reactive(detalle()[filtradas() | detalle()$Subgrupo == "TOTAL", ])
    subgrupos <- shiny::reactive(corte()[filtradas(), ])

    .cajas_server(names(.cajas_costos), shiny::reactive({
      if (is.null(detalle())) return(NULL)
      x <- total()
      list(ejecutado = .formatear(x$Valor, "miles"), presupuesto = .formatear(x$Presupuesto, "miles"),
           saldo = .formatear(x$Presupuesto - x$Valor, "miles"),
           ejecucion = .resaltar(.porcentaje(x$Cumplimiento), .color_ejecucion(x$Cumplimiento)))
    }), shiny::reactive({
      x <- total()
      anual <- utils::tail(detalle(), 1)
      list(ejecutado = .nota_anterior(x$Valor, x$Anterior, periodo(), "miles"),
           presupuesto = paste("Anual:", .formatear(anual$PptoAnual, "miles")),
           saldo = if (x$Presupuesto >= x$Valor) "Sin ejecutar" else "Exceso sobre el presupuesto",
           ejecucion = paste("Proyectado al cierre del año:", .porcentaje(anual$CumpProy)))
    }))

    ## Detalle
    estilo <- function(valor, indice, columna) {
      negrilla <- if (visibles()$Subgrupo[indice] == "TOTAL") "bold"
      if (columna %in% c("MesAnt", "AcumAnt")) return(list(color = "#6C757D", fontWeight = negrilla))
      if (startsWith(columna, "Cump") && is.finite(valor)) {
        return(list(color = .color_ejecucion(valor), fontWeight = if (valor > .limite_ejecucion) "bold" else negrilla))
      }
      list(fontWeight = negrilla)
    }
    columnas <- names(.titulos_costos(.definir_periodo(fecha_ej, TRUE)))
    # Las columnas cambian de título con el periodo: el encabezado se pone al dibujar la tabla
    especificaciones <- sapply(columnas, function(x) {
      tipo <- if (x == "Subgrupo") "texto" else if (startsWith(x, "Cump")) "porcentaje" else "miles"
      .especificar(NULL, tipo, align = if (x == "Subgrupo") "left" else "right", style = estilo)
    }, simplify = FALSE)
    racafeModulos::TablaVancouver("tabla", data = shiny::reactive(visibles()[columnas]), col_specs = especificaciones,
      etiquetas_fn = function(x) as.list(.titulos_costos(periodo())[x]), id_col = "Subgrupo", searchable = FALSE,
      descargable = FALSE, page_size = 500, tabla_fn = function(...) .tabla_base(..., min_width = "1000px"),
      footer = shiny::reactive(sprintf("Se muestran %s de %s subgrupos; el total los incluye todos.",
                                       sum(filtradas()), nrow(detalle()) - 1)))

    ## Composición: participación de cada subgrupo en el total; con total cero, sus valores
    output$composicion <- racafeShiny::racafeRenderPlotly({
      x <- subgrupos()[subgrupos()$Valor != 0, ]
      shiny::validate(shiny::need(nrow(x), "No hay ejecución en el periodo."))
      x <- x[order(-x$Valor), ]
      parte <- .dividir(x$Valor, total()$Valor)
      con_parte <- all(is.finite(parte))
      texto <- paste0(.formatear(x$Valor, "miles0"), if (con_parte) paste0(" (", .porcentaje(parte), ")"))
      .barras(x$Subgrupo, if (con_parte) parte else x$Valor / 1000, texto,
              paste0(x$Subgrupo, "<br>", periodo()$titulo, "<br>", texto), ifelse(x$Valor < 0, "#C0392B", "#25658A"),
              if (con_parte) "Participación en el costo ejecutado" else "Miles de $COP", con_parte)
    })
    output$composicion_nota <- racafeShiny::racafeRenderUI({
      notas <- c("Participación sobre el total del rubro. No se grafican los subgrupos sin ejecución.",
        if (total()$Valor <= 0) "El total no es positivo: la participación no aplica y se muestran los valores.",
        if (any(subgrupos()$Valor < 0)) "Los reversos contables van a la izquierda de cero.")
      .nota(notas)
    })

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
      x <- subgrupos()[!is.finite(subgrupos()$Cumplimiento) & subgrupos()$Valor != 0, ]
      .nota("La línea punteada marca el 100% del presupuesto. En rojo, lo que pasa del 101%.",
            if (nrow(x)) paste("Costo sin presupuesto:", paste0(x$Subgrupo, " (", .formatear(x$Valor, "miles"), ")",
                                                                collapse = "; ")))
    })

    ## Descarga: valores en pesos
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("CostosFijos", universo()$sucursal),
      content = function(file) {
        titulos <- .titulos_costos(periodo())
        es_cumplimiento <- startsWith(names(titulos), "Cump")
        titulos[-1] <- paste(titulos, ifelse(es_cumplimiento, "(%)", "($COP)"))[-1]
        .guardar_excel(list(Subgrupos = stats::setNames(visibles()[names(titulos)], titulos),
          Nota = .nota_excel(periodo(), universo()$sucursal, paste("Rubro:", universo()$rubro),
            paste("Subgrupos:", input$ejecucion), paste("Búsqueda:", .texto(buscar())),
            "El total incluye todos los subgrupos.",
            "El cumplimiento proyectado repite el mes de análisis en los meses que faltan del año.")), file)
      })
  })
}
