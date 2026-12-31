# Detalle de costos fijos y de puntos de compra: año anterior, proyección y composición por subgrupo ----
# Los fijos se comparan con su presupuesto; los puntos de compra no tienen y se abren por punto
.limite_ejecucion <- 1.01  # Sobre este cumplimiento el valor va en rojo

# Datos ----
.del_rubro <- function(costos, rubro, sucursal) {
  costos[(sucursal == "TOTAL" | costos$Sucursal == sucursal) &
           (rubro == "TOTAL" | .sin_clasificar(costos$Grupo) == rubro), ]
}

## Subgrupos de un rubro en pesos, o los rubros con nivel = "Grupo", y el total de última fila.
## La proyección repite el mes en los que faltan del año
.detalle_costos_fijos <- function(periodo, rubro, sucursal, costos = costos_fijos, nivel = "Subgrupo") {
  datos <- .del_rubro(costos, rubro, sucursal)
  if (!"Presupuesto" %in% names(datos)) datos$Presupuesto <- rep(0, nrow(datos))
  datos$Subgrupo <- .sin_clasificar(datos[[nivel]])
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
             Proy = valores$Acum + valores$Mes * faltan, PptoAnual = valores$PptoAcum + valores$Ppto * faltan,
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
.titulos_costos <- function(periodo, con_ppto = TRUE) {
  corto <- function(x) paste(meses_abrev_es[as.integer(format(x, "%m"))], format(x, "%Y"))
  mayuscula <- function(x) sub("^(.)", "\\U\\1", x, perl = TRUE)
  anho <- format(periodo$mes, "%Y")
  titulos <- c(Subgrupo = "Subgrupo", Mes = mayuscula(corto(periodo$hasta)), Acum = paste("Acum.", anho),
    MesAnt = mayuscula(corto(periodo$hasta_ant)), AcumAnt = paste("Acum.", periodo$anho_ant),
    Ppto = "Ppto. mes", CumpMes = paste("Cump.", corto(periodo$hasta)), CumpAcum = paste("Cump. acum.", anho),
    PptoAnual = paste("Ppto. anual", anho), CumpProy = paste("Cump. proy.", anho))
  if (con_ppto) titulos else c(titulos[c("Subgrupo", "Mes", "Acum", "MesAnt", "AcumAnt")],
                               Proy = paste("Proyección", anho))
}

# UI ----
.cajas_costos <- list(ejecutado = c("Costo ejecutado", "coins"), presupuesto = c("Presupuesto", "file-invoice-dollar"),
                      saldo = c("Saldo del presupuesto", "scale-balanced"),
                      ejecucion = c("Cumplimiento", "gauge-high"))

.cajas_puntos <- list(ejecutado = c("Costo ejecutado", "coins"), proyectado = c("Proyección del año", "chart-line"),
                      puntos = c("Puntos de compra", "location-dot"),
                      subgrupos = c("Mayor costo", "layer-group"))

## Explica la proyección; el presupuesto solo existe en los costos fijos
.metodologia_costos <- function(con_ppto) {
  c(paste("La proyección estima el costo al cierre del año: lo ejecutado de enero al mes de análisis,",
          "más el costo del mes de análisis por cada mes que falta."),
    "Ejemplo: en octubre se suma lo ejecutado de enero a octubre y dos veces el costo de octubre.",
    if (con_ppto) c(
      "Presupuesto anual: el de enero al mes de análisis, más el del mes de análisis por cada mes que falta.",
      "Cumplimiento proyectado: proyección del costo sobre el presupuesto anual. Pasa a rojo por encima del 101%.",
      "Los beneficios por mera liberalidad no se presupuestan: su presupuesto es lo ejecutado."),
    "Un costo que no se repite todos los meses puede subir o bajar la proyección.",
    "En diciembre no se proyecta: es lo ejecutado.")
}

## Con `rubros` se elige el rubro en el detalle: sin elegir compara los rubros y al elegir uno, sus subgrupos
.costos_ui <- function(id, con_ppto, rubros = NULL) {
  ns <- shiny::NS(id)
  lista <- if (length(rubros)) htmltools::tagAppendAttributes(class = "mb-0", racafeForms::racafeInputSelect(
    "rubro", NULL, choices = c("Todos los rubros" = "", stats::setNames(rubros, rubros)), selected = "",
    uppercase = FALSE, width = "300px", ns = ns))
  .detalle_ui(ns, if (con_ppto) .cajas_costos else .cajas_puntos, metodologia = .metodologia_costos(con_ppto),
    shiny::tagList(lista, .buscador(ns, if (length(rubros)) "Buscar" else "Buscar subgrupo"),
                   .botones(ns("ejecucion"), c("Todos", "Con ejecución"))),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      shiny::tabPanel(if (length(rubros)) "Detalle" else "Detalle por subgrupo", value = "detalle",
        shiny::div(class = "mt-3", style = "overflow-x:auto;", .tabla_ui(ns("tabla")))),
      shiny::tabPanel("Composición", value = "composicion",
        plotly::plotlyOutput(ns("composicion"), height = "auto"), shiny::uiOutput(ns("composicion_nota"))),
      if (con_ppto) shiny::tabPanel("Cumplimiento", value = "cumplimiento",
        plotly::plotlyOutput(ns("cumplimiento"), height = "auto"), shiny::uiOutput(ns("cumplimiento_nota")))
      else shiny::tabPanel("Puntos de compra", value = "puntos",
        plotly::plotlyOutput(ns("puntos_grafica"), height = "auto"),
        .nota("Participación sobre el total del rubro. La búsqueda elige los costos que se suman."))))
}
.costos_fijos_ui <- function(id) .costos_ui(id, TRUE)
.puntos_compra_ui <- function(id) .costos_ui(id, FALSE)

# Server ----
.costos_fijos_server <- function(id, universo, periodo) .costos_server(id, universo, periodo, costos_fijos)
.puntos_compra_server <- function(id, universo, periodo) .costos_server(id, universo, periodo, costos_puntos)

.costos_server <- function(id, universo, periodo, costos, por_rubro = FALSE) {
  con_ppto <- "Presupuesto" %in% names(costos)
  shiny::moduleServer(id, function(input, output, session) {
    rubro <- shiny::reactive({
      elegido <- if (por_rubro) .texto(input$rubro) else ""
      if (nzchar(elegido)) elegido else shiny::req(universo())$rubro
    })
    nivel <- shiny::reactive(if (por_rubro && rubro() == "TOTAL") "Grupo" else "Subgrupo")
    plural <- shiny::reactive(if (nivel() == "Grupo") "rubros" else "subgrupos")
    detalle <- shiny::reactive({
      .detalle_costos_fijos(periodo(), rubro(), shiny::req(universo())$sucursal, costos, nivel())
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

    ## Costo por punto de compra del rubro, en el periodo
    puntos <- shiny::reactive({
      elegido <- shiny::req(universo())
      x <- .en_periodo(.del_rubro(costos, rubro(), elegido$sucursal), periodo()$desde, periodo()$hasta)
      x$Subgrupo <- .sin_clasificar(x[[nivel()]])
      as.data.frame(x[x$Valor != 0, ])
    })
    ## De mayor a menor, con su participación en el rubro
    por_punto <- function(datos) {
      if (!nrow(datos)) return(data.frame(PuntoCompra = character(), Valor = numeric()))
      x <- stats::aggregate(datos["Valor"], datos["PuntoCompra"], sum)
      x[order(-x$Valor), ]
    }
    mayor <- function(nombres, valores) {
      if (!length(valores)) return("Sin costo en el periodo")
      i <- which.max(valores)
      sprintf("Mayor: %s (%s)", nombres[i], .porcentaje(.dividir(valores[i], total()$Valor)))
    }

    .cajas_server(names(if (con_ppto) .cajas_costos else .cajas_puntos), shiny::reactive({
      if (is.null(detalle())) return(NULL)
      x <- total()
      if (!con_ppto) return(list(ejecutado = .formatear(x$Valor, "miles"),
        proyectado = .formatear(utils::tail(detalle()$Proy, 1), "miles"),
        puntos = .formatear(nrow(por_punto(puntos())), "coma"),
        subgrupos = {
          subgrupo <- corte()[corte()$Subgrupo != "TOTAL", ]
          .formatear(if (any(subgrupo$Valor != 0)) max(subgrupo$Valor) else 0, "miles")
        }))
      list(ejecutado = .formatear(x$Valor, "miles"), presupuesto = .formatear(x$Presupuesto, "miles"),
           saldo = .formatear(x$Presupuesto - x$Valor, "miles"),
           ejecucion = .resaltar(.porcentaje(x$Cumplimiento), .color_ejecucion(x$Cumplimiento)))
    }), shiny::reactive({
      x <- total()
      anual <- utils::tail(detalle(), 1)
      if (!con_ppto) {
        punto <- por_punto(puntos())
        subgrupo <- corte()[corte()$Subgrupo != "TOTAL" & corte()$Valor != 0, ]
        return(list(ejecutado = .nota_anterior(x$Valor, x$Anterior, periodo(), "miles"),
          proyectado = paste("Ejecutado del año:", .formatear(anual$Acum, "miles")),
          puntos = mayor(punto$PuntoCompra, punto$Valor),
           subgrupos = sub("Mayor: ", "", mayor(subgrupo$Subgrupo, subgrupo$Valor))))
      }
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
    columnas <- names(.titulos_costos(.definir_periodo(fecha_ej, TRUE), con_ppto))
    # Las columnas cambian de título con el periodo: el encabezado se pone al dibujar la tabla
    especificaciones <- sapply(columnas, function(x) {
      tipo <- if (x == "Subgrupo") "texto" else if (startsWith(x, "Cump")) "porcentaje" else "miles"
      .especificar(NULL, tipo, align = if (x == "Subgrupo") "left" else "right", style = estilo)
    }, simplify = FALSE)
    racafeModulos::TablaVancouver("tabla", data = shiny::reactive(visibles()[columnas]), col_specs = especificaciones,
      etiquetas_fn = function(x) {
        titulos <- .titulos_costos(periodo(), con_ppto)
        titulos[["Subgrupo"]] <- if (nivel() == "Grupo") "Rubro" else "Subgrupo"
        as.list(titulos[x])
      }, id_col = "Subgrupo", searchable = FALSE, descargable = FALSE, page_size = 500,
      tabla_fn = function(...) .tabla_base(..., min_width = "1000px"),
      footer = shiny::reactive(sprintf("Se muestran %s de %s %s; el total los incluye todos.",
                                       sum(filtradas()), nrow(detalle()) - 1, plural())))

    ## Composición: participación de cada subgrupo en el total; con total cero, sus valores
    participacion <- function(nombres, valores) {
      shiny::validate(shiny::need(any(valores != 0), "No hay ejecución en el periodo."))
      orden <- order(-valores)
      orden <- orden[valores[orden] != 0]
      nombres <- nombres[orden]
      valores <- valores[orden]
      parte <- .dividir(valores, total()$Valor)
      con_parte <- all(is.finite(parte))
      texto <- paste0(.formatear(valores, "miles0"), if (con_parte) paste0(" (", .porcentaje(parte), ")"))
      .barras(nombres, if (con_parte) parte else valores / 1000, texto,
              paste0(nombres, "<br>", periodo()$titulo, "<br>", texto), ifelse(valores < 0, "#C0392B", "#25658A"),
              if (con_parte) "Participación en el costo ejecutado" else "Miles de $COP", con_parte)
    }
    output$composicion <- racafeShiny::racafeRenderPlotly(participacion(subgrupos()$Subgrupo, subgrupos()$Valor))
    output$puntos_grafica <- racafeShiny::racafeRenderPlotly({
      x <- por_punto(puntos()[puntos()$Subgrupo %in% subgrupos()$Subgrupo, ])
      participacion(x$PuntoCompra, x$Valor)
    })
    output$composicion_nota <- racafeShiny::racafeRenderUI({
      notas <- c("Participación sobre el total del rubro. No se grafica lo que no tiene ejecución.",
        if (total()$Valor <= 0) "El total no es positivo: la participación no aplica y se muestran los valores.",
        if (any(subgrupos()$Valor < 0)) "Los reversos contables van a la izquierda de cero.")
      .nota(notas)
    })

    ## Cumplimiento: solo se grafica lo que tiene presupuesto; el resto se informa
    output$cumplimiento <- racafeShiny::racafeRenderPlotly({
      x <- subgrupos()[is.finite(subgrupos()$Cumplimiento), ]
      shiny::validate(shiny::need(nrow(x), "No hay presupuesto en el periodo."))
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
      filename = function() .nombre_archivo(if (con_ppto) "CostosFijos" else "PuntosCompra", universo()$sucursal),
      content = function(file) {
        titulos <- .titulos_costos(periodo(), con_ppto)
        es_cumplimiento <- startsWith(names(titulos), "Cump")
        titulos[["Subgrupo"]] <- if (nivel() == "Grupo") "Rubro" else "Subgrupo"
        titulos[-1] <- paste(titulos, ifelse(es_cumplimiento, "(%)", "($COP)"))[-1]
        hojas <- list(Subgrupos = stats::setNames(visibles()[names(titulos)], titulos))
        if (!con_ppto) {
          x <- puntos()[puntos()$Subgrupo %in% subgrupos()$Subgrupo, ]
          columnas <- c(Sucursal = "Sucursal", PuntoCompra = "Punto de compra", Subgrupo = titulos[["Subgrupo"]],
                        Valor = "Valor ($COP)")
          if (nrow(x)) x <- stats::aggregate(x["Valor"], x[names(columnas)[1:3]], sum)
          hojas$Puntos <- stats::setNames(x[names(columnas)], columnas)
        }
        .guardar_excel(c(hojas, list(Nota = .nota_excel(periodo(), universo()$sucursal, paste("Rubro:", rubro()),
            paste("Filtro:", input$ejecucion), paste("Búsqueda:", .texto(buscar())),
            paste("El total incluye todos los", plural()),
            .metodologia_costos(con_ppto)))), file)
      })
  })
}
