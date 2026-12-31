# Detalle de un indicador de una trilladora ----
# Muestra su composición, si la tiene, y su mes a mes. Cada indicador se define en trilladora.R con:
#   valor(periodo), formato y sumable; y, si aplican, comparar (presupuesto o meta), desglose, adicional y calidades

# Datos ----
.leer_en <- function(periodo) function(datos) .en_periodo(datos, periodo$desde, periodo$hasta)

## Filas de una tabla del Consolidado para una sola sucursal
.filas_sucursal <- function(tabla, periodo, sucursal) {
  lapply(tabla(.leer_en(periodo), periodo), function(x) {
    list(concepto = x$concepto, formato = x$formato, valor = x$valor[[sucursal]], color = x$color[[sucursal]])
  })
}

## El mes y el acumulado del año de análisis y del anterior
.cuatro_periodos <- function(periodo) {
  list(Mes = .definir_periodo(periodo$mes, FALSE), Acum = .definir_periodo(periodo$mes, TRUE),
       MesAnt = .definir_periodo(periodo$hasta_ant, FALSE), AcumAnt = .definir_periodo(periodo$hasta_ant, TRUE))
}

## Los conceptos de una tabla en los cuatro periodos. Un rubro que falta en uno está en cero; el total va al final
.desglosar <- function(tabla, periodo, sucursal) {
  filas <- lapply(.cuatro_periodos(periodo), function(p) .filas_sucursal(tabla, p, sucursal))
  todas <- do.call(c, unname(filas))
  concepto <- vapply(todas, `[[`, "", "concepto")
  formato <- vapply(todas, `[[`, "", "formato")
  orden <- unique(concepto)
  orden <- c(setdiff(orden, "TOTAL"), intersect(orden, "TOTAL"))
  valores <- lapply(filas, function(x) {
    valor <- vapply(x, `[[`, 0, "valor")[match(orden, vapply(x, `[[`, "", "concepto"))]
    ifelse(orden %in% vapply(x, `[[`, "", "concepto"), valor, 0)
  })
  data.frame(Concepto = orden, Formato = formato[match(orden, concepto)], valores)
}

## De enero al mes de análisis, con el año anterior y lo que se compara; la última fila es el acumulado
.mes_a_mes <- function(indicador, periodo) {
  meses <- seq(racafeCore::PrimerDia(periodo$mes, uni = "year"), periodo$mes, by = "month")
  periodos <- c(lapply(meses, .definir_periodo, FALSE), list(.definir_periodo(periodo$mes, TRUE)))
  anteriores <- lapply(periodos, function(p) .definir_periodo(p$hasta_ant, p$acumulado))
  datos <- data.frame(Mes = c(.mes_corto(meses), "ACUMULADO"),
                      Valor = vapply(periodos, indicador$valor, 0), Anterior = vapply(anteriores, indicador$valor, 0))
  datos$Variacion <- .cambio(datos$Valor, datos$Anterior, indicador$formato)
  if (!is.null(indicador$comparar)) {
    datos$Comparado <- vapply(periodos, indicador$comparar$valor, 0)
    if (indicador$comparar$cumplimiento) datos$Cumplimiento <- .dividir(datos$Valor, datos$Comparado)
  }
  datos
}

## Kilos por calidad del periodo y del anterior, en pergamino seco y los demás
.por_calidad <- function(datos, periodo, sucursal) {
  datos <- datos[datos$Sucursal == sucursal, ]
  datos$Grupo <- ifelse(datos$Pergamino == "PERGAMINO SECO", "PERGAMINO SECO", "OTROS PERGAMINOS")
  sumar <- function(desde, hasta) {
    x <- .en_periodo(datos, desde, hasta)
    list(x$Kilos, x$Grupo, x$Calidad)
  }
  vigente <- sumar(periodo$desde, periodo$hasta)
  anterior <- sumar(periodo$desde_ant, periodo$hasta_ant)
  x <- data.frame(Grupo = c(vigente[[2]], anterior[[2]]), Calidad = c(vigente[[3]], anterior[[3]]),
                  Kilos = c(vigente[[1]], 0 * anterior[[1]]), Anterior = c(0 * vigente[[1]], anterior[[1]]))
  if (!nrow(x)) return(NULL)
  x <- stats::aggregate(x[c("Kilos", "Anterior")], x[c("Grupo", "Calidad")], sum)
  x <- x[x$Kilos != 0 | x$Anterior != 0, ]
  if (!nrow(x)) return(NULL)
  x$Participacion <- .dividir(x$Kilos, sum(x$Kilos))
  x[order(x$Grupo != "PERGAMINO SECO", -x$Kilos, x$Calidad), ]
}

# Presentación ----
.mes_corto <- function(fecha) {
  sub("^(.)", "\\U\\1", paste(meses_abrev_es[as.integer(format(fecha, "%m"))], format(fecha, "%Y")), perl = TRUE)
}

## Variación frente al año anterior, también cuando este es negativo; los porcentajes, en puntos
.cambio <- function(valor, anterior, formato) {
  if (formato == "porcentaje") valor - anterior else .dividir(valor - anterior, abs(anterior))
}
.texto_cambio <- function(cambio, formato) {
  if (formato != "porcentaje") return(.con_signo(cambio, "porcentaje"))
  paste0(.con_signo(100 * cambio, "numero"), ifelse(is.finite(cambio), " pp", ""))
}

## Títulos de los cuatro periodos
.titulos_periodos <- function(periodo) .titulos_costos(periodo)[c("Mes", "Acum", "MesAnt", "AcumAnt")]

.grupos_producto <- function(producto) {
  convencionales <- c("EXCELSOS", "SUPREMOS, DUNKIN Y MILLSTONE", "PRODUCTO DE COLOMBIA", "PRACTICES", "4C Y CRECER")
  diferenciados <- c("CERTIFICADOS", "REGIONALES", "PERFIL DE TAZA", "FINCA")
  ifelse(producto %in% convencionales, "CONVENCIONALES", ifelse(producto %in% diferenciados, "DIFERENCIADOS",
    ifelse(producto == "CONSUMOS Y PASILLAS SACOS DE 70KG", "COPRODUCTOS", producto)))
}

.colores_serie <- c("#25658A", "#F39C12", "#1A7A5E", "#8E99A8", "#DA291C", "#6F4E9B", "#212529")

## Participación de cada grupo en los cuatro periodos; un periodo sin un total positivo queda vacío
.grafica_distribucion <- function(datos, titulos, agrupar) {
  datos <- datos[datos$Concepto != "TOTAL", ]
  valores <- rowsum(as.matrix(datos[names(titulos)]), agrupar(datos$Concepto), reorder = FALSE)
  valores <- valores[rowSums(abs(valores)) > 0, , drop = FALSE]
  shiny::validate(shiny::need(nrow(valores), "No hay registros en estos periodos."))
  total <- colSums(valores)
  partes <- sweep(valores, 2, ifelse(total > 0, total, NA), "/")
  periodos <- factor(titulos, rev(titulos))
  grafica <- plotly::plot_ly(height = 300)
  for (i in seq_len(nrow(partes))) {
    grafica <- plotly::add_bars(grafica, x = partes[i, ], y = periodos, name = rownames(partes)[i], orientation = "h",
      marker = list(color = .colores_serie[(i - 1) %% length(.colores_serie) + 1]), hoverinfo = "text",
      hovertext = paste0(titulos, "<br><b>", rownames(partes)[i], "</b>: ", .porcentaje(partes[i, ])),
      textposition = "none")
  }
  grafica <- plotly::layout(grafica, barmode = "stack", margin = list(l = 10, r = 10, t = 10),
    xaxis = list(title = "", tickformat = ",.0%"), yaxis = list(title = ""),
    legend = list(orientation = "h", y = -0.15))
  plotly::config(grafica, displayModeBar = FALSE)
}

## Barras del año, línea gris del anterior y línea punteada de lo que se compara
.grafica_meses <- function(datos, indicador, periodo) {
  datos <- datos[datos$Mes != "ACUMULADO", ]
  escala <- if (startsWith(indicador$formato, "miles")) 1000 else 1
  meses <- factor(datos$Mes, datos$Mes)
  anho <- format(periodo$mes, "%Y")
  ayuda <- function(nombre, valor) {
    paste0(datos$Mes, "<br>", nombre, ": <b>", .formatear(valor, indicador$formato), "</b>")
  }
  grafica <- plotly::plot_ly(x = meses, height = 320)
  grafica <- plotly::add_bars(grafica, y = datos$Valor / escala, name = anho, marker = list(color = "#25658A"),
    hoverinfo = "text", hovertext = ayuda(anho, datos$Valor), textposition = "none")
  grafica <- plotly::add_trace(grafica, y = datos$Anterior / escala, name = periodo$anho_ant, type = "scatter",
    mode = "lines+markers", line = list(color = "#8E99A8"), marker = list(color = "#8E99A8"), hoverinfo = "text",
    hovertext = ayuda(paste("Mismo mes de", periodo$anho_ant), datos$Anterior))
  if (!is.null(datos$Comparado)) {
    grafica <- plotly::add_trace(grafica, y = datos$Comparado / escala, name = indicador$comparar$nombre,
      type = "scatter", mode = "lines+markers", line = list(color = "#DA291C", dash = "dash"),
      marker = list(color = "#DA291C"), hoverinfo = "text",
      hovertext = ayuda(indicador$comparar$nombre, datos$Comparado))
  }
  # Un porcentaje alto no se distinguiría desde cero
  bajo <- min(c(datos$Valor, datos$Anterior, datos$Comparado), na.rm = TRUE)
  rango <- if (indicador$formato == "porcentaje" && is.finite(bajo) && bajo > 0.5) c(max(bajo - 0.05, 0), 1.005)
  grafica <- plotly::layout(grafica, margin = list(l = 10, r = 10, t = 10), xaxis = list(title = ""),
    yaxis = list(title = indicador$unidad, range = rango, zerolinecolor = "#495057",
                 tickformat = if (indicador$formato == "porcentaje") ",.0%" else ",.0f"),
    legend = list(orientation = "h", y = -0.15))
  plotly::config(grafica, displayModeBar = FALSE)
}

## Una tabla de textos ya con formato: el total en negrilla, el año anterior en gris y los textos a la izquierda
.tabla_textos <- function(id, datos, titulos, ...) {
  estilo <- function(valor, indice, columna) {
    primera <- datos()[[1]][indice]
    list(fontWeight = if (primera %in% c("TOTAL", "ACUMULADO") || startsWith(primera, "7. ")) "bold",
         color = if (columna %in% c("MesAnt", "AcumAnt", "Anterior")) "#6C757D")
  }
  columnas <- c("Concepto", "Mes", "Valor", "Acum", "MesAnt", "AcumAnt", "Anterior", "Variacion", "Comparado",
                "Cumplimiento", "Participacion", "Producto", "CostoEstandar", "Sacos", "Ingresos", "Costos", "Utilidad",
                "PorSaco", "Rubro", "Subgrupo", "Calculo", "Calidad", "Kilos")
  racafeModulos::TablaVancouver(id, data = datos, sortable = FALSE, searchable = FALSE, descargable = FALSE,
    page_size = .sin_paginas, tabla_fn = .tabla_base,
    col_specs = sapply(columnas, function(x) {
      c(list(style = estilo), if (x %in% c("Calculo", "Subgrupo")) list(align = "left"))
    }, simplify = FALSE),
    etiquetas_fn = function(x) as.list(titulos()[x]), ...)
}

# UI ----
.cajas_indicador <- function(indicador) {
  c(list(valor = c("Valor del periodo", "chart-simple")),
    if (!is.null(indicador$comparar) && indicador$comparar$cumplimiento) {
      list(comparado = c("Cumplimiento", "gauge-high"))
    } else if (indicador$sumable) list(promedio = c("Promedio mensual del año", "calculator")),
    list(mayor = c("Mes más alto del año", "arrow-up")),
    if (!is.null(indicador$calidades)) list(principal = c("Pergamino seco", "seedling"))
    else if (!is.null(indicador$desglose)) list(principal = c("Mayor participación", "ranking-star"))
    else list(menor = c("Mes más bajo del año", "arrow-down")))
}

.indicador_ui <- function(id, indicador) {
  ns <- shiny::NS(id)
  dos <- function(tabla, grafica) {
    shiny::fluidRow(class = "mt-3", shiny::column(12, class = "col-lg-7", style = "overflow-x:auto;", tabla),
                    shiny::column(12, class = "col-lg-5", grafica))
  }
  .detalle_ui(ns, .cajas_indicador(indicador), NULL, metodologia = indicador$metodologia,
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      if (!is.null(indicador$calidades)) shiny::tabPanel("Calidades", value = "calidades",
        dos(.tabla_ui(ns("calidades")), plotly::plotlyOutput(ns("grafica_calidades"), height = "auto"))),
      if (!is.null(indicador$desglose)) shiny::tabPanel("Composición", value = "desglose",
        dos(.tabla_ui(ns("desglose")), plotly::plotlyOutput(ns("distribucion"), height = "300px"))),
      if (!is.null(indicador$adicional)) shiny::tabPanel(indicador$adicional$titulo, value = "adicional",
        shiny::div(class = "mt-3", style = "overflow-x:auto;", .tabla_ui(ns("adicional")))),
      shiny::tabPanel("Mes a mes", value = "meses",
        plotly::plotlyOutput(ns("grafica_meses"), height = "320px"),
        shiny::div(style = "overflow-x:auto;", .tabla_ui(ns("meses"))))))
}

# Server ----
## `apertura` cambia cada vez que se abre el detalle
.indicador_server <- function(id, indicador, sucursal, periodo, apertura) {
  shiny::moduleServer(id, function(input, output, session) {
    formato <- indicador$formato
    meses <- shiny::reactive(.mes_a_mes(indicador, periodo()))
    actual <- shiny::reactive(c(Valor = indicador$valor(periodo()), Anterior = indicador$valor(
      .definir_periodo(periodo()$hasta_ant, periodo()$acumulado))))
    columna <- shiny::reactive(if (periodo()$acumulado) "Acum" else "Mes")

    ## Mes a mes ----
    output$grafica_meses <- racafeShiny::racafeRenderPlotly(.grafica_meses(meses(), indicador, periodo()))
    titulos_meses <- shiny::reactive(c(Mes = "Mes", Valor = format(periodo()$mes, "%Y"), Anterior = periodo()$anho_ant,
      Variacion = "Variación", Comparado = indicador$comparar$nombre, Cumplimiento = "Cumplimiento"))
    .tabla_textos("meses", shiny::reactive({
      x <- meses()
      x$Variacion <- .texto_cambio(x$Variacion, formato)
      for (n in intersect(c("Valor", "Anterior", "Comparado"), names(x))) x[[n]] <- .formatear(x[[n]], formato)
      if (!is.null(x$Cumplimiento)) x$Cumplimiento <- .formatear(x$Cumplimiento, "porcentaje")
      x
    }), titulos_meses)

    ## Composición ----
    tabla_periodos <- function(nombre, tabla) {
      datos <- shiny::reactive(.desglosar(tabla, periodo(), sucursal))
      .tabla_textos(nombre, shiny::reactive({
        x <- datos()
        formatear <- function(valor) mapply(.formatear, valor, x$Formato, USE.NAMES = FALSE)
        ant <- paste0(columna(), "Ant")
        cambio <- mapply(function(a, b, f) .texto_cambio(.cambio(a, b, f), f), x[[columna()]], x[[ant]], x$Formato)
        data.frame(Concepto = x$Concepto, lapply(x[c("Mes", "Acum", "MesAnt", "AcumAnt")], formatear),
                   Variacion = unname(cambio))
      }), shiny::reactive(c(Concepto = " ", .titulos_periodos(periodo()),
                            Variacion = if (periodo()$acumulado) "Var. acumulada" else "Var. del mes")))
      datos
    }
    desglose <- if (!is.null(indicador$desglose)) tabla_periodos("desglose", indicador$desglose)
    adicional <- if (!is.null(indicador$adicional)) tabla_periodos("adicional", indicador$adicional$tabla)
    if (!is.null(desglose)) output$distribucion <- racafeShiny::racafeRenderPlotly(
      .grafica_distribucion(desglose(), .titulos_periodos(periodo()), indicador$agrupar))

    ## Calidades: los dos grupos abren sus calidades exactas ----
    if (!is.null(indicador$calidades)) {
      abiertos <- shiny::reactiveVal(character())
      shiny::observeEvent(apertura(), abiertos(character()))
      calidades <- shiny::reactive(.por_calidad(indicador$calidades, periodo(), sucursal))
      arbol <- shiny::reactive({
        x <- shiny::req(calidades())
        fila <- function(tipo, id, nombre, datos) {
          data.frame(Tipo = tipo, Id = id, Calidad = nombre, Kilos = sum(datos$Kilos),
                     Participacion = sum(datos$Participacion), Anterior = sum(datos$Anterior))
        }
        bloques <- lapply(unique(x$Grupo), function(grupo) {
          datos <- x[x$Grupo == grupo, ]
          abierto <- grupo %in% abiertos()
          titulo <- fila("Grupo", grupo, paste(if (abierto) "\u25be" else "\u25b8", grupo), datos)
          if (!abierto) return(titulo)
          rbind(titulo, do.call(rbind, lapply(seq_len(nrow(datos)), function(i) {
            fila("Calidad", datos$Calidad[i], paste0("\u2003\u2003", datos$Calidad[i]), datos[i, ])
          })))
        })
        do.call(rbind, c(bloques, list(fila("Total", "", "TOTAL", x))))
      })
      estilo <- function(valor, indice, nombre) {
        list(fontWeight = if (arbol()$Tipo[indice] != "Calidad") "bold", color = if (nombre == "Anterior") "#6C757D")
      }
      especificaciones <- list(Calidad = .especificar("Calidad", align = "left", style = estilo),
        Kilos = .especificar("Kilos", "kilos", align = "right", style = estilo),
        Participacion = .especificar("Participación", "porcentaje", align = "right", style = estilo),
        Anterior = .especificar("Año anterior", "kilos", align = "right", style = estilo),
        Variacion = .especificar("Variación", align = "right", style = estilo))
      tabla <- racafeModulos::TablaVancouver("calidades", data = shiny::reactive({
        x <- arbol()
        x$Variacion <- .texto_cambio(.cambio(x$Kilos, x$Anterior, "coma"), "coma")
        x
      }), columnas = names(especificaciones), col_specs = especificaciones, modo_seleccion = "fila", sortable = FALSE,
        searchable = FALSE, descargable = FALSE, page_size = .sin_paginas,
        footer = "Seleccione un grupo para ver sus calidades exactas, también en la gráfica.")
      shiny::observeEvent(tabla$seleccion(), {
        fila <- tabla$seleccion()$fila
        tabla$limpiar()
        if (fila$Tipo == "Grupo") abiertos(.alternar(abiertos(), fila$Id))
      })
      output$grafica_calidades <- racafeShiny::racafeRenderPlotly({
        x <- arbol()
        # Un grupo abierto se reemplaza por sus calidades
        x <- x[(x$Tipo == "Grupo" & !x$Id %in% abiertos()) | x$Tipo == "Calidad", ]
        x <- x[x$Kilos != 0 & is.finite(x$Participacion), ]
        shiny::validate(shiny::need(nrow(x), "No hay kilos en el periodo."))
        x <- x[order(-x$Kilos), ]
        texto <- paste0(.porcentaje(x$Participacion), " (", .formatear(x$Kilos, "coma"), " kg)")
        .barras(x$Id, x$Participacion, .porcentaje(x$Participacion), paste0(x$Id, "<br>", texto),
          "#25658A", "Participación en los kilos")
      })
    }

    ## Cajas ----
    .cajas_server(names(.cajas_indicador(indicador)), shiny::reactive({
      x <- meses()
      if (!any(is.finite(c(x$Valor, x$Anterior)))) return(NULL)
      acumulado <- utils::tail(x, 1)
      del_anho <- x[x$Mes != "ACUMULADO" & is.finite(x$Valor), ]
      extremo <- function(cual) {
        if (nrow(del_anho)) .formatear(del_anho$Valor[cual(del_anho$Valor)], formato) else "\u2014"
      }
      c(list(valor = .formatear(actual()[["Valor"]], formato), mayor = extremo(which.max), menor = extremo(which.min),
             promedio = .formatear(acumulado$Valor / (nrow(x) - 1), formato)),
        if (!is.null(x$Cumplimiento)) list(comparado = .porcentaje(.dividir(actual()[["Valor"]],
                                                                            indicador$comparar$valor(periodo())))),
        list(principal = principal()$valor))
    }), shiny::reactive({
      x <- meses()
      del_anho <- x[x$Mes != "ACUMULADO" & is.finite(x$Valor), ]
      extremo <- function(cual) if (nrow(del_anho)) del_anho$Mes[cual(del_anho$Valor)] else ""
      cambio <- .texto_cambio(.cambio(actual()[["Valor"]], actual()[["Anterior"]], formato), formato)
      list(valor = paste0(periodo()$anho_ant, ": ", .formatear(actual()[["Anterior"]], formato), " (", cambio, ")"),
           mayor = extremo(which.max), menor = extremo(which.min),
           promedio = paste("Acumulado:", .formatear(utils::tail(x$Valor, 1), formato)),
           comparado = if (!is.null(x$Cumplimiento)) paste0(indicador$comparar$nombre, ": ", .formatear(
             indicador$comparar$valor(periodo()), formato)),
           principal = principal()$nota)
    }))
    principal <- shiny::reactive({
      if (!is.null(indicador$calidades)) {
        x <- calidades()
        seco <- x$Grupo == "PERGAMINO SECO"
        return(list(valor = .porcentaje(sum(x$Participacion[seco])),
                    nota = paste("Kilos:", .formatear(sum(x$Kilos[seco]), "coma"))))
      }
      if (is.null(desglose)) return(NULL)
      x <- desglose()
      total <- x[[columna()]][x$Concepto == "TOTAL"]
      x <- x[x$Concepto != "TOTAL", ]
      i <- which.max(x[[columna()]])
      if (!length(i) || !x[[columna()]][i] > 0) return(list(valor = "\u2014", nota = "Sin registros en el periodo"))
      list(valor = .porcentaje(.dividir(x[[columna()]][i], total)), nota = x$Concepto[i])
    })

    ## Descarga: valores en pesos ----
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo(indicador$archivo, sucursal),
      content = function(file) {
        # El % en el título deja la columna como porcentaje
        medida <- if (formato == "porcentaje") "%" else indicador$unidad_excel
        x <- meses()
        titulos <- titulos_meses()
        con_medida <- names(titulos) %in% c("Valor", "Anterior", "Comparado")
        titulos[con_medida] <- sprintf("%s (%s)", titulos[con_medida], medida)
        titulos[c("Variacion", "Cumplimiento")] <- c("Variación (%)", "Cumplimiento (%)")
        periodos <- function(datos, medida = NULL) {
          columnas <- .titulos_periodos(periodo())
          datos$Concepto <- sub("MILES DE ", "", datos$Concepto, fixed = TRUE)
          stats::setNames(datos[c("Concepto", names(columnas))],
                          c("Concepto", paste0(columnas, if (!is.null(medida)) sprintf(" (%s)", medida))))
        }
        hojas <- list(
          Calidades = if (!is.null(indicador$calidades) && !is.null(calidades())) stats::setNames(
            calidades()[c("Grupo", "Calidad", "Kilos", "Participacion", "Anterior")],
            c("Grupo", "Calidad", "Kilos", "Participación (%)", "Kilos del año anterior")),
          Composicion = if (!is.null(desglose)) periodos(desglose(), medida),
          Adicional = if (!is.null(adicional)) periodos(adicional()),
          Meses = stats::setNames(x, titulos[names(x)]),
          Nota = .nota_excel(periodo(), sucursal, indicador$metodologia))
        .guardar_excel(Filter(Negate(is.null), hojas), file, decimales = "Adicional")
      })
  })
}
