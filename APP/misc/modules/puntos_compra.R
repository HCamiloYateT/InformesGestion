# Utilidad de un punto de compra ----
.metodologia_punto <- c(
  "Sacos = kilos recibidos en el punto \u00f7 70, según la parte de la producción de la trilladora con costo estándar.",
  paste("Ingresos = sacos de cada mes \u00d7 costo estándar por saco. El punto no factura: sus sacos se reparten entre",
        "productos con la misma mezcla que produjo la trilladora ese mes."),
  "Costos = movimientos contables del centro de costo del punto.",
  "Utilidad = ingresos \u2212 costos. Utilidad por saco = utilidad \u00f7 sacos.")

# Datos ----
## Puntos de una trilladora. Uno sin entradas de café no tiene utilidad que medir
.puntos_trilladora <- function(sucursal) {
  de_sucursal <- function(x) unique(x$PuntoCompra[x$Sucursal == sucursal])
  sort(intersect(union(de_sucursal(ingresos_puntos), de_sucursal(costos_puntos)), ingresos_puntos$PuntoCompra))
}

.del_punto <- function(datos, sucursal, punto, periodo) {
  as.data.frame(.en_periodo(datos[datos$Sucursal == sucursal & datos$PuntoCompra == punto, ],
                            periodo$desde, periodo$hasta))
}

.resultado_punto <- function(sucursal, punto, periodo) {
  entradas <- .del_punto(ingresos_puntos, sucursal, punto, periodo)
  kilos <- sum(entradas$Kilos)
  sacos <- sum(entradas$Sacos)
  ingresos <- sum(entradas$Ingresos)
  costos <- sum(.del_punto(costos_puntos, sucursal, punto, periodo)$Valor)
  utilidad <- ingresos - costos
  ingreso_saco <- .dividir(ingresos, sacos)
  c(Kilos = kilos, Equivalentes = kilos / 70, Sacos = sacos, IngresoSaco = ingreso_saco, Ingresos = ingresos,
    Costos = costos, CostoSaco = .dividir(costos, sacos), Utilidad = utilidad, UtilidadSaco = .dividir(utilidad, sacos),
    Equilibrio = .dividir(costos, ingreso_saco))
}

## El cálculo paso a paso
.pasos_punto <- data.frame(
  Clave = c("Kilos", "Equivalentes", "Sacos", "IngresoSaco", "Ingresos", "Costos", "Utilidad", "CostoSaco",
            "UtilidadSaco", "Equilibrio"),
  Concepto = c("1. KILOS RECIBIDOS", "2. SACOS EQUIVALENTES", "3. SACOS VALORADOS", "4. INGRESO POR SACO ($COP)",
               "5. INGRESOS (MILES DE $COP)", "6. COSTOS (MILES DE $COP)", "7. UTILIDAD (MILES DE $COP)",
               "COSTO POR SACO ($COP)", "UTILIDAD POR SACO ($COP)", "SACOS PARA CUBRIR LOS COSTOS"),
  Calculo = c("Entradas de café del punto", "Paso 1 \u00f7 70",
              "Paso 2 \u00d7 parte de la producción con costo estándar",
              "Costo estándar promedio de la mezcla", "Paso 3 \u00d7 paso 4", "Movimientos contables del punto",
              "Paso 5 \u2212 paso 6", "Paso 6 \u00f7 paso 3", "Paso 7 \u00f7 paso 3", "Paso 6 \u00f7 paso 4"),
  Formato = c("coma", "coma", "coma", "dinero", "miles", "miles", "miles", "dinero", "dinero", "coma"))

## Sacos e ingresos de cada producto: la mezcla de cada mes aplicada a los sacos del punto
.productos_punto <- function(sucursal, punto, periodo) {
  entradas <- .del_punto(ingresos_puntos, sucursal, punto, periodo)[c("Fecha", "Kilos")]
  x <- merge(entradas, as.data.frame(mezcla_puntos[mezcla_puntos$Sucursal == sucursal, ]), by = "Fecha")
  x$Sacos <- x$Kilos / 70 * x$Parte
  x$Ingresos <- x$Sacos * x$CostoEstandar
  x <- x[x$Sacos != 0, ]
  if (!nrow(x)) return(NULL)
  x <- stats::aggregate(x[c("Sacos", "Ingresos")], x["Item"], sum, na.rm = TRUE)
  x <- x[order(-x$Ingresos), ]
  x <- rbind(x, data.frame(Item = "TOTAL", Sacos = sum(x$Sacos), Ingresos = sum(x$Ingresos)))
  data.frame(Producto = x$Item, Participacion = .dividir(x$Sacos, utils::tail(x$Sacos, 1)), Sacos = x$Sacos,
             CostoEstandar = .dividir(x$Ingresos, x$Sacos), Ingresos = x$Ingresos)
}

.costos_punto <- function(sucursal, punto, periodo) {
  leer <- function(p, nombre) {
    x <- .del_punto(costos_puntos, sucursal, punto, p)
    data.frame(Rubro = .sin_clasificar(x$Grupo), Subgrupo = .sin_clasificar(x$Subgrupo),
               Valor = if (nombre == "Valor") x$Valor else 0 * x$Valor,
               Anterior = if (nombre == "Valor") 0 * x$Valor else x$Valor)
  }
  x <- rbind(leer(periodo, "Valor"), leer(.definir_periodo(periodo$hasta_ant, periodo$acumulado), "Anterior"))
  if (!nrow(x)) return(NULL)
  x <- stats::aggregate(x[c("Valor", "Anterior")], x[c("Rubro", "Subgrupo")], sum)
  x <- x[x$Valor != 0 | x$Anterior != 0, ]
  if (!nrow(x)) return(NULL)
  x <- x[order(-stats::ave(x$Valor, x$Rubro, FUN = sum), x$Rubro, -x$Valor), ]
  rbind(x, data.frame(Rubro = "TOTAL", Subgrupo = "", Valor = sum(x$Valor), Anterior = sum(x$Anterior)))
}

.meses_punto <- function(sucursal, punto, periodo) {
  meses <- seq(racafeCore::PrimerDia(periodo$mes, uni = "year"), periodo$mes, by = "month")
  periodos <- c(lapply(meses, .definir_periodo, FALSE), list(.definir_periodo(periodo$mes, TRUE)))
  x <- do.call(rbind, lapply(periodos, function(p) .resultado_punto(sucursal, punto, p)))
  data.frame(Mes = c(.mes_corto(meses), "ACUMULADO"), x[, c("Sacos", "Ingresos", "Costos", "Utilidad")],
             PorSaco = x[, "UtilidadSaco"])
}

# UI ----
.cajas_punto <- list(ingreso = c("Ingreso por saco ($COP)", "coins"), costo = c("Costo por saco ($COP)", "receipt"),
                     utilidad = c("Utilidad por saco ($COP)", "chart-line"),
                     equilibrio = c("Sacos para cubrir los costos", "scale-balanced"))

## `pestana` es la que corresponde a la caja que abrió el detalle
.punto_ui <- function(id, pestana) {
  ns <- shiny::NS(id)
  tabla <- function(nombre, ...) shiny::div(class = "mt-3", style = "overflow-x:auto;", .tabla_ui(ns(nombre), ...))
  .detalle_ui(ns, .cajas_punto, NULL,
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash", selected = pestana,
      shiny::tabPanel("Cómo se calcula", value = "calculo", tabla("calculo"), .nota(.metodologia_punto)),
      shiny::tabPanel("Ingresos por producto", value = "ingresos", tabla("productos", footer = paste(
        "Los sacos se reparten con la mezcla de producción de la trilladora en cada mes, no con la del punto."))),
      shiny::tabPanel("Costos por rubro", value = "costos", tabla("costos")),
      shiny::tabPanel("Mes a mes", value = "meses", plotly::plotlyOutput(ns("grafica"), height = "320px"),
                      tabla("meses"))))
}

# Server ----
.punto_server <- function(id, sucursal, punto, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    anterior <- shiny::reactive(.definir_periodo(periodo()$hasta_ant, periodo()$acumulado))
    valores <- shiny::reactive(.resultado_punto(sucursal, punto, periodo()))
    previos <- shiny::reactive(.resultado_punto(sucursal, punto, anterior()))
    productos <- shiny::reactive(.productos_punto(sucursal, punto, periodo()))
    costos <- shiny::reactive(.costos_punto(sucursal, punto, periodo()))
    meses <- shiny::reactive(.meses_punto(sucursal, punto, periodo()))
    anhos <- shiny::reactive(c(Valor = format(periodo()$mes, "%Y"), Anterior = periodo()$anho_ant,
                               Variacion = "Variación"))

    .cajas_server(names(.cajas_punto), shiny::reactive({
      x <- valores()
      if (all(x[c("Kilos", "Costos")] == 0) && all(previos()[c("Kilos", "Costos")] == 0)) return(NULL)
      list(ingreso = .formatear(x[["IngresoSaco"]], "dinero"), costo = .formatear(x[["CostoSaco"]], "dinero"),
           utilidad = .resaltar(.formatear(x[["UtilidadSaco"]], "dinero"), .color_signo(x[["UtilidadSaco"]])),
           equilibrio = .formatear(x[["Equilibrio"]], "coma"))
    }), shiny::reactive({
      nota <- function(clave) paste0(periodo()$anho_ant, ": ", .formatear(previos()[[clave]], "dinero"))
      list(ingreso = nota("IngresoSaco"), costo = nota("CostoSaco"), utilidad = nota("UtilidadSaco"),
           equilibrio = paste("Sacos del periodo:", .formatear(valores()[["Sacos"]], "coma")))
    }))

    .tabla_textos("calculo", shiny::reactive({
      x <- .pasos_punto
      a <- unname(valores()[x$Clave])
      b <- unname(previos()[x$Clave])
      dar <- function(valor) mapply(.formatear, valor, x$Formato, USE.NAMES = FALSE)
      data.frame(Concepto = x$Concepto, Calculo = x$Calculo, Valor = dar(a), Anterior = dar(b),
                 Variacion = .texto_cambio(.cambio(a, b, "coma"), "coma"))
    }), shiny::reactive(c(Concepto = "Paso", Calculo = "Cómo se calcula", anhos())))

    .tabla_textos("productos", shiny::reactive({
      x <- shiny::req(productos())
      formatos <- c(Participacion = "porcentaje", Sacos = "coma", CostoEstandar = "dinero", Ingresos = "miles")
      x[names(formatos)] <- Map(.formatear, x[names(formatos)], formatos)
      x
    }), shiny::reactive(c(Producto = "Producto", Participacion = "Participación", Sacos = "Sacos",
                          CostoEstandar = "Costo estándar por saco ($COP)", Ingresos = "Ingresos (miles de $COP)")))

    .tabla_textos("costos", shiny::reactive({
      x <- shiny::req(costos())
      x$Variacion <- .texto_cambio(.cambio(x$Valor, x$Anterior, "miles"), "miles")
      x$PorSaco <- .formatear(.dividir(x$Valor, valores()[["Sacos"]]), "dinero")
      x[c("Valor", "Anterior")] <- lapply(x[c("Valor", "Anterior")], .formatear, "miles")
      x
    }), shiny::reactive(c(Rubro = "Rubro", Subgrupo = "Subgrupo", anhos(), PorSaco = "Por saco ($COP)")),
      subtitulo = "Miles de $COP")

    .tabla_textos("meses", shiny::reactive({
      x <- meses()
      formatos <- c(Sacos = "coma", Ingresos = "miles", Costos = "miles", Utilidad = "miles", PorSaco = "dinero")
      x[names(formatos)] <- Map(.formatear, x[names(formatos)], formatos)
      x
    }), shiny::reactive(c(Mes = "Mes", Sacos = "Sacos", Ingresos = "Ingresos (miles)", Costos = "Costos (miles)",
                          Utilidad = "Utilidad (miles)", PorSaco = "Utilidad por saco ($COP)")))
    output$grafica <- racafeShiny::racafeRenderPlotly({
      x <- meses()[meses()$Mes != "ACUMULADO", ]
      x$Mes <- factor(x$Mes, x$Mes)
      ayuda <- function(nombre) paste0(x$Mes, "<br>", nombre, ": <b>", .formatear(x[[nombre]], "miles"), "</b>")
      grafica <- plotly::plot_ly(x = x$Mes, height = 320)
      colores <- c(Ingresos = "#25658A", Costos = "#F39C12")
      for (n in names(colores)) grafica <- plotly::add_bars(grafica, y = x[[n]] / 1000, name = n, hoverinfo = "text",
        marker = list(color = colores[[n]]), hovertext = ayuda(n), textposition = "none")
      grafica <- plotly::add_trace(grafica, y = x$Utilidad / 1000, name = "Utilidad", type = "scatter",
        mode = "lines+markers", line = list(color = "#212529"),
        marker = list(color = .color_signo(x$Utilidad), size = 9),
        hoverinfo = "text", hovertext = ayuda("Utilidad"))
      grafica <- plotly::layout(grafica, barmode = "group", margin = list(l = 10, r = 10, t = 10),
        xaxis = list(title = ""), yaxis = list(title = "Miles de $COP", tickformat = ",.0f", zerolinecolor = "#495057"),
        legend = list(orientation = "h", y = -0.15))
      plotly::config(grafica, displayModeBar = FALSE)
    })

    ## Descarga: valores en pesos
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo(paste0("Utilidad", gsub("[^A-Z]", "", .clave(punto))), sucursal),
      content = function(file) {
        pasos <- data.frame(Paso = sub("MILES DE ", "", .pasos_punto$Concepto, fixed = TRUE),
                            Calculo = .pasos_punto$Calculo,
                            Valor = unname(valores()[.pasos_punto$Clave]),
                            Anterior = unname(previos()[.pasos_punto$Clave]))
        hojas <- list(
          Calculo = stats::setNames(pasos, c("Paso", "Cómo se calcula", anhos()[c("Valor", "Anterior")])),
          Productos = if (!is.null(productos())) stats::setNames(productos(), c("Producto",
            "Participación (%)", "Sacos", "Costo estándar por saco ($COP)", "Ingresos ($COP)")),
          Costos = if (!is.null(costos())) stats::setNames(costos(), c("Rubro", "Subgrupo",
            paste(anhos()[c("Valor", "Anterior")], "($COP)"))),
          Meses = stats::setNames(meses(), c("Mes", "Sacos", "Ingresos ($COP)", "Costos ($COP)", "Utilidad ($COP)",
                                             "Utilidad por saco ($COP)")),
          Nota = .nota_excel(periodo(), sucursal, paste("Punto de compra:", punto), .metodologia_punto))
        .guardar_excel(Filter(Negate(is.null), hojas), file)
      })
  })
}
