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

## Con TOTAL suma los puntos de la trilladora
.del_punto <- function(datos, sucursal, punto, periodo) {
  puntos <- if (punto == "TOTAL") .puntos_trilladora(sucursal) else punto
  as.data.frame(.en_periodo(datos[datos$Sucursal == sucursal & datos$PuntoCompra %in% puntos, ],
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

## Con `acumulado` cada mes trae lo que va del año; si no, la última fila es el acumulado
.meses_punto <- function(sucursal, punto, periodo, acumulado = FALSE) {
  meses <- seq(racafeCore::PrimerDia(periodo$mes, uni = "year"), periodo$mes, by = "month")
  periodos <- lapply(meses, .definir_periodo, acumulado)
  if (!acumulado) periodos <- c(periodos, list(.definir_periodo(periodo$mes, TRUE)))
  x <- do.call(rbind, lapply(periodos, function(p) .resultado_punto(sucursal, punto, p)))
  data.frame(Mes = c(.mes_corto(meses), if (!acumulado) "ACUMULADO"),
             x[, c("Sacos", "Ingresos", "Costos", "Utilidad"), drop = FALSE],
             PorSaco = x[, "UtilidadSaco"])
}

## Tabla de la vista: indicadores de cada punto en los cuatro periodos. `sentido` califica la variación y
## `pestana` es la que abre el detalle
.campos_punto <- data.frame(campo = c("Sacos", "Ingresos", "Costos", "Utilidad", "UtilidadSaco"),
  indicador = c("Sacos", "Ingresos", "Costos", "Utilidad", "Utilidad por saco"),
  formato = c("coma", "miles", "miles", "miles", "dinero"), sentido = c(0, 1, -1, 1, 1),
  pestana = c("calculo", "ingresos", "costos", "calculo", "calculo"))
.tabla_puntos <- function(sucursal, puntos, periodos, campos = .campos_punto) {
  columnas <- c("mes", "acum", "mes_ant", "acum_ant")
  do.call(rbind, lapply(puntos, function(punto) {
    # Un periodo sin entradas ni costos no es un cero: va con guion y no se puede seleccionar
    valores <- lapply(periodos, function(p) {
      hay <- nrow(.del_punto(ingresos_puntos, sucursal, punto, p)) + nrow(.del_punto(costos_puntos, sucursal, punto, p))
      if (hay) unname(.resultado_punto(sucursal, punto, p)[campos$campo]) else rep(NA_real_, nrow(campos))
    })
    color <- lapply(valores, function(x) {
      ifelse(startsWith(campos$campo, "Utilidad") & is.finite(x) & x != 0, .color_signo(x), NA_character_)
    })
    data.frame(id = paste(punto, campos$campo), grupo = punto, campos, stats::setNames(valores, columnas),
               stats::setNames(color, paste0("color_", columnas)),
               stats::setNames(lapply(valores, is.finite), paste0("seleccionable_", columnas)))
  }))
}

## Puntos con costos pero sin entradas: no se les mide utilidad y sin ellos el total no cuadra con la caja
.puntos_sin_entradas <- function(sucursal, periodos) {
  con_costos <- unlist(lapply(periodos[c("Acum", "AcumAnt")], function(p) {
    .en_periodo(costos_puntos[costos_puntos$Sucursal == sucursal, ], p$desde, p$hasta)$PuntoCompra
  }))
  sort(setdiff(con_costos, .puntos_trilladora(sucursal)))
}

# UI ----
.cajas_punto <- list(ingreso = c("Ingreso por saco ($COP)", "coins"), costo = c("Costo por saco ($COP)", "receipt"),
                     utilidad = c("Utilidad por saco ($COP)", "chart-line"),
                     equilibrio = c("Sacos para cubrir los costos", "scale-balanced"))

## `pestana` es la que corresponde a la caja que abrió el detalle
.punto_ui <- function(id, pestana) {
  ns <- shiny::NS(id)
  tabla <- function(nombre, ...) shiny::div(class = "mt-3", style = "overflow-x:auto;", .tabla_ui(ns(nombre), ...))
  .detalle_ui(ns, .cajas_punto, NULL, metodologia = .metodologia_punto,
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash", selected = pestana,
      shiny::tabPanel("Cómo se calcula", value = "calculo", tabla("calculo")),
      shiny::tabPanel("Ingresos por producto", value = "ingresos", tabla("productos", footer = paste(
        "Los sacos se reparten con la mezcla de producción de la trilladora en cada mes, no con la del punto."))),
      shiny::tabPanel("Costos por rubro", value = "costos", tabla("costos")),
      shiny::tabPanel("Mes a mes", value = "meses",
                      shiny::div(class = "mt-3", racafeForms::racafeInputSwitch("acumulado", "Ver acumulado", ns = ns)),
                      plotly::plotlyOutput(ns("grafica"), height = "320px"),
                      tabla("meses"))))
}

# Server ----
## `elegido` es el punto que abrió el detalle, o TOTAL
.punto_server <- function(id, sucursal, elegido, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    punto <- shiny::reactive(shiny::req(elegido()))
    anterior <- shiny::reactive(.definir_periodo(periodo()$hasta_ant, periodo()$acumulado))
    valores <- shiny::reactive(.resultado_punto(sucursal, punto(), periodo()))
    previos <- shiny::reactive(.resultado_punto(sucursal, punto(), anterior()))
    productos <- shiny::reactive(.productos_punto(sucursal, punto(), periodo()))
    costos <- shiny::reactive(.costos_punto(sucursal, punto(), periodo()))
    meses <- shiny::reactive(.meses_punto(sucursal, punto(), periodo(), isTRUE(input$acumulado)))
    anhos <- shiny::reactive(c(Valor = format(periodo()$mes, "%Y"), Anterior = periodo()$anho_ant,
                               Variacion = "Variación"))

    .cajas_server(names(.cajas_punto), shiny::reactive({
      x <- valores()
      if (all(x[c("Kilos", "Costos")] == 0) && all(previos()[c("Kilos", "Costos")] == 0)) return(NULL)
      list(ingreso = .formatear(x[["IngresoSaco"]], "dinero"), costo = .formatear(x[["CostoSaco"]], "dinero"),
           utilidad = .resaltar(.formatear(x[["UtilidadSaco"]], "dinero"), .color_signo(x[["UtilidadSaco"]])),
           equilibrio = .formatear(x[["Equilibrio"]], "coma"))
    }), shiny::reactive({
      nota <- function(clave, bueno = 1) {
        .con_cambio(paste0(periodo()$anho_ant, ": ", .formatear(previos()[[clave]], "dinero")),
                    .cambio(valores()[[clave]], previos()[[clave]], "dinero"), bueno = bueno)
      }
      list(ingreso = nota("IngresoSaco"), costo = nota("CostoSaco", -1), utilidad = nota("UtilidadSaco"),
           equilibrio = paste("Sacos del periodo:", .formatear(valores()[["Sacos"]], "coma")))
    }))

    suma <- stats::setNames(ifelse(.pasos_punto$Clave %in% c("Costos", "CostoSaco", "Equilibrio"), -1, 1),
                            .pasos_punto$Concepto)
    .tabla_textos("calculo", bueno = suma, shiny::reactive({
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

    .tabla_textos("costos", bueno = -1, shiny::reactive({
      x <- costos()
      # Sin costos se muestra el total en cero, no una tabla vacía
      if (is.null(x)) x <- data.frame(Rubro = "TOTAL", Subgrupo = "", Valor = 0, Anterior = 0)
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
      colores <- c(Ingresos = "#495057", Costos = "#DA291C")
      for (n in names(colores)) grafica <- plotly::add_bars(grafica, y = x[[n]] / 1000, name = n, hoverinfo = "text",
        marker = list(color = colores[[n]]), hovertext = ayuda(n), textposition = "none")
      grafica <- plotly::add_trace(grafica, y = x$Utilidad / 1000, name = "Utilidad", type = "scatter",
        mode = "lines+markers", line = list(color = "#B08968"),
        marker = list(color = .color_signo(x$Utilidad), size = 9),
        hoverinfo = "text", hovertext = ayuda("Utilidad"))
      grafica <- plotly::layout(grafica, barmode = "group", margin = list(l = 10, r = 10, t = 10),
        xaxis = list(title = ""), yaxis = list(title = "Miles de $COP", tickformat = ",.0f", zerolinecolor = "#495057"),
        legend = list(orientation = "h", y = -0.15))
      plotly::config(grafica, displayModeBar = FALSE)
    })

    ## Descarga: valores en pesos
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo(paste0("Utilidad", gsub("[^A-Z]", "", .clave(punto()))), sucursal),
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
          Meses = stats::setNames(.meses_punto(sucursal, punto(), periodo()), c("Mes",
            "Sacos", "Ingresos ($COP)", "Costos ($COP)", "Utilidad ($COP)",
                                             "Utilidad por saco ($COP)")),
          Nota = .nota_excel(periodo(), sucursal, paste("Punto de compra:", punto()), .metodologia_punto))
        .guardar_excel(Filter(Negate(is.null), hojas), file)
      })
  })
}
