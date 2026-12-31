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

## Los rubros con sus subgrupos debajo y el total de última fila
.arbol_costos <- function(periodo, sucursal, costos) {
  rubros <- .detalle_costos_fijos(periodo, "TOTAL", sucursal, costos, "Grupo")
  if (is.null(rubros)) return(NULL)
  do.call(rbind, lapply(rubros$Subgrupo, function(rubro) {
    fila <- cbind(Rubro = rubro, Tipo = if (rubro == "TOTAL") "Total" else "Rubro", rubros[rubros$Subgrupo == rubro, ])
    if (rubro == "TOTAL") return(fila)
    x <- .detalle_costos_fijos(periodo, rubro, sucursal, costos)
    rbind(fila, cbind(Rubro = rubro, Tipo = "Subgrupo", x[x$Subgrupo != "TOTAL", ]))
  }))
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

## Con `rubros` se elige el rubro en el detalle: sin elegir van todos con sus subgrupos.
## Con más de un punto de compra se elige también el punto, y la comparación entre puntos va primero
.costos_ui <- function(id, con_ppto, rubros = NULL, puntos = NULL) {
  ns <- shiny::NS(id)
  elegir <- function(campo, todos, opciones) {
    htmltools::tagAppendAttributes(class = "mb-0", racafeForms::racafeInputSelect(campo, NULL,
      choices = c(stats::setNames("", todos), stats::setNames(opciones, opciones)), selected = "",
      uppercase = FALSE, width = "260px", ns = ns))
  }
  lista <- shiny::tagList(if (length(puntos) > 1) elegir("punto", "Todos los puntos de compra", puntos),
                          if (length(rubros)) elegir("rubro", "Todos los rubros", rubros))
  por_punto <- if (!con_ppto) shiny::tabPanel("Por punto de compra", value = "puntos",
    shiny::uiOutput(ns("puntos_tabla"), class = "mt-3"),
    plotly::plotlyOutput(ns("puntos_grafica"), height = "auto"),
    .nota("Compara todos los puntos en el rubro elegido.", "La búsqueda no lo cambia."))
  .detalle_ui(ns, if (con_ppto) .cajas_costos else .cajas_puntos, metodologia = .metodologia_costos(con_ppto),
    shiny::tagList(lista, .buscador(ns, if (length(rubros)) "Buscar" else "Buscar subgrupo"),
                   .botones(ns("ejecucion"), c("Todos", "Con ejecución"))),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      if (length(puntos) > 1) por_punto,
      shiny::tabPanel(if (length(rubros)) "Detalle" else "Detalle por subgrupo", value = "detalle",
        # Con un rubro elegido no hay nada que abrir
        if (length(rubros)) shiny::conditionalPanel("!input.rubro", .boton_plegar(ns), ns = ns),
        shiny::div(class = "mt-3", style = "overflow-x:auto;", .tabla_ui(ns("tabla")))),
      shiny::tabPanel("Composición", value = "composicion",
        plotly::plotlyOutput(ns("composicion"), height = "auto"), shiny::uiOutput(ns("composicion_nota"))),
      if (con_ppto) shiny::tabPanel("Cumplimiento", value = "cumplimiento",
        plotly::plotlyOutput(ns("cumplimiento"), height = "auto"), shiny::uiOutput(ns("cumplimiento_nota")))
      else if (length(puntos) <= 1) por_punto,
      shiny::tabPanel("Mes a mes", value = "meses", .meses_ui(ns("meses")))))
}
.costos_fijos_ui <- function(id) .costos_ui(id, TRUE)
.puntos_compra_ui <- function(id) .costos_ui(id, FALSE)

# Server ----
.costos_fijos_server <- function(id, universo, periodo) .costos_server(id, universo, periodo, costos_fijos)
.puntos_compra_server <- function(id, universo, periodo) .costos_server(id, universo, periodo, costos_puntos)

.costos_server <- function(id, universo, periodo, costos, por_rubro = FALSE) {
  con_ppto <- "Presupuesto" %in% names(costos)
  todos_los_puntos <- costos
  shiny::moduleServer(id, function(input, output, session) {
    ## Al elegir un punto de compra, todo el detalle es de ese punto, salvo la comparación entre ellos
    punto <- shiny::reactive(if (con_ppto) "" else .texto(input$punto))
    costos <- shiny::reactive({
      if (nzchar(punto())) todos_los_puntos[todos_los_puntos$PuntoCompra == punto(), ] else todos_los_puntos
    })
    rubro <- shiny::reactive({
      elegido <- if (por_rubro) .texto(input$rubro) else ""
      if (nzchar(elegido)) elegido else shiny::req(universo())$rubro
    })
    nivel <- shiny::reactive(if (por_rubro && rubro() == "TOTAL") "Grupo" else "Subgrupo")
    detalle <- shiny::reactive({
      .detalle_costos_fijos(periodo(), rubro(), shiny::req(universo())$sucursal, costos(), nivel())
    })
    ## Con todos los rubros, la tabla abre cada uno en sus subgrupos
    arbol <- shiny::reactive({
      if (nivel() == "Grupo") return(.arbol_costos(periodo(), shiny::req(universo())$sucursal, costos()))
      cbind(Rubro = rubro(), Tipo = ifelse(detalle()$Subgrupo == "TOTAL", "Total", "Subgrupo"), detalle())
    })
    abiertos <- shiny::reactiveVal(character())
    .plegar_server(abiertos, function() unique(arbol()$Rubro))
    corte <- shiny::reactive(.corte_costos(shiny::req(detalle()), periodo()$acumulado))
    total <- shiny::reactive(corte()[corte()$Subgrupo == "TOTAL", ])
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)
    ## Una búsqueda abre los rubros, para que se vean los subgrupos encontrados
    shiny::observeEvent(list(universo(), buscar()), {
      abiertos(if (nzchar(.texto(buscar()))) unique(arbol()$Rubro) else character())
    })

    ## Los filtros eligen las filas de la tabla, las gráficas y la descarga; no cambian el total ni las cajas
    filtradas <- shiny::reactive({
      datos <- corte()
      datos$Subgrupo != "TOTAL" & .contiene(buscar(), datos$Subgrupo) &
        (.texto(input$ejecucion) != "Con ejecución" | datos$Valor != 0)
    })
    ## Un rubro se ve si coincide él o alguno de sus subgrupos
    visibles <- shiny::reactive({
      x <- arbol()
      valor <- if (periodo()$acumulado) x$Acum else x$Mes
      ver <- .contiene(buscar(), x$Subgrupo, x$Rubro) & (.texto(input$ejecucion) != "Con ejecución" | valor != 0)
      x[x$Tipo == "Total" | ver | (x$Tipo == "Rubro" & x$Rubro %in% x$Rubro[ver & x$Tipo == "Subgrupo"]), ]
    })
    en_tabla <- shiny::reactive({
      x <- visibles()
      x[x$Tipo != "Subgrupo" | nivel() == "Subgrupo" | x$Rubro %in% abiertos(), ]
    })
    subgrupos <- shiny::reactive(corte()[filtradas(), ])

    ## Costo por punto de compra del rubro, en el periodo
    puntos <- shiny::reactive({
      elegido <- shiny::req(universo())
      x <- .en_periodo(.del_rubro(costos(), rubro(), elegido$sucursal), periodo()$desde, periodo()$hasta)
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
        subgrupo <- corte()[corte()$Subgrupo != "TOTAL" & corte()$Valor != 0, ]
        return(list(ejecutado = .nota_anterior(x$Valor, x$Anterior, periodo(), "miles", -1),
          proyectado = paste("Ejecutado del año:", .formatear(anual$Acum, "miles")),
          puntos = mayor(por_punto(puntos())$PuntoCompra, por_punto(puntos())$Valor),
           subgrupos = sub("Mayor: ", "", mayor(subgrupo$Subgrupo, subgrupo$Valor))))
      }
      list(ejecutado = .nota_anterior(x$Valor, x$Anterior, periodo(), "miles", -1),
           presupuesto = paste("Anual:", .formatear(anual$PptoAnual, "miles")),
           saldo = if (x$Presupuesto >= x$Valor) "Sin ejecutar" else "Exceso sobre el presupuesto",
           ejecucion = paste("Proyectado al cierre del año:", .porcentaje(anual$CumpProy)))
    }))

    ## Detalle
    estilo <- function(valor, indice, columna) {
      negrilla <- if (en_tabla()$Tipo[indice] != "Subgrupo") "bold"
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
    tabla <- racafeModulos::TablaVancouver("tabla", data = shiny::reactive({
      x <- en_tabla()
      if (nivel() == "Grupo") x$Subgrupo <- ifelse(x$Tipo == "Subgrupo", paste0("\u2003\u2003", x$Subgrupo), ifelse(
        x$Tipo == "Rubro", paste(ifelse(x$Rubro %in% abiertos(), "\u25be", "\u25b8"), x$Rubro), x$Subgrupo))
      x
    }), columnas = columnas, col_specs = especificaciones, modo_seleccion = if (por_rubro) "fila" else "ninguno",
      etiquetas_fn = function(x) {
        titulos <- .titulos_costos(periodo(), con_ppto)
        titulos[["Subgrupo"]] <- if (nivel() == "Grupo") "Rubro y subgrupo" else "Subgrupo"
        as.list(titulos[x])
      }, id_col = "Subgrupo", sortable = !por_rubro, searchable = FALSE, descargable = FALSE, page_size = 500,
      tabla_fn = function(...) .tabla_base(..., min_width = "1000px"),
      footer = shiny::reactive(c(
        sprintf("Se muestran %s de %s subgrupos; el total los incluye todos.",
                sum(visibles()$Tipo == "Subgrupo"), sum(arbol()$Tipo == "Subgrupo")),
        if (nivel() == "Grupo") "Seleccione un rubro para mostrar u ocultar sus subgrupos.")))
    shiny::observeEvent(tabla$seleccion(), {
      fila <- tabla$seleccion()$fila
      tabla$limpiar()
      if (fila$Tipo == "Rubro") abiertos(.alternar(abiertos(), fila$Rubro))
    })

    ## Mes a mes de lo elegido, contra el presupuesto si tiene
    por_mes <- shiny::reactive({
      sumar <- function(p, columna) {
        sum(.en_periodo(.del_rubro(costos(), rubro(), shiny::req(universo())$sucursal), p$desde, p$hasta)[[columna]])
      }
      list(valor = function(p) sumar(p, "Valor"), formato = "miles", unidad = "Miles de $COP", bueno = -1,
           comparar = if (con_ppto) list(nombre = "Presupuesto", cumplimiento = TRUE,
                                         valor = function(p) sumar(p, "Presupuesto")))
    })
    .meses_server("meses", por_mes, periodo)

    ## Composición: participación de cada subgrupo en el total; con total cero, sus valores
    participacion <- function(nombres, valores, suma = total()$Valor) {
      shiny::validate(shiny::need(any(valores != 0), "No hay ejecución en el periodo."))
      orden <- order(-valores)
      orden <- orden[valores[orden] != 0]
      nombres <- nombres[orden]
      valores <- valores[orden]
      parte <- .dividir(valores, suma)
      con_parte <- all(is.finite(parte))
      texto <- paste0(.formatear(valores, "miles0"), if (con_parte) paste0(" (", .porcentaje(parte), ")"))
      .barras(nombres, if (con_parte) parte else valores / 1000, texto,
              paste0(nombres, "<br>", periodo()$titulo, "<br>", texto), ifelse(valores < 0, "#C0392B", "#495057"),
              if (con_parte) "Participación en el costo ejecutado" else "Miles de $COP", con_parte)
    }
    output$composicion <- racafeShiny::racafeRenderPlotly(participacion(subgrupos()$Subgrupo, subgrupos()$Valor))
    output$puntos_grafica <- racafeShiny::racafeRenderPlotly({
      x <- .corte_costos(shiny::req(entre_puntos()), periodo()$acumulado)
      participacion(x$Subgrupo[x$Subgrupo != "TOTAL"], x$Valor[x$Subgrupo != "TOTAL"], sum(utils::tail(x$Valor, 1)))
    })
    ## Los puntos y su total, siempre completos
    entre_puntos <- shiny::reactive(if (!con_ppto) .detalle_costos_fijos(periodo(), rubro(),
      shiny::req(universo())$sucursal, todos_los_puntos, "PuntoCompra"))
    if (!con_ppto) output$puntos_tabla <- racafeShiny::racafeRenderUI({
      x <- shiny::req(entre_puntos())
      names(x)[1] <- "Concepto"
      .tabla_periodos(x, periodo(), -1, "miles", rotulo = "Punto de compra")
    })
    output$composicion_nota <- racafeShiny::racafeRenderUI({
      notas <- c("Participación sobre el total del rubro.", "No se grafica lo que no tiene ejecución.",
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
      .nota("La línea punteada marca el 100% del presupuesto.", "En rojo, lo que pasa del 101%.",
            if (nrow(x)) paste("Costo sin presupuesto:", paste0(x$Subgrupo, " (", .formatear(x$Valor, "miles"), ")",
                                                                collapse = "; ")))
    })

    ## Descarga: valores en pesos
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo(if (con_ppto) "CostosFijos" else "PuntosCompra", universo()$sucursal),
      content = function(file) {
        titulos <- .titulos_costos(periodo(), con_ppto)
        es_cumplimiento <- startsWith(names(titulos), "Cump")
        titulos[-1] <- paste(titulos, ifelse(es_cumplimiento, "(%)", "($COP)"))[-1]
        x <- visibles()
        x$Subgrupo[x$Tipo == "Rubro"] <- "TOTAL DEL RUBRO"
        titulos[["Subgrupo"]] <- "Subgrupo"
        hojas <- list(Subgrupos = stats::setNames(x[c("Rubro", names(titulos))], c("Rubro", titulos)))
        if (!con_ppto) {
          x <- puntos()[puntos()$Subgrupo %in% subgrupos()$Subgrupo, ]
          columnas <- c(Sucursal = "Sucursal", PuntoCompra = "Punto de compra",
                        Subgrupo = if (nivel() == "Grupo") "Rubro" else "Subgrupo",
                        Valor = "Valor ($COP)")
          if (nrow(x)) x <- stats::aggregate(x["Valor"], x[names(columnas)[1:3]], sum)
          hojas$Puntos <- stats::setNames(x[names(columnas)], columnas)
        }
        hojas$Meses <- .hoja_meses(por_mes(), periodo())
        .guardar_excel(c(hojas, list(Nota = .nota_excel(periodo(), universo()$sucursal, paste("Rubro:", rubro()),
            if (nzchar(punto())) paste("Punto de compra:", punto()),
            paste("Filtro:", input$ejecucion), paste("Búsqueda:", .texto(buscar())),
            "El total incluye todos los subgrupos.",
            .metodologia_costos(con_ppto)))), file)
      })
  })
}
