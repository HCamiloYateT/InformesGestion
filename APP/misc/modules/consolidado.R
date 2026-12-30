# Orden de la vista ----
.trilladoras <- c("BACHUÉ", "MEDELLÍN", "POPAYÁN", "ARMENIA", "PEREIRA", "BUCARAMANGA", "HUILA")
.productos <- c("EXCELSOS", "SUPREMOS, DUNKIN Y MILLSTONE", "PRODUCTO DE COLOMBIA", "PRACTICES", "4C Y CRECER",
                "CERTIFICADOS", "REGIONALES", "PERFIL DE TAZA", "FINCA", "A LA MEDIDA",
                "CONSUMOS Y PASILLAS SACOS DE 70KG", "TRILLAS PARA TERCEROS")
.rubros_fijos <- c("MANO DE OBRA DIRECTA", "MANTENIMIENTO SUCURSALES", "FUNCIONAMIENTO", "SERVICIOS PÚBLICOS",
                   "SEGUROS SUCURSALES", "COSTOS DE VIAJE SUCURSALES", "COSTOS LEGALES SUCURSALES")
.rubros_puntos <- c(.rubros_fijos, "ENERGÍA", "MOVILIZACIÓN", "OTROS VARIABLES")
.conceptos_pyg <- c(Ingresos = "INGRESOS", CostosFijos = "COSTOS FIJOS", CostosVariables = "COSTOS VARIABLES",
                    UtOperacional = "UTILIDAD OPERACIONAL", OtrosIngresos = "OTROS INGRESOS",
                    OtrosCostos = "OTROS COSTOS", PuntosCompra = "COSTOS DE PUNTOS DE COMPRA",
                    UtAntesCorte = "UTILIDAD ANTES DEL CORTE", Cortes = "RESULTADO DEL CORTE",
                    UtNeta = "UTILIDAD NETA")
.secciones_consolidado <- c(compras = "Compras", entradas = "Entradas", produccion = "Producción",
                            despachos = "Despachos", rechazos = "Rechazos", reclamos = "Reclamaciones",
                            ingresos = "Ingresos (Miles de $COP)", costos_fijos = "Costos Fijos (Miles de $COP)",
                            costos_variables = "Costos Variables (Miles de $COP)",
                            ut_operacional = "Utilidad Operacional (Miles de $COP)",
                            otros_ingresos = "Otros Ingresos (Miles de $COP)",
                            otros_costos = "Otros Costos (Miles de $COP)",
                            puntos_compra = "Costos Punto de Compra (Miles de $COP)",
                            ut_antes_corte = "Utilidad Antes del Corte (Miles de $COP)",
                            cortes = "Resultado del Corte (Miles de $COP)", ut_neta = "Utilidad Neta (Miles de $COP)",
                            talento = "Indicadores de Talento Humano")

# Filas de las tablas ----
## Una columna de los datos sumada por trilladora y en total; con promedio = TRUE usa la media de los meses
.valores <- function(datos, columna = "Valor", promedio = FALSE) {
  sucursal <- factor(datos$Sucursal, .trilladoras)
  valor <- tapply(datos[[columna]], sucursal, sum, na.rm = TRUE, default = 0)
  if (promedio) valor <- valor / pmax(tapply(datos$Fecha, sucursal, function(x) length(unique(x)), default = 0), 1)
  c(valor, TOTAL = sum(valor))
}

## Los datos que traen su propio total no se suman
.directo <- function(datos, columna) stats::setNames(datos[[columna]], datos$Sucursal)

## Datos publicados por mes y por acumulado
.del_periodo <- function(datos, periodo) {
  tipo <- if (periodo$acumulado) "ACUMULADO" else "MES"
  datos[datos$Periodo == tipo & datos$Fecha == periodo$mes, ]
}

.sin_clasificar <- function(x) ifelse(is.na(x), "SIN CLASIFICAR", as.character(x))

## Fila de una tabla: valores con su formato y, si la fila se resalta, el color de cada celda
.fila <- function(concepto, valor, formato = "coma", color = NULL) {
  columnas <- c(.trilladoras, "TOTAL")
  if (!is.null(color)) color <- c(Concepto = "#212529", stats::setNames(rep_len(color, length(columnas)), columnas))
  list(concepto = concepto, valor = valor[columnas], formato = formato, color = color)
}

## Los rubros en su orden, aunque estén en cero, y el total. Un rubro nuevo con valor aparece al final
.filas_detalle <- function(datos, detalle, orden, formato = "coma") {
  rubro <- .sin_clasificar(datos[[detalle]])
  nuevos <- setdiff(sort(unique(rubro[!datos$Valor %in% 0])), orden)
  filas <- lapply(c(orden, nuevos), function(x) .fila(x, .valores(datos[rubro == x, ]), formato))
  c(filas, list(.fila("TOTAL", .valores(datos), formato)))
}

## Sobre despachos: hasta 0,5 % está bien y hasta 2 % es aceptable
.fila_tasa <- function(concepto, datos, despachado) {
  valor <- .valores(datos) / .valores(despachado)
  list(.fila(concepto, valor, "porcentaje", .color_meta(valor, 0.005, menor = TRUE, limite = 0.02)))
}

## Resultado del PyG en verde o rojo
.fila_utilidad <- function(datos, concepto) {
  valor <- .valores(datos, concepto)
  list(.fila("TOTAL", valor, "miles", .color_meta(valor, 0)))
}

## Una función por tabla: recibe `leer`, que filtra el periodo, y el periodo
.tablas_consolidado <- list(
  compras = function(leer, periodo) {
    comprado <- .valores(leer(compras), "Kilos")
    presupuesto <- .valores(leer(ppto_compras), "Presupuesto")
    list(.fila("PRESUPUESTO DE COMPRAS", presupuesto),
         .fila("COMPRAS REALIZADAS", comprado),
         .fila("CUMPLIMIENTO %", comprado / presupuesto, "porcentaje", .color_meta(comprado / presupuesto, 1)))
  },
  entradas = function(leer, periodo) list(.fila("TOTAL", .valores(leer(entradas), "Kilos"))),
  proveedores = function(leer, periodo) {
    pareto <- .del_periodo(paretos[paretos$Tipo == "PROVEEDORES", ], periodo)
    list(.fila("NÚMERO DE PROVEEDORES", .directo(pareto, "Cantidad")),
         .fila("PROVEEDORES PARETO", .directo(pareto, "Pareto")),
         .fila("SCORE PONDERADO", .directo(.del_periodo(score_proveedores, periodo), "Score")))
  },
  procedencia = function(leer, periodo) {
    pareto <- .del_periodo(paretos[paretos$Tipo == "MUNICIPIOS", ], periodo)
    list(.fila("NÚMERO DE MUNICIPIOS", .directo(pareto, "Cantidad")),
         .fila("MUNICIPIOS PARETO", .directo(pareto, "Pareto")))
  },
  produccion = function(leer, periodo) .filas_detalle(leer(produccion), "Item", .productos),
  despachos = function(leer, periodo) .filas_detalle(leer(despachos), "Item", .productos),
  superiores = function(leer, periodo) {
    datos <- leer(despachos_superiores)
    valor <- .valores(datos, "Superiores") / .valores(datos, "Total")
    list(.fila("% PREPARACIONES SUPERIORES / TOTAL EXCELSOS", valor, "porcentaje", .color_meta(valor, meta_superiores)))
  },
  rechazos = function(leer, periodo) .filas_detalle(leer(rechazos), "Item", .productos),
  rechazos_ind = function(leer, periodo) {
    .fila_tasa("% DE RECHAZOS SOBRE DESPACHOS", leer(rechazos), leer(despachos))
  },
  reclamos = function(leer, periodo) .filas_detalle(leer(reclamos), "Item", .productos),
  reclamos_ind = function(leer, periodo) {
    .fila_tasa("% DE RECLAMOS SOBRE DESPACHOS", leer(reclamos), leer(despachos))
  },
  ingresos = function(leer, periodo) .filas_detalle(leer(ingresos), "Item", .productos, "miles"),
  costos_fijos = function(leer, periodo) .filas_detalle(leer(costos_fijos), "Grupo", .rubros_fijos, "miles"),
  costos_fijos_ind = function(leer, periodo) {
    valor <- .valores(leer(costos_fijos)) / .valores(leer(costos_fijos), "Presupuesto")
    list(.fila("% DE CUMPLIMIENTO", valor, "porcentaje", .color_meta(valor, 1, menor = TRUE)))
  },
  costos_variables = function(leer, periodo) {
    datos <- leer(costos_variables)
    variable <- function(item, ...) .valores(datos[datos$Item == item, ], ...)
    meta <- function(item) .directo(metas_sacos[metas_sacos$Item == item, ], "Meta")[c(.trilladoras, "TOTAL")]
    producido <- .valores(leer(produccion))
    kw_saco <- variable("ENERGÍA KW") / producido
    movilizacion_saco <- variable("MOVILIZACIONES") / producido
    list(.fila("ENERGÍA (KW)", variable("ENERGÍA KW")),
         .fila("COSTO DE ENERGÍA (MILES $COP)", variable("ENERGÍA ELÉCTRICA"), "miles0"),
         .fila("KW POR SACO", kw_saco, "numero", .color_meta(kw_saco, meta("KW POR SACO"), menor = TRUE)),
         .fila("NÚMERO DE MOVILIZADORES", variable("MOVILIZADORES", promedio = TRUE)),
         .fila("COSTO DE MOVILIZACIÓN (MILES $COP)", variable("MOVILIZACIONES"), "miles0"),
         .fila("COSTO DE MOVILIZACIÓN POR SACO ($COP)", movilizacion_saco, "dinero",
               .color_meta(movilizacion_saco, meta("COSTO DE MOVILIZACIÓN POR SACO"), menor = TRUE)))
  },
  ut_operacional = function(leer, periodo) .fila_utilidad(leer(utilidad), "UtOperacional"),
  otros_ingresos = function(leer, periodo) list(.fila("TOTAL", .valores(leer(otros_ingresos)), "miles")),
  otros_costos = function(leer, periodo) {
    .filas_detalle(leer(otros_costos), "Item", c("COSTOS DE RECHAZOS", "COSTO DE CISCO", "OTROS COSTOS"), "miles")
  },
  puntos_compra = function(leer, periodo) .filas_detalle(leer(costos_puntos), "Grupo", .rubros_puntos, "miles"),
  ut_antes_corte = function(leer, periodo) .fila_utilidad(leer(utilidad), "UtAntesCorte"),
  cortes = function(leer, periodo) .fila_utilidad(leer(utilidad), "Cortes"),
  ut_neta = function(leer, periodo) .fila_utilidad(leer(utilidad), "UtNeta"),
  talento = function(leer, periodo) {
    datos <- leer(talento_humano)
    items <- c("PLANTA DE PERSONAL TOTAL", "HORAS EXTRAS", "HORAS EXTRAS - CANTIDAD EMPLEADOS",
               "COSTO $ HORAS EXTRAS", "NÚMERO DE ACCIDENTES", "CANTIDAD EN DÍAS DE AUSENCIA - ACCIDENTES")
    lapply(items, function(x) {
      del_item <- datos[datos$Item == x & datos$Sucursal %in% .trilladoras, ]
      es_planta <- x == "PLANTA DE PERSONAL TOTAL"
      valor <- .valores(del_item, promedio = es_planta)
      # El total de la planta es el promedio entre trilladoras
      if (es_planta) valor[["TOTAL"]] <- mean(del_item$Valor)
      .fila(x, valor, if (x == "COSTO $ HORAS EXTRAS") "dinero" else "coma")
    })
  }
)

# Presentación de las tablas ----
## Base corporativa: textos a la izquierda y valores a la derecha
.tabla_base <- function(datos, ...) {
  racafeShiny::racafeTableVancouver(datos, header_color = "#495057", header_width = 1.5, decimals = NULL,
                                    align = c("left", rep("right", ncol(datos) - 1)), ...)
}

## Columnas iguales en todas las tablas. Con solo TOTAL se angosta; en pantallas pequeñas se desplaza
.tabla_trilladoras <- function(datos, ...) {
  if (ncol(datos) == 2) {
    tabla <- gt::tab_options(.tabla_base(datos, width = "560px", ...), table.align = "left")
    return(gt::cols_width(tabla, Concepto ~ gt::pct(70), gt::everything() ~ gt::pct(30)))
  }
  gt::cols_width(.tabla_base(datos, min_width = "1050px", ...), Concepto ~ gt::pct(28), gt::everything() ~ gt::pct(9))
}

## Color y negrilla de las filas resaltadas
.especificaciones <- function(filas) {
  estilo <- function(valor, indice, columna) {
    color <- filas()[[indice]]$color
    if (!is.null(color)) list(color = color[[columna]], fontWeight = "bold")
  }
  columnas <- c("Concepto", .trilladoras, "TOTAL")
  especificacion <- stats::setNames(rep(list(list(style = estilo)), length(columnas)), columnas)
  especificacion$Concepto$name <- " "
  especificacion
}

## Detalle de un rubro de costos fijos: ejecución, año anterior y cumplimiento del presupuesto
.detalle_costos_fijos <- function(periodo, rubro, sucursal) {
  datos <- costos_fijos[(sucursal == "TOTAL" | costos_fijos$Sucursal == sucursal) &
                          (rubro == "TOTAL" | .sin_clasificar(costos_fijos$Grupo) == rubro), ]
  datos$Subgrupo <- .sin_clasificar(datos$Subgrupo)
  anual <- .definir_periodo(periodo$mes, TRUE)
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
  # La proyección repite el mes en los que faltan del año
  faltan <- 12 - as.integer(format(periodo$mes, "%m"))
  cumplimiento <- cbind(valores$Mes / valores$Ppto, valores$Acum / valores$PptoAcum,
                        (valores$Acum + valores$Mes * faltan) / (valores$PptoAcum + valores$Ppto * faltan))
  corta <- function(x) paste(tools::toTitleCase(meses_abrev_es[as.integer(format(x, "%m"))]), format(x, "%Y"))
  tabla <- data.frame(row.names(valores), lapply(valores[1:5], .formatear, "miles"),
                      matrix(.formatear(cumplimiento, "porcentaje"), ncol = 3))
  names(tabla) <- c("Concepto", corta(periodo$mes), paste("Acum.", format(periodo$mes, "%Y")), corta(anual$hasta_ant),
                    paste("Acum.", periodo$anho_ant), "Presupuesto mes", "Cump. mes", "Cump. acum.", "Cump. proyectado")
  excedido <- function(valor, indice, columna) {
    x <- cumplimiento[indice, match(columna, names(tabla)) - 6]
    if (is.finite(x) && x > 1.01) list(color = "#C0392B", fontWeight = "bold")
  }
  especificacion <- lapply(seq_along(tabla), function(i) {
    list(name = if (i == 1) " ", style = if (i > 6) excedido)
  })
  racafeModulos::TablaVancouverDatos(tabla, col_specs = stats::setNames(especificacion, names(tabla)),
                                     tabla_fn = .tabla_base)
}

# UI ----
.consolidado_ui <- function(id) {
  ns <- shiny::NS(id)
  opciones <- function(nombre, choices) {
    botones <- racafeShiny::BotonesRadiales(ns(nombre), choices = choices, color_activo = "#DA291C", size = "sm")
    # Sin el margen inferior del campo quedan alineados con el botón de plegar
    htmltools::tagQuery(botones)$find(".form-group")$addClass("mb-0")$allTags()
  }
  caja <- function(nombre, texto, icono) {
    shiny::column(3, racafeModulos::cajaValor_ui(ns(paste0("caja_", nombre)), icono = icono, texto = texto,
      mostrar_boton = FALSE, compact = TRUE,
      footer = shiny::textOutput(ns(paste0("anterior_", nombre)), inline = TRUE)))
  }
  tabla <- function(nombre, titulo = NULL, ...) {
    shiny::div(class = if (!is.null(titulo)) "mt-3",
      racafeModulos::TablaVancouverUI(ns(nombre), titulo, ..., searchable = FALSE, descargable = FALSE))
  }
  seccion <- function(nombre, ...) {
    titulo <- .secciones_consolidado[[nombre]]
    racafeShiny::racafeCollapsible(ns(nombre), titulo, open = TRUE, header = shiny::h5(class = "mb-0", titulo), ...)
  }
  shiny::tags$main(class = "template-main",
    shiny::tagAppendAttributes(class = "mb-3", racafeForms::racafeActionBar(
      left = shiny::div(shiny::h1(class = "mb-1", "Indicadores de gestión consolidados"),
                        shiny::div(class = "text-muted", shiny::textOutput(ns("periodo_titulo"), inline = TRUE))),
      right = shiny::tagList(
        opciones("periodo", c("Acumulado", "Mensual")),
        opciones("detalle", c("Sucursal", "Total")),
        racafeForms::racafeButton("plegar", "Expandir / Contraer todo", variant = "secondary", ns = ns)))),
    shiny::fluidRow(caja("compras", "Compras (kg)", "scale-balanced"),
                    caja("despachos", "Despachos (sacos)", "truck"),
                    caja("fijos", "Costos fijos (miles de $COP)", "coins"),
                    caja("utilidad", "Utilidad neta (miles de $COP)", "chart-line")),
    seccion("compras", tabla("compras")),
    seccion("entradas", tabla("entradas"),
      shiny::div(class = "mt-3", shiny::uiOutput(ns("proveedores-tabla"))),
      shiny::div(class = "mt-3", shiny::uiOutput(ns("procedencia-tabla")))),
    seccion("produccion", tabla("produccion")),
    seccion("despachos", tabla("despachos"),
      tabla("superiores", "Preparaciones Superiores",
        footer = "Indicador calculado a partir de las preparaciones y defectos de cada lote despachado")),
    seccion("rechazos", tabla("rechazos"), tabla("rechazos_ind")),
    seccion("reclamos", tabla("reclamos"), tabla("reclamos_ind")),
    seccion("ingresos", tabla("ingresos")),
    seccion("costos_fijos", shiny::uiOutput(ns("costos_fijos-tabla")),
      tabla("costos_fijos_ind", "Ejecución de Presupuesto")),
    seccion("costos_variables", tabla("costos_variables")),
    seccion("ut_operacional", tabla("ut_operacional")),
    seccion("otros_ingresos", tabla("otros_ingresos")),
    seccion("otros_costos", tabla("otros_costos")),
    seccion("puntos_compra", tabla("puntos_compra")),
    seccion("ut_antes_corte", tabla("ut_antes_corte")),
    seccion("cortes", tabla("cortes")),
    seccion("ut_neta", shiny::uiOutput(ns("ut_neta-tabla"))),
    seccion("talento", tabla("talento")))
}

# Server ----
.consolidado_server <- function(id, mes) {
  shiny::moduleServer(id, function(input, output, session) {
    elegida <- shiny::reactiveVal(NULL)
    periodo <- shiny::reactive(.definir_periodo(mes(), shiny::req(input$periodo) == "Acumulado"))
    ## Universo de los detalles de entradas; el conteo distingue cada apertura
    universo_proveedores <- shiny::reactiveVal(NULL)
    universo_procedencia <- shiny::reactiveVal(NULL)
    .proveedores_server("detalle_proveedores", universo_proveedores, periodo)
    .procedencia_server("detalle_procedencia", universo_procedencia, periodo)

    ## Si hay alguna sección abierta las cierra todas; si no, las abre
    shiny::observeEvent(input$plegar, {
      secciones <- names(.secciones_consolidado)
      abrir <- !any(vapply(secciones, function(x) isTRUE(input[[x]]), NA))
      for (seccion in secciones) racafeShiny::racafeUpdateCollapsible(session, seccion, abrir)
    })

    output$periodo_titulo <- shiny::renderText(periodo()$titulo)

    ## Cajas: total del periodo y el del año anterior
    caja <- function(nombre, datos, columna, formato = "coma") {
      total <- function(desde, hasta) .valores(.en_periodo(datos, desde, hasta), columna)[["TOTAL"]]
      racafeModulos::cajaValor_server(paste0("caja_", nombre), formato = formato,
        valor_r = shiny::reactive(total(periodo()$desde, periodo()$hasta)))
      output[[paste0("anterior_", nombre)]] <- shiny::renderText({
        paste0(periodo()$anho_ant, ": ", .formatear(total(periodo()$desde_ant, periodo()$hasta_ant), formato))
      })
    }
    caja("compras", compras, "Kilos")
    caja("despachos", despachos, "Valor")
    caja("fijos", costos_fijos, "Valor", "miles0")
    caja("utilidad", utilidad, "UtNeta", "miles0")

    ## Tablas: las de esta lista abren un detalle al seleccionar un valor
    detalle_entradas <- function(titulo, detalle, universo, contenido) {
      list(titulo = titulo, footer = paste("Seleccione un valor para consultar el", tolower(detalle), "de la columna."),
           modal_titulo_fn = function(sel) {
             paste0(detalle, " \u2013 ", .nombre_universo(sel$col), ". ", periodo()$titulo)
           },
           modal_pre_fn = function(sel) {
             universo(list(sucursal = sel$col, apertura = sum(universo()$apertura, 1)))
           },
           modal_contenido_fn = function(sel) contenido)
    }
    detalles <- list(
      proveedores = detalle_entradas("Indicadores de proveedores", "Detalle de proveedores", universo_proveedores,
                                     .proveedores_ui(session$ns("detalle_proveedores"))),
      procedencia = detalle_entradas("Indicadores de procedencia", "Detalle de procedencia", universo_procedencia,
                                     .procedencia_ui(session$ns("detalle_procedencia"))),
      costos_fijos = list(
        footer = "Seleccione un valor para ver el detalle del rubro.",
        modal_titulo_fn = function(sel) paste0("Costos fijos (miles de $COP): ", sel$id, ", ", sel$col),
        modal_contenido_fn = function(sel) .detalle_costos_fijos(periodo(), sel$id, sel$col)),
      ut_neta = list(
        footer = "Seleccione un valor para ver cómo se forma la utilidad neta.",
        modal_titulo_fn = function(sel) paste0("Utilidad neta: ", sel$col, ", ", periodo()$titulo),
        modal_pre_fn = function(sel) elegida(sel$col),
        modal_contenido_fn = function(sel) plotly::plotlyOutput(session$ns("cascada"), height = "480px")))

    lapply(names(.tablas_consolidado), function(nombre) {
      filas <- shiny::reactive({
        p <- periodo()
        .tablas_consolidado[[nombre]](function(datos) .en_periodo(datos, p$desde, p$hasta), p)
      })
      datos <- shiny::reactive({
        textos <- lapply(filas(), function(x) c(x$concepto, .formatear(x$valor, x$formato)))
        textos <- stats::setNames(as.data.frame(do.call(rbind, textos)), c("Concepto", .trilladoras, "TOTAL"))
        if (shiny::req(input$detalle) == "Total") textos[c("Concepto", "TOTAL")] else textos
      })
      especificaciones <- .especificaciones(filas)
      if (nombre %in% names(detalles)) {
        do.call(racafeModulos::TablaVancouverCeldas, c(detalles[[nombre]],
          list(id = nombre, data = datos, id_col = "Concepto", col_specs = especificaciones,
               datos_fn = function(...) racafeModulos::TablaVancouverDatos(..., tabla_fn = .tabla_trilladoras))))
      } else {
        racafeModulos::TablaVancouver(nombre, data = datos, col_specs = especificaciones,
          tabla_fn = .tabla_trilladoras, sortable = FALSE, searchable = FALSE, descargable = FALSE, page_size = 50)
      }
    })

    output$cascada <- racafeShiny::racafeRenderPlotly({
      shiny::req(elegida())
      datos <- .en_periodo(utilidad, periodo()$desde, periodo()$hasta)
      valor <- vapply(names(.conceptos_pyg), function(x) .valores(datos, x)[[elegida()]], numeric(1)) / 1000
      # Los costos restan en la cascada
      resta <- names(valor) %in% c("CostosFijos", "CostosVariables", "OtrosCostos", "PuntosCompra")
      racafeGraph::racafeWaterfallChart(unname(.conceptos_pyg), unname(ifelse(resta, -valor, valor)),
        ifelse(grepl("^Ut", names(valor)), "total", "relative"), unidad = "Miles de $COP")
    })
  })
}
