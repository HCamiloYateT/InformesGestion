# Vista de Arenales: las mismas cajas y detalles de las trilladoras, con su operación y su PyG ----
# Aquí todo se compara con el mes anterior y no con el año anterior
.kilos_saco_arenales <- 62.5
## Presupuesto de cada utilidad por kilo facturado, en pesos. Es el del año vigente
.ppto_kilo_arenales <- c(UtBruta = 937, UtOperacional = 349, UtAntesImpuesto = 335, UtNeta = 207)

.fuentes_arenales <- list(
  propias = "Café recibido directamente en Arenales, según el resumen diario del sistema.",
  trasladadas = "Café recibido de las trilladoras, según los movimientos del sistema.",
  despachos = "Sacos despachados de cada lote, según los movimientos del sistema.",
  facturacion = "Sacos de las facturas de Arenales, sin las anuladas.",
  rechazos = "Digitados manualmente.",
  pyg = "Movimientos contables de los productos de Arenales.",
  otros_costos = c("Movimientos contables de los productos de Arenales.",
                   "Incluye el ajuste a los gastos financieros, digitado manualmente."),
  impuesto = "Es el 35% de la utilidad antes de impuestos de cada mes con ganancia.",
  kilo = "Por kilo facturado: valor \u00f7 kilos facturados en el mismo periodo, en $COP y no en miles.",
  ppto_kilo = c("Va en verde si alcanza su presupuesto y en rojo si no.",
                "Un año sin presupuesto registrado no se califica."),
  rotacion = c("Rotación: días que cubre el inventario promedio al ritmo del costo de venta del mes.",
               "Inventario promedio: el de los saldos inicial y final del mes, según la contabilidad."),
  posicion = c("Es la posición del último corte digitado y no cambia con el mes de análisis.",
               "Ventas por entregar: las del corte y las de los meses siguientes.",
               "Valor por kilo: promedio ponderado por los sacos."))

# Indicadores ----
## Los conceptos de unos datos y su total, con la forma de las tablas del Consolidado
.filas_arenales <- function(datos, detalle, columna = "Valor", formato = "coma") {
  function(leer, periodo) {
    x <- leer(datos)
    fila <- function(concepto, valor) list(concepto = concepto, valor = c(ARENALES = valor), formato = formato)
    valores <- tapply(x[[columna]], as.character(x[[detalle]]), sum, na.rm = TRUE)
    c(unname(Map(fila, names(valores), as.vector(valores))), list(fila("TOTAL", sum(x[[columna]], na.rm = TRUE))))
  }
}

## La estructura es la de .indicadores_trilladora()
.indicadores_arenales <- function() {
  total <- function(datos, columna) function(p) sum(.leer_en(p)(datos)[[columna]], na.rm = TRUE)
  facturado <- total(facturacion_arenales, "Sacos")
  indicador <- function(titulo, icono, valor, fuente, formato = "coma", unidad = "Sacos", bueno = 1,
                        color = function(p) NULL, notas = NULL, ...) {
    x <- list(titulo = titulo, icono = icono, formato = formato, unidad = unidad, bueno = bueno, sumable = TRUE,
              notas = notas, con_detalle = TRUE, contra_mes = TRUE, valor = valor, color = color, agrupar = identity,
              archivo = gsub(" ", "", stringr::str_to_title(.clave(titulo))),
              metodologia = .fuentes_arenales[[fuente]], ...)
    x$partes <- list(x)
    x
  }
  sacos <- function(titulo, icono, datos, fuente, detalle = "Item", columna = "Valor", ...) {
    indicador(paste(titulo, "(sacos de 62.5 kg)"), icono, total(datos, columna), fuente,
              desglose = .filas_arenales(datos, detalle, columna), ...)
  }
  ## Mes a mes, el PyG también se sigue por kilo facturado
  por_kilo <- function(x, ppto = NULL) {
    x$metodologia <- c(x$metodologia, .fuentes_arenales$kilo, if (!is.null(ppto)) .fuentes_arenales$ppto_kilo)
    x$por_kilo <- list(contra_mes = TRUE, formato = "dinero", unidad = "$COP por kilo", bueno = x$bueno,
      valor = function(p) .dividir(x$valor(p), facturado(p) * .kilos_saco_arenales),
      comparar = if (!is.null(ppto)) list(nombre = "Presupuesto", cumplimiento = TRUE,
                                          valor = function(p) .meta_del_anho(ppto, p)))
    x$partes <- list("Valor" = x, "Por kilo facturado" = x$por_kilo)
    x
  }
  rubros <- function(titulo, icono, categoria, detalle, fuente = "pyg", bueno = 1) {
    datos <- pyg_arenales[pyg_arenales$Categoria == categoria, ]
    por_kilo(indicador(titulo, icono, total(datos, "Valor"), fuente, "miles", "Miles de $COP", bueno,
                       desglose = .filas_arenales(datos, detalle, formato = "miles")))
  }
  resultado <- function(titulo, icono, columna, nota) {
    valor <- total(utilidad_arenales, columna)
    por_kilo(indicador(titulo, icono, valor, "pyg", "miles", "Miles de $COP",
                       color = function(p) .color_signo(valor(p)), notas = function(q) list(nota)), .ppto_kilo_arenales[[columna]])
  }
  de_tipo <- function(tipo) entradas_arenales[entradas_arenales$Tipo == tipo, ]

  list(
    propias = sacos("Entradas propias", "truck-ramp-box", de_tipo("PROPIAS"), "propias"),
    trasladadas = sacos("Entradas trasladadas", "right-left", de_tipo("TRASLADADAS"), "trasladadas"),
    despachos = sacos("Despachos", "truck", despachos_arenales, "despachos"),
    facturacion = sacos("Facturación", "file-invoice", facturacion_arenales, "facturacion", "Producto", "Sacos"),
    rechazos = sacos("Rechazos", "ban", rechazos_arenales, "rechazos", "Producto", bueno = -1),
    ingresos = rubros("Ingresos", "money-bill-wave", "INGRESOS", "Producto"),
    costo_venta = rubros("Costo de venta", "money-bill-transfer", "COSTOS", "Producto", bueno = -1),
    ut_bruta = resultado("Utilidad bruta", "coins", "UtBruta", "Ingresos \u2212 costo de venta"),
    costos_operacionales = rubros("Costos operacionales", "building", "COSTOS OPERACIONALES", "Rubro", bueno = -1),
    ut_operacional = resultado("Utilidad operacional", "gears", "UtOperacional",
                               "Utilidad bruta \u2212 costos operacionales"),
    otros_ingresos = rubros("Otros ingresos", "circle-plus", "OTROS INGRESOS", "Rubro"),
    otros_costos = rubros("Otros costos", "circle-minus", "OTROS GASTOS", "Rubro", "otros_costos", -1),
    ut_antes_impuestos = resultado("Utilidad antes de impuestos", "scale-balanced", "UtAntesImpuesto",
                                   "Operacional + otros ingresos \u2212 otros costos"),
    impuesto = por_kilo(indicador("Impuesto de renta", "landmark", total(utilidad_arenales, "Impuesto"), "impuesto",
                                  "miles", "Miles de $COP", -1)),
    ut_neta = resultado("Utilidad neta", "chart-line", "UtNeta",
                        "Utilidad antes de impuestos \u2212 impuesto de renta"))
}

## Orden de la vista: cada vector es una fila y NA deja el espacio de una caja
.filas_vista_arenales <- list(
  operativa = list(c("propias", "trasladadas"), c("despachos", "facturacion", "rechazos")),
  financiera = list(c("ingresos", "costo_venta", "ut_bruta"), c(NA, "costos_operacionales", "ut_operacional"),
                    c("otros_ingresos", "otros_costos", "ut_antes_impuestos"), c(NA, "impuesto", "ut_neta")))

# Tablas ----
## Valor por kilo facturado de un concepto, para ir debajo de su caja
.tabla_kilo_arenales <- function(clave, x, periodos, evento) {
  columnas <- c("mes", "acum", "mes_ant", "acum_ant")
  valores <- lapply(periodos, x$valor)
  ppto <- if (!is.null(x$comparar)) vapply(periodos, x$comparar$valor, 0)
  datos <- data.frame(id = clave, indicador = "$COP por kilo", formato = "dinero", sentido = x$bueno,
                      semaforo = "ascendente", stats::setNames(valores, columnas))
  racafeModulos::racafeTablaIndicadores(datos, periodos$Mes$mes, evento = evento,
    metas = if (!is.null(ppto)) list(list(etiqueta = "Presupuesto", formato = "dinero", valores = ppto)),
    columnas = .columnas_mes_previo(periodos$Mes))
}

## Solo por mes: los saldos no se acumulan
.tabla_rotacion <- function(periodos) {
  valores <- lapply(periodos[c("Mes", "MesAnt")], function(p) {
    x <- as.data.frame(.leer_en(p)(inventario_arenales))[1, ]
    c(sum(.leer_en(p)(utilidad_arenales)$Costos), x$SaldoIni, x$SaldoFin, (x$SaldoIni + x$SaldoFin) / 2, x$Rotacion)
  })
  datos <- data.frame(indicador = c("Costo de venta (miles de $COP)", "Inventario inicial (miles de $COP)",
                                    "Inventario final (miles de $COP)", "Inventario promedio (miles de $COP)",
                                    "Rotación (días)"),
                      mes = valores$Mes, mes_ant = valores$MesAnt, formato = c(rep("miles", 4), "coma"),
                      sentido = c(0, 0, 0, 0, -1), destacar = c(rep(FALSE, 4), TRUE))
  racafeModulos::racafeTablaIndicadores(datos, titulo = "Rotación de inventarios", icono = "rotate",
    tooltip = .ayuda_caja(.fuentes_arenales$rotacion),
    columnas = c(mes = .mes_corto(periodos$Mes$mes), mes_ant = .mes_corto(periodos$MesAnt$mes)))
}

## Posición de coproductos por producto; al seleccionar un valor se abre por sucursal
.posiciones <- list(INVENTARIO = c("Inventario de producto terminado", "boxes-stacked"),
                    VENTAS = c("Ventas por entregar", "list-check"),
                    CONTRATOS = c("Contratos pendientes", "file-signature"))
.al_final <- function(x) c(sort(setdiff(x, "TOTAL")), intersect("TOTAL", x))

.tabla_posicion <- function(tipo, evento) {
  x <- posicion_coproductos[posicion_coproductos$Tipo == tipo & posicion_coproductos$Sucursal == "TOTAL", ]
  x <- x[match(.al_final(x$Producto), x$Producto), ]
  datos <- data.frame(id = rep(tipo, nrow(x)), indicador = x$Producto, mes = x$Sacos, acum = x$ValorKilo,
                      destacar = x$Producto == "TOTAL")
  racafeModulos::racafeTablaIndicadores(datos, titulo = .posiciones[[tipo]][1], icono = .posiciones[[tipo]][2],
    rotulo = "Producto", columnas = c(mes = "Sacos", acum = "Valor por kilo ($COP)"), evento = evento)
}

## Sucursales por producto de una medida
.posicion_sucursales <- function(tipo, columna) {
  x <- posicion_coproductos[posicion_coproductos$Tipo == tipo, ]
  valores <- tapply(x[[columna]], list(x$Sucursal, x$Producto), sum)
  valores <- valores[.al_final(rownames(valores)), .al_final(colnames(valores)), drop = FALSE]
  texto <- apply(valores, 2, .formatear, "coma")
  datos <- data.frame(Sucursal = rownames(valores), matrix(texto, nrow(valores)), check.names = FALSE)
  names(datos)[-1] <- stringr::str_to_sentence(colnames(valores))
  gt::tab_style(.tabla_base(datos), gt::cell_text(weight = "bold"),
                gt::cells_body(rows = datos$Sucursal == "TOTAL"))
}

# UI ----
.arenales_ui <- function(id) {
  ns <- shiny::NS(id)
  indicadores <- .indicadores_arenales()
  filas <- function(seccion) lapply(.filas_vista_arenales[[seccion]], function(claves) {
    shiny::fluidRow(lapply(claves, function(clave) {
      if (is.na(clave)) return(shiny::column(12 / length(claves), class = "d-none d-lg-block"))
      caja <- .caja_indicador_ui(ns, clave, indicadores[[clave]])
      shiny::column(12, class = paste0("col-md-6 col-lg-", 12 / length(claves), " mb-3"),
        if (is.null(indicadores[[clave]]$por_kilo)) caja
        else shiny::tagList(shiny::div(class = "mb-2", caja), shiny::uiOutput(ns(paste0("kilo_", clave)))))
    }))
  })
  seccion <- function(nombre, titulo, ..., ayuda = NULL) {
    racafeShiny::racafeCollapsible(ns(nombre), titulo, open = TRUE, ...,
                                   header = shiny::h5(class = "mb-0", titulo, ayuda))
  }
  shiny::tags$main(class = "template-main",
    shiny::div(class = "mb-3", shiny::h1(class = "mb-1", "Indicadores de gestión de Arenales"),
      shiny::div(class = "text-muted", shiny::textOutput(ns("periodo_titulo"), inline = TRUE))),
    seccion("operativa", "Información operativa", filas("operativa")),
    seccion("financiera", "Información financiera (miles de $COP)", filas("financiera"),
      shiny::fluidRow(shiny::column(12, class = "col-lg-6 mb-3", shiny::uiOutput(ns("rotacion")))),
      .nota("Debajo de cada valor, su variación frente al mes anterior.",
            "El acumulado se compara con el acumulado al mes anterior.",
            "Seleccione un valor por kilo para ver su detalle.")),
    seccion("posicion", "Posición de coproductos",
      ayuda = .ayuda("Origen de los datos", .fuentes_arenales$posicion),
      shiny::div(class = "text-muted mb-2", paste("Información a:", .fecha_cierre(posicion_coproductos))),
      shiny::fluidRow(lapply(names(.posiciones), function(tipo) {
        shiny::column(12, class = "col-lg-4 mb-3", .tabla_posicion(tipo, ns("posicion_celda")))
      })),
      .nota("Seleccione un valor para verlo por sucursal.")))
}

# Server ----
.arenales_server <- function(id, mes) {
  indicadores <- .indicadores_arenales()
  shiny::moduleServer(id, function(input, output, session) {
    periodo <- shiny::reactive(.definir_periodo(mes(), FALSE))
    periodos <- shiny::reactive(.cuatro_periodos(periodo(), TRUE))
    output$periodo_titulo <- shiny::renderText(periodo()$titulo)

    ## Cajas y sus detalles, que también abren en el mes anterior ----
    previo <- shiny::reactiveVal(FALSE)
    periodo_detalle <- shiny::reactive(.definir_periodo(if (previo()) .mes_previo(mes()) else mes(), FALSE))
    detalles <- lapply(stats::setNames(nm = names(indicadores)), function(clave) {
      detalle <- .detalle_indicador(clave, indicadores[[clave]], "ARENALES", periodo_detalle, previo)
      .caja_indicador_server(clave, indicadores[[clave]], periodos, detalle)
      detalle
    })

    ## Tablas ----
    del_pyg <- Filter(function(x) !is.null(x$por_kilo), indicadores)
    lapply(names(del_pyg), function(clave) {
      output[[paste0("kilo_", clave)]] <- racafeShiny::racafeRenderUI(
        .tabla_kilo_arenales(clave, del_pyg[[clave]]$por_kilo, periodos(), session$ns("kilo_celda")))
    })
    output$rotacion <- racafeShiny::racafeRenderUI(.tabla_rotacion(periodos()))
    shiny::observeEvent(input$kilo_celda, {
      sel <- input$kilo_celda
      shiny::req(is.list(sel), sel$id %in% names(del_pyg), sel$col %in% c("mes", "acum", "mes_ant", "acum_ant"))
      .abrir_detalle(detalles[[sel$id]], anterior = endsWith(sel$col, "_ant"))
    })
    shiny::observeEvent(input$posicion_celda, {
      tipo <- input$posicion_celda$id
      shiny::req(tipo %in% names(.posiciones))
      titulo <- function(x) shiny::h6(class = "mt-3 font-weight-bold", shiny::span(x))
      shiny::showModal(racafeForms::racafeModalDetail(size = "ventana", easy_close = TRUE,
        title = shiny::span(paste0(.posiciones[[tipo]][1], " por sucursal. Información a: ",
                                   .fecha_cierre(posicion_coproductos))),
        titulo("Sacos"), shiny::div(style = "overflow-x:auto;", .posicion_sucursales(tipo, "Sacos")),
        titulo("Valor por kilo ($COP)"),
        shiny::div(style = "overflow-x:auto;", .posicion_sucursales(tipo, "ValorKilo")),
        footer = racafeForms::racafeModalFooter()))
    })
  })
}
