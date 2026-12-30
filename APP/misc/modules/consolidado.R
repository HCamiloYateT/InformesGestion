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
                            despachos = "Despachos", rechazos = "Rechazos", reclamos = "Reclamos",
                            ingresos = "Ingresos (miles de $COP)", costos_fijos = "Costos fijos (miles de $COP)",
                            costos_variables = "Costos variables",
                            ut_operacional = "Utilidad operacional (miles de $COP)",
                            otros_ingresos = "Otros ingresos (miles de $COP)",
                            otros_costos = "Otros costos (miles de $COP)",
                            puntos_compra = "Costos de puntos de compra (miles de $COP)",
                            ut_antes_corte = "Utilidad antes del corte (miles de $COP)",
                            cortes = "Resultado del corte (miles de $COP)", ut_neta = "Utilidad neta (miles de $COP)",
                            talento = "Indicadores de talento humano")

# Origen de los datos de cada sección y tabla ----
## Qué guarda cada fuente que lee DataPrep.R
.catalogo <- c(
  RESDIA = "Resumen diario: kilos de compras y de entradas",
  REGTRN = "Tiquetes de entrada: proveedor, municipio y calidad",
  EXCMVI = "Movimientos de lotes: producción y despachos",
  LOTORD = "Lotes: línea, marca, nombre comercial y defecto",
  CTBCPBM1 = "Movimientos contables: costos fijos, movilización y puntos de compra",
  NCUENTAS = "Cuentas contables", TipoGast = "Grupo de cada cuenta",
  TipGrpAc = "Tipo de cada grupo (fijo o variable)", NSubgrup = "Subgrupo de cada cuenta",
  CORTRLL = "Cortes de trilla: resultado y merma", NMARCOM = "Nombres comerciales y su preparación",
  NPREPARA = "Preparaciones", NDEFECTO = "Defectos", NPERSONA = "Nombres de proveedores y asociados",
  ANPPTOCOMPRAS = "Presupuesto de compras", ANDIVIPOLA = "Departamentos, municipios y coordenadas",
  ANPYGCLPRO = "Producto del PyG de cada línea", ANTRILLTEREXC = "Trillas para terceros: excelsos",
  ANTRILLTERCOP = "Trillas para terceros: consumos y pasillas", ANTRASLADOS = "Traslados entre trilladoras",
  ANRECHAZOSTRL = "Rechazos de trilladoras", ANRECLAMOSTRL = "Reclamos de trilladoras",
  ANCOSTOEST = "Costo estándar por saco, producto, sucursal y año", ANPYGPTCOS = "Presupuesto anual de costos fijos",
  ANKWENERGIA = "Energía consumida, en kW", ANVALENERGIA = "Valor de la energía",
  ANMOVILIZADORES = "Número de movilizadores", ANMETASKW = "Metas por saco",
  ANMETASCOSTOS = "Metas por saco y costo del cisco", ANMETASUPREMOS = "Meta de preparaciones superiores",
  ANOTROSINGRESOS = "Otros ingresos", ANOTROSCOSTOS = "Otros costos", ANPERSONAL = "Planta de personal",
  ANNUMHOREXTRA = "Horas extras", ANEMPHOREXTRA = "Empleados con horas extras",
  ANVALHOREXTRA = "Costo de las horas extras", ANNUMACCIDENTES = "Número de accidentes",
  ANDIASACCIDENTES = "Días de ausencia por accidentes", "Scores.xlsx" = "Score de cada proveedor",
  "MaestroSuperiores.xlsx" = "Preparación y defecto que cuentan como superiores")

## Fuentes de cada sección o tabla y, si hace falta, cómo se calcula
.cuentas <- c("CTBCPBM1", "NCUENTAS", "TipoGast", "TipGrpAc", "NSubgrup")
.trillas <- c("ANTRILLTEREXC", "ANTRILLTERCOP")
.tasa <- "Sobre despachos: verde hasta el 0.5%, ámbar hasta el 2% y rojo desde ahí."
.fuentes <- list(
  compras = list(c("RESDIA", "ANPPTOCOMPRAS")),
  entradas = list("RESDIA"),
  proveedores = list(c("RESDIA", "REGTRN", "NPERSONA", "Scores.xlsx"),
                     "Los kilos son los de RESDIA, repartidos entre los proveedores según sus tiquetes.",
                     "Pareto: los que suman cerca del 80% de los kilos.",
                     "Sin score se usa un estimado de la sucursal."),
  procedencia = list(c("RESDIA", "REGTRN", "ANDIVIPOLA"),
                     "Los kilos son los de RESDIA, repartidos entre los municipios según sus tiquetes.",
                     "Pareto: los que suman cerca del 80% de los kilos."),
  produccion = list(c("EXCMVI", "LOTORD", "ANPYGCLPRO", "ANTRASLADOS", .trillas),
                    "El producto nacional se lleva a sacos de 70 kg."),
  despachos = list(c("EXCMVI", "LOTORD", "ANPYGCLPRO", .trillas), "El producto nacional se lleva a sacos de 70 kg."),
  superiores = list(c("EXCMVI", "LOTORD", "NMARCOM", "NPREPARA", "NDEFECTO", "MaestroSuperiores.xlsx",
                      "ANMETASUPREMOS"), "Sacos superiores sobre los despachos sin consumos ni pasillas."),
  rechazos = list("ANRECHAZOSTRL", .tasa),
  reclamos = list("ANRECLAMOSTRL", .tasa),
  ingresos = list(c("EXCMVI", .trillas, "ANCOSTOEST"), "Sacos despachados por el costo estándar de su producto."),
  costos_fijos = list(.cuentas, "No incluye los puntos de compra."),
  costos_fijos_ind = list(c(.cuentas, "ANPYGPTCOS"),
                          "El presupuesto anual se reparte por igual en los doce meses.",
                          "En rojo, lo que pasa del 101%."),
  costos_variables = list(c("ANKWENERGIA", "ANVALENERGIA", "ANMOVILIZADORES", "CTBCPBM1", "ANMETASKW",
                            "ANMETASCOSTOS"),
                          "La movilización sale de la contabilidad, sin los puntos de compra.",
                          "Los valores por saco usan la producción."),
  ut_operacional = list(NULL, "Ingresos menos costos fijos y costos variables."),
  otros_ingresos = list("ANOTROSINGRESOS"),
  otros_costos = list(c("ANRECHAZOSTRL", "ANCOSTOEST", "CORTRLL", "ANMETASCOSTOS", "ANOTROSCOSTOS"),
                      "Rechazos: sacos rechazados por su costo estándar.",
                      "Cisco: merma de los cortes de trilla por su costo."),
  puntos_compra = list(.cuentas, "Son los centros de costo de los puntos de compra."),
  ut_antes_corte = list(NULL,
                        "Utilidad operacional más otros ingresos, menos otros costos y costos de puntos de compra."),
  cortes = list("CORTRLL", "Valor obtenido por saco por sus sacos, en el mes en que empezó el corte."),
  ut_neta = list(NULL, "Utilidad antes del corte más el resultado del corte."),
  talento = list(c("ANPERSONAL", "ANNUMHOREXTRA", "ANEMPHOREXTRA", "ANVALHOREXTRA", "ANNUMACCIDENTES",
                   "ANDIASACCIDENTES"),
                 "La planta es el promedio de los meses y su total, el promedio de las trilladoras."))

## Título con la ayuda de su origen. Se abre con un clic y no cambia al pasar el cursor
.con_fuente <- function(titulo, nombre) {
  tablas <- .fuentes[[nombre]][[1]]
  origen <- lapply(tablas, function(x) shiny::tagList(shiny::tags$b(paste0(x, ":")), paste0(.catalogo[[x]], ".")))
  ayuda <- racafeForms::racafeMethodology(title = "Origen de los datos", icon = "info",
    racafeForms::racafeNoticeList(c(origen, .fuentes[[nombre]][-1]), variant = "footnote"))
  dependencias <- htmltools::findDependencies(ayuda)
  ayuda <- htmltools::tagQuery(ayuda)$
    find("summary")$removeAttrs("title")$addAttrs(style = "background:#fff;color:#DA291C;")$resetSelected()$
    # Dentro del encabezado de una sección, un clic en el texto no debe cerrarla
    find(".rf-help-panel")$addAttrs(onclick = "event.preventDefault();")$allTags()
  shiny::tagList(titulo, htmltools::attachDependencies(ayuda, dependencias, append = TRUE))
}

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
         .fila("% DE CUMPLIMIENTO", comprado / presupuesto, "porcentaje", .color_meta(comprado / presupuesto, 1)))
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
    list(.fila("% DE CUMPLIMIENTO", valor, "porcentaje", .color_meta(valor, .limite_ejecucion, menor = TRUE)))
  },
  costos_variables = function(leer, periodo) {
    datos <- leer(costos_variables)
    variable <- function(item, ...) .valores(datos[datos$Item == item, ], ...)
    meta <- function(item) .directo(metas_sacos[metas_sacos$Item == item, ], "Meta")[c(.trilladoras, "TOTAL")]
    producido <- .valores(leer(produccion))
    kw_saco <- variable("ENERGÍA KW") / producido
    movilizacion_saco <- variable("MOVILIZACIONES") / producido
    list(.fila("ENERGÍA (KW)", variable("ENERGÍA KW")),
         .fila("COSTO DE ENERGÍA (MILES DE $COP)", variable("ENERGÍA ELÉCTRICA"), "miles0"),
         .fila("KW POR SACO", kw_saco, "numero", .color_meta(kw_saco, meta("KW POR SACO"), menor = TRUE)),
         .fila("NÚMERO DE MOVILIZADORES", variable("MOVILIZADORES", promedio = TRUE)),
         .fila("COSTO DE MOVILIZACIÓN (MILES DE $COP)", variable("MOVILIZACIONES"), "miles0"),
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

## Selector radial; sin el margen inferior del campo queda alineado con los botones
.botones <- function(id, choices) {
  botones <- racafeShiny::BotonesRadiales(id, choices = choices, color_activo = "#DA291C", size = "sm")
  htmltools::tagQuery(botones)$find(".form-group")$addClass("mb-0")$allTags()
}

# UI ----
.consolidado_ui <- function(id) {
  ns <- shiny::NS(id)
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
    racafeShiny::racafeCollapsible(ns(nombre), titulo, open = TRUE, ...,
      header = shiny::h5(class = "mb-0", .con_fuente(titulo, nombre)))
  }
  shiny::tags$main(class = "template-main",
    shiny::tagAppendAttributes(class = "mb-3", racafeForms::racafeActionBar(
      left = shiny::div(shiny::h1(class = "mb-1", "Indicadores de gestión consolidados"),
                        shiny::div(class = "text-muted", shiny::textOutput(ns("periodo_titulo"), inline = TRUE))),
      right = shiny::tagList(
        .botones(ns("periodo"), c("Acumulado", "Mensual")),
        .botones(ns("detalle"), c("Sucursal", "Total")),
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
      shiny::div(class = "mt-3", shiny::uiOutput(ns("superiores-tabla")))),
    seccion("rechazos", tabla("rechazos"), tabla("rechazos_ind")),
    seccion("reclamos", tabla("reclamos"), tabla("reclamos_ind")),
    seccion("ingresos", tabla("ingresos")),
    seccion("costos_fijos", shiny::uiOutput(ns("costos_fijos-tabla")),
      tabla("costos_fijos_ind", .con_fuente("Ejecución del presupuesto", "costos_fijos_ind"))),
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
    periodo <- shiny::reactive(.definir_periodo(mes(), shiny::req(input$periodo) == "Acumulado"))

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
    # El universo es la celda elegida y el conteo distingue cada apertura
    abrir <- function(nombre, footer, encabezado, ui, server, ...) {
      universo <- shiny::reactiveVal(NULL)
      id_detalle <- paste0("detalle_", nombre)
      server(id_detalle, universo, periodo)
      list(footer = footer, modal_titulo_fn = encabezado,
           modal_pre_fn = function(sel) {
             universo(list(rubro = sel$id, sucursal = sel$col, apertura = sum(universo()$apertura, 1)))
           },
           modal_contenido_fn = function(sel) ui(session$ns(id_detalle)), ...)
    }
    titulo <- function(nombre, con_rubro = FALSE) {
      function(sel) {
        rubro <- if (con_rubro) if (sel$id == "TOTAL") "Todos los rubros" else sel$id
        .titulo_detalle(nombre, periodo(), rubro, .nombre_universo(sel$col))
      }
    }
    nota <- function(nombre) paste("Seleccione un valor para ver el detalle de", nombre)
    detalles <- list(
      proveedores = abrir("proveedores", nota("proveedores de la columna."), titulo("proveedores"),
        .proveedores_ui, .proveedores_server, titulo = .con_fuente("Indicadores de proveedores", "proveedores")),
      procedencia = abrir("procedencia", nota("procedencia de la columna."), titulo("procedencia"),
        .procedencia_ui, .procedencia_server, titulo = .con_fuente("Indicadores de procedencia", "procedencia")),
      superiores = abrir("superiores", nota("preparaciones de la columna."), titulo("preparaciones superiores"),
        .superiores_ui, .superiores_server, titulo = .con_fuente("Preparaciones superiores", "superiores")),
      costos_fijos = abrir("costos_fijos", nota("costos del rubro y la columna."),
        titulo("costos fijos (miles de $COP)", con_rubro = TRUE), .costos_fijos_ui, .costos_fijos_server),
      ut_neta = abrir("ut_neta", nota("utilidad de la columna."), titulo("utilidad neta (miles de $COP)"),
        .utilidad_neta_ui, .utilidad_neta_server))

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
  })
}
