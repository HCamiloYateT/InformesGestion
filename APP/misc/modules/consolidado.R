# Cálculos por trilladora ----
.trilladoras <- c("BACHUÉ", "MEDELLÍN", "POPAYÁN", "ARMENIA", "PEREIRA", "BUCARAMANGA", "HUILA")
.conceptos_pyg <- c(Ingresos = "INGRESOS", CostosFijos = "COSTOS FIJOS", CostosVariables = "COSTOS VARIABLES",
                    UtOperacional = "UTILIDAD OPERACIONAL", OtrosIngresos = "OTROS INGRESOS",
                    OtrosCostos = "OTROS COSTOS", PuntosCompra = "COSTOS DE PUNTOS DE COMPRA",
                    UtAntesCorte = "UTILIDAD ANTES DEL CORTE", Cortes = "RESULTADO DEL CORTE",
                    UtNeta = "UTILIDAD NETA")

## Una columna de los datos sumada por trilladora y en total; con promedio = TRUE usa la media de los meses
.valores <- function(datos, columna = "Valor", promedio = FALSE) {
  sucursal <- factor(datos$Sucursal, .trilladoras)
  valor <- tapply(datos[[columna]], sucursal, sum, na.rm = TRUE, default = 0)
  if (promedio) valor <- valor / pmax(tapply(datos$Fecha, sucursal, function(x) length(unique(x)), default = 0), 1)
  c(valor, TOTAL = sum(valor))
}

## Fila de una tabla: texto con formato y color de cada celda
.fila <- function(grupo, concepto, valor, formato = "coma", color = "#212529", resaltar = FALSE) {
  columnas <- c(.trilladoras, "TOTAL")
  list(grupo = grupo, texto = c(Concepto = concepto, stats::setNames(.formatear(valor[columnas], formato), columnas)),
       color = rep_len(color, length(columnas)), resaltar = resaltar)
}

## Una fila por cada valor de una columna y su total
.filas_detalle <- function(grupo, datos, detalle, formato = "coma") {
  datos[[detalle]] <- ifelse(is.na(datos[[detalle]]), "SIN CLASIFICAR", as.character(datos[[detalle]]))
  filas <- lapply(split(datos, datos[[detalle]]), function(x) .fila(grupo, x[[detalle]][1], .valores(x), formato))
  c(unname(filas), list(.fila(grupo, "TOTAL", .valores(datos), formato, resaltar = TRUE)))
}

## Filas del estado de resultados, con la utilidad en verde o rojo
.filas_pyg <- function(datos) {
  lapply(names(.conceptos_pyg), function(concepto) {
    valor <- .valores(datos, concepto)
    es_resultado <- grepl("^Ut|^Cortes", concepto)
    .fila("", .conceptos_pyg[[concepto]], valor, "miles0", if (es_resultado) .color_meta(valor, 0) else "#212529",
          resaltar = es_resultado)
  })
}

.filas_operacion <- function(periodo) {
  leer <- function(datos) .en_periodo(datos, periodo$desde, periodo$hasta)
  tipo <- if (periodo$acumulado) "ACUMULADO" else "MES"
  del_periodo <- function(datos) datos[datos$Periodo == tipo & datos$Fecha == periodo$mes, ]
  # Los paretos y el score ya traen su total, no se suman
  directo <- function(datos, columna) stats::setNames(datos[[columna]], datos$Sucursal)
  pareto <- del_periodo(paretos)
  proveedores <- pareto[pareto$Tipo == "PROVEEDORES", ]
  origenes <- pareto[pareto$Tipo == "MUNICIPIOS", ]
  comprado <- .valores(leer(compras), "Kilos")
  presupuesto <- .valores(leer(ppto_compras), "Presupuesto")
  despachado <- .valores(leer(despachos))
  superior <- leer(despachos_superiores)
  superior <- .valores(superior, "Superiores") / .valores(superior, "Total")
  # Hasta 0,5 % de los despachos está bien y hasta 2 % es aceptable
  tasa <- function(grupo, concepto, datos) {
    valor <- .valores(leer(datos)) / despachado
    list(.fila(grupo, concepto, valor, "porcentaje", .color_meta(valor, 0.005, menor = TRUE, limite = 0.02), TRUE))
  }

  c(list(.fila("Compras (kg)", "COMPRAS REALIZADAS", comprado),
         .fila("Compras (kg)", "PRESUPUESTO DE COMPRAS", presupuesto),
         .fila("Compras (kg)", "CUMPLIMIENTO %", comprado / presupuesto, "porcentaje",
               .color_meta(comprado / presupuesto, 1), TRUE),
         .fila("Entradas (kg)", "TOTAL", .valores(leer(entradas), "Kilos"), resaltar = TRUE),
         .fila("Entradas (kg)", "NÚMERO DE PROVEEDORES", directo(proveedores, "Cantidad")),
         .fila("Entradas (kg)", "PROVEEDORES PARETO", directo(proveedores, "Pareto")),
         .fila("Entradas (kg)", "SCORE PONDERADO", directo(del_periodo(score_proveedores), "Score")),
         .fila("Entradas (kg)", "NÚMERO DE MUNICIPIOS", directo(origenes, "Cantidad")),
         .fila("Entradas (kg)", "MUNICIPIOS PARETO", directo(origenes, "Pareto"))),
    .filas_detalle("Producción (sacos de 70 kg)", leer(produccion), "Item"),
    .filas_detalle("Despachos (sacos de 70 kg)", leer(despachos), "Item"),
    list(.fila("Despachos (sacos de 70 kg)", "% PREPARACIONES SUPERIORES / TOTAL EXCELSOS", superior, "porcentaje",
               .color_meta(superior, meta_superiores), TRUE)),
    .filas_detalle("Rechazos (sacos)", leer(rechazos), "Item"),
    tasa("Rechazos (sacos)", "% DE RECHAZOS SOBRE DESPACHOS", rechazos),
    .filas_detalle("Reclamos (sacos)", leer(reclamos), "Item"),
    tasa("Reclamos (sacos)", "% DE RECLAMOS SOBRE DESPACHOS", reclamos))
}

.filas_costos_fijos <- function(periodo) {
  fijos <- .en_periodo(costos_fijos, periodo$desde, periodo$hasta)
  cumplimiento <- .valores(fijos) / .valores(fijos, "Presupuesto")
  c(.filas_detalle("", fijos, "Grupo", "miles0"),
    list(.fila("", "% DE EJECUCIÓN DEL PRESUPUESTO", cumplimiento, "porcentaje",
               .color_meta(cumplimiento, 1, menor = TRUE), TRUE)))
}

.filas_ingresos_costos <- function(periodo) {
  leer <- function(datos) .en_periodo(datos, periodo$desde, periodo$hasta)
  variables <- leer(costos_variables)
  variable <- function(item, ...) .valores(variables[variables$Item == item, ], ...)
  meta <- function(item) {
    metas <- metas_sacos[metas_sacos$Item == item, ]
    stats::setNames(metas$Meta, metas$Sucursal)[c(.trilladoras, "TOTAL")]
  }
  producido <- .valores(leer(produccion))
  kw_saco <- variable("ENERGÍA KW") / producido
  movilizacion_saco <- variable("MOVILIZACIONES") / producido
  grupo <- "Energía y movilización"

  c(.filas_detalle("Ingresos (miles de $COP)", leer(ingresos), "Item", "miles0"),
    list(.fila(grupo, "ENERGÍA (KW)", variable("ENERGÍA KW")),
         .fila(grupo, "COSTO DE ENERGÍA (MILES $COP)", variable("ENERGÍA ELÉCTRICA"), "miles0"),
         .fila(grupo, "KW POR SACO", kw_saco, "numero", .color_meta(kw_saco, meta("KW POR SACO"), menor = TRUE), TRUE),
         .fila(grupo, "NÚMERO DE MOVILIZADORES", variable("MOVILIZADORES", promedio = TRUE)),
         .fila(grupo, "COSTO DE MOVILIZACIÓN (MILES $COP)", variable("MOVILIZACIONES"), "miles0"),
         .fila(grupo, "COSTO DE MOVILIZACIÓN POR SACO ($COP)", movilizacion_saco, "dinero",
               .color_meta(movilizacion_saco, meta("COSTO DE MOVILIZACIÓN POR SACO"), menor = TRUE), TRUE),
         .fila("Otros ingresos (miles de $COP)", "TOTAL", .valores(leer(otros_ingresos)), "miles0", resaltar = TRUE)),
    .filas_detalle("Otros costos (miles de $COP)", leer(otros_costos), "Item", "miles0"),
    .filas_detalle("Costos de puntos de compra (miles de $COP)", leer(costos_puntos), "Grupo", "miles0"))
}

.filas_talento <- function(periodo) {
  datos <- .en_periodo(talento_humano, periodo$desde, periodo$hasta)
  formatos <- c("PLANTA DE PERSONAL TOTAL" = "coma", "HORAS EXTRAS" = "coma",
                "HORAS EXTRAS - CANTIDAD EMPLEADOS" = "coma", "COSTO $ HORAS EXTRAS" = "dinero",
                "NÚMERO DE ACCIDENTES" = "coma", "CANTIDAD EN DÍAS DE AUSENCIA - ACCIDENTES" = "coma")
  lapply(names(formatos), function(item) {
    .fila("", item, .valores(datos[datos$Item == item, ], promedio = item == "PLANTA DE PERSONAL TOTAL"),
          formatos[[item]])
  })
}

# Tablas ----
## Las filas pasan a un data frame de textos que conserva colores, grupos y filas resaltadas como atributos.
## Con solo_total = TRUE queda únicamente la columna TOTAL
.datos_tabla <- function(filas, solo_total = FALSE) {
  datos <- as.data.frame(do.call(rbind, lapply(filas, `[[`, "texto")), check.names = FALSE)
  colores <- do.call(rbind, lapply(filas, `[[`, "color"))
  if (solo_total) {
    datos <- datos[c("Concepto", "TOTAL")]
    colores <- colores[, ncol(colores), drop = FALSE]
  }
  structure(datos, colores = colores,
            grupos = vapply(filas, `[[`, "", "grupo"), resaltadas = vapply(filas, `[[`, NA, "resaltar"))
}

.tabla_trilladoras <- function(datos, ...) {
  colores <- attr(datos, "colores")
  grupos <- attr(datos, "grupos")
  resaltadas <- which(attr(datos, "resaltadas"))
  solo_total <- ncol(datos) == 2
  tabla <- racafeShiny::racafeTableVancouver(datos, total_rows = FALSE, row_padding = 3,
    width = if (solo_total) "560px" else "100%", min_width = if (!solo_total) 980,
    align = c("left", rep("right", ncol(datos) - 1)), labels = c(Concepto = " "))
  # Anchos fijos para que cada trilladora quede en la misma posición en todas las tablas
  if (!solo_total) tabla <- gt::cols_width(tabla, Concepto ~ gt::pct(28), gt::everything() ~ gt::pct(9))
  if (length(resaltadas)) {
    tabla <- gt::tab_style(tabla, gt::cell_text(weight = "bold"), gt::cells_body(rows = resaltadas))
  }
  for (color in setdiff(unique(c(colores)), "#212529")) for (i in seq_len(ncol(colores))) {
    filas <- which(colores[, i] == color)
    if (length(filas)) {
      tabla <- gt::tab_style(tabla, gt::cell_text(color = color), gt::cells_body(columns = i + 1, rows = filas))
    }
  }
  # Se agregan de abajo hacia arriba porque gt deja de primero el último grupo
  if (any(nzchar(grupos))) for (grupo in rev(unique(grupos))) {
    tabla <- gt::tab_row_group(tabla, label = grupo, rows = which(grupos == grupo), id = grupo)
  }
  gt::tab_options(tabla, table.align = "left", row_group.font.weight = "bold", row_group.background.color = "#F5F6F7")
}

## Detalle de un rubro de costos fijos: ejecución, año anterior y cumplimiento del presupuesto
.detalle_costos_fijos <- function(periodo, rubro, sucursal) {
  datos <- costos_fijos[(sucursal == "TOTAL" | costos_fijos$Sucursal == sucursal) &
                          (rubro == "TOTAL" | costos_fijos$Grupo %in% rubro), ]
  datos$Subgrupo <- ifelse(is.na(datos$Subgrupo), "SIN CLASIFICAR", datos$Subgrupo)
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
  tabla <- data.frame(row.names(valores), lapply(valores[1:5], .formatear, "miles0"),
                      matrix(.formatear(cumplimiento, "porcentaje"), ncol = 3))
  names(tabla) <- c(" ", corta(periodo$mes), paste("Acum.", format(periodo$mes, "%Y")), corta(anual$hasta_ant),
                    paste("Acum.", periodo$anho_ant), "Presupuesto mes", "Cump. mes", "Cump. acum.", "Cump. proyectado")
  salida <- racafeShiny::racafeTableVancouver(tabla, align = c("left", rep("right", 8)), row_padding = 3,
                                              min_width = 900, source_note = "Valores en miles de $COP.")
  for (i in 1:3) {
    excedidos <- which(is.finite(cumplimiento[, i]) & cumplimiento[, i] > 1.01)
    if (length(excedidos)) {
      salida <- gt::tab_style(salida, gt::cell_text(color = "#C0392B", weight = "bold"),
                              gt::cells_body(columns = i + 6, rows = excedidos))
    }
  }
  salida
}

# UI ----
.secciones_consolidado <- c("sec_resultado", "sec_operacion", "sec_fijos", "sec_ingresos", "sec_talento")

.consolidado_ui <- function(id) {
  ns <- shiny::NS(id)
  seccion <- function(nombre, titulo, ...) racafeShiny::racafeCollapsible(ns(nombre), titulo, open = TRUE, ...)
  opciones <- function(nombre, choices) {
    botones <- racafeShiny::BotonesRadiales(ns(nombre), choices = choices, color_activo = "#DA291C", size = "sm")
    # Sin el margen inferior del campo quedan alineados con el botón de plegar
    htmltools::tagQuery(botones)$find(".form-group")$addClass("mb-0")$allTags()
  }
  shiny::tags$main(class = "template-main",
    shiny::tagAppendAttributes(class = "mb-3", racafeForms::racafeActionBar(
      left = shiny::h1(shiny::textOutput(ns("titulo"), inline = TRUE)),
      right = shiny::tagList(
        opciones("periodo", c("Acumulado", "Mensual")),
        opciones("detalle", c("Sucursal", "Total")),
        racafeForms::racafeButton("plegar", "Expandir / Contraer todo", variant = "secondary", ns = ns)))),
    shiny::uiOutput(ns("indicadores")),
    seccion("sec_resultado", "Resultado (miles de $COP)", shiny::uiOutput(ns("resultado-tabla"))),
    seccion("sec_operacion", "Operación", shiny::uiOutput(ns("operacion"))),
    seccion("sec_fijos", "Costos fijos (miles de $COP)", shiny::uiOutput(ns("fijos-tabla"))),
    seccion("sec_ingresos", "Ingresos y otros costos", shiny::uiOutput(ns("ingresos_costos"))),
    seccion("sec_talento", "Talento humano", shiny::uiOutput(ns("talento"))))
}

# Server ----
.consolidado_server <- function(id, mes) {
  shiny::moduleServer(id, function(input, output, session) {
    elegida <- shiny::reactiveVal(NULL)
    periodo <- shiny::reactive(.definir_periodo(mes(), shiny::req(input$periodo) == "Acumulado"))
    tabla <- function(filas) .datos_tabla(filas, solo_total = shiny::req(input$detalle) == "Total")

    ## Si hay alguna sección abierta las cierra todas; si no, las abre
    shiny::observeEvent(input$plegar, {
      abrir <- !any(vapply(.secciones_consolidado, function(x) isTRUE(input[[x]]), NA))
      for (seccion in .secciones_consolidado) racafeShiny::racafeUpdateCollapsible(session, seccion, abrir)
    })

    output$titulo <- shiny::renderText(paste("Consolidado:", periodo()$titulo))

    ## Totales del periodo frente al año anterior
    output$indicadores <- racafeShiny::racafeRenderUI({
      p <- periodo()
      indicador <- function(nombre, datos, columna, formato = "coma") {
        total <- function(desde, hasta) {
          .formatear(.valores(.en_periodo(datos, desde, hasta), columna)[["TOTAL"]], formato)
        }
        racafeForms::racafeMetric(total(p$desde, p$hasta), nombre,
                                  detail = paste0(p$anho_ant, ": ", total(p$desde_ant, p$hasta_ant)))
      }
      racafeForms::racafeMetricGrid(columns = 4L,
        indicador("Compras (kg)", compras, "Kilos"),
        indicador("Despachos (sacos)", despachos, "Valor"),
        indicador("Costos fijos (miles)", costos_fijos, "Valor", "miles0"),
        indicador("Utilidad neta (miles)", utilidad, "UtNeta", "miles0"))
    })

    ## Tablas de solo lectura
    output$operacion <- racafeShiny::racafeRenderUI(.tabla_trilladoras(tabla(.filas_operacion(periodo()))))
    output$ingresos_costos <- racafeShiny::racafeRenderUI(
      .tabla_trilladoras(tabla(.filas_ingresos_costos(periodo()))))
    output$talento <- racafeShiny::racafeRenderUI(.tabla_trilladoras(tabla(.filas_talento(periodo()))))

    ## Resultado: cada valor abre la cascada de su trilladora
    racafeModulos::TablaVancouverCeldas("resultado", id_col = "Concepto", datos_fn = .tabla_trilladoras,
      data = shiny::reactive(tabla(.filas_pyg(.en_periodo(utilidad, periodo()$desde, periodo()$hasta)))),
      footer = "Seleccione un valor para ver cómo se forma la utilidad neta de esa trilladora.",
      modal_titulo_fn = function(sel) paste0("Utilidad neta: ", sel$col, ", ", periodo()$titulo),
      modal_pre_fn = function(sel) elegida(sel$col),
      modal_contenido_fn = function(sel) plotly::plotlyOutput(session$ns("cascada"), height = "480px"))

    output$cascada <- racafeShiny::racafeRenderPlotly({
      shiny::req(elegida())
      datos <- .en_periodo(utilidad, periodo()$desde, periodo()$hasta)
      valor <- vapply(names(.conceptos_pyg), function(x) .valores(datos, x)[[elegida()]], numeric(1)) / 1000
      # Los costos restan en la cascada
      resta <- names(valor) %in% c("CostosFijos", "CostosVariables", "OtrosCostos", "PuntosCompra")
      racafeGraph::racafeWaterfallChart(unname(.conceptos_pyg), unname(ifelse(resta, -valor, valor)),
        ifelse(grepl("^Ut", names(valor)), "total", "relative"), unidad = "Miles de $COP")
    })

    ## Costos fijos: cada valor abre el detalle del rubro
    racafeModulos::TablaVancouverCeldas("fijos", id_col = "Concepto", datos_fn = .tabla_trilladoras,
      data = shiny::reactive(tabla(.filas_costos_fijos(periodo()))),
      footer = "Seleccione un valor para ver el detalle del rubro.",
      seleccion_permitida = function(sel) !startsWith(sel$id, "%"),
      modal_titulo_fn = function(sel) paste0("Costos fijos: ", sel$id, ", ", sel$col),
      modal_contenido_fn = function(sel) .detalle_costos_fijos(periodo(), sel$id, sel$col))
  })
}
