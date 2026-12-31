# Detalle de un indicador de una trilladora ----
# Muestra el mes, el acumulado, su composición, si la tiene, y su mes a mes.
# Cada indicador se define en trilladora.R con:
#   valor(periodo), formato, bueno y sumable; y, si aplican, comparar (presupuesto o meta), desglose, calidades,
#   adicional (tablas aparte, por título), partes (los indicadores que se siguen por separado mes a mes) y
#   contra_mes (TRUE para comparar con el mes anterior y no con el año anterior)

# Datos ----
.leer_en <- function(periodo) function(datos) .en_periodo(datos, periodo$desde, periodo$hasta)

## Filas de una tabla del Consolidado para una sola sucursal
.filas_sucursal <- function(tabla, periodo, sucursal) {
  lapply(tabla(.leer_en(periodo), periodo), function(x) {
    list(concepto = x$concepto, formato = x$formato, valor = x$valor[[sucursal]], color = x$color[[sucursal]])
  })
}

## El mes y el acumulado de análisis y los del año anterior o, con `contra_mes`, los del mes anterior
.mes_previo <- function(mes) seq(mes, by = "-1 month", length.out = 2)[2]
.cuatro_periodos <- function(periodo, contra_mes = FALSE) {
  anterior <- if (contra_mes) .mes_previo(periodo$mes) else periodo$hasta_ant
  list(Mes = .definir_periodo(periodo$mes, FALSE), Acum = .definir_periodo(periodo$mes, TRUE),
       MesAnt = .definir_periodo(anterior, FALSE), AcumAnt = .definir_periodo(anterior, TRUE))
}

## Los conceptos de una tabla en los cuatro periodos. Un rubro que falta en uno está en cero; el total va al final
.desglosar <- function(tabla, periodo, sucursal, contra_mes = FALSE) {
  filas <- lapply(.cuatro_periodos(periodo, contra_mes), function(p) .filas_sucursal(tabla, p, sucursal))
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

## De enero al mes de análisis, con el año anterior y lo que se compara. Con `acumulado` cada mes trae lo que va del
## año; si no, la última fila es el acumulado
.mes_a_mes <- function(indicador, periodo, acumulado = FALSE) {
  meses <- seq(racafeCore::PrimerDia(periodo$mes, uni = "year"), periodo$mes, by = "month")
  periodos <- lapply(meses, .definir_periodo, acumulado)
  if (!acumulado) periodos <- c(periodos, list(.definir_periodo(periodo$mes, TRUE)))
  anteriores <- lapply(periodos, function(p) {
    .definir_periodo(if (isTRUE(indicador$contra_mes)) .mes_previo(p$mes) else p$hasta_ant, p$acumulado)
  })
  datos <- data.frame(Mes = c(.mes_corto(meses), if (!acumulado) "ACUMULADO"),
                      Valor = vapply(periodos, indicador$valor, 0), Anterior = vapply(anteriores, indicador$valor, 0))
  # Antes del primer mes cargado no hay dato: no es cero
  datos$Anterior[vapply(anteriores, function(p) p$hasta < fecha_ini, NA)] <- NA
  datos$Variacion <- .cambio(datos$Valor, datos$Anterior, indicador$formato)
  if (!is.null(indicador$comparar)) {
    datos$Comparado <- vapply(periodos, indicador$comparar$valor, 0)
    if (indicador$comparar$cumplimiento) datos$Cumplimiento <- .dividir(datos$Valor, datos$Comparado)
  }
  datos
}

## Kilos por calidad en los cuatro periodos: el pergamino seco y los especiales
.por_calidad <- function(datos, periodo, sucursal) {
  datos <- datos[datos$Sucursal == sucursal, ]
  datos$Clave <- paste(datos$Pergamino, datos$Calidad, sep = "|")
  claves <- unique(datos[c("Clave", "Pergamino", "Calidad")])
  kilos <- lapply(.cuatro_periodos(periodo), function(p) {
    x <- .en_periodo(datos, p$desde, p$hasta)
    unname(tapply(x$Kilos, factor(x$Clave, claves$Clave), sum, default = 0))
  })
  x <- data.frame(Grupo = claves$Pergamino, Calidad = claves$Calidad, kilos)
  x <- x[rowSums(abs(x[names(kilos)])) > 0, ]
  if (!nrow(x)) return(NULL)
  x[order(x$Grupo != "PERGAMINO SECO", -x$Acum, x$Calidad), ]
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

## Verde si el cambio favorece y rojo si no. `bueno`: 1 si subir es favorable, -1 si no y 0 si no se califica
.color_cambio <- function(cambio, bueno = 1) {
  ifelse(!is.finite(cambio) | cambio == 0 | bueno == 0, "#6C757D", .color_signo(cambio * bueno))
}

## Títulos de los cuatro periodos
.titulos_periodos <- function(periodo, contra_mes = FALSE) {
  if (!contra_mes) return(.titulos_costos(periodo)[c("Mes", "Acum", "MesAnt", "AcumAnt")])
  meses <- .mes_corto(c(periodo$mes, .mes_previo(periodo$mes)))
  # Sin el año en el acumulado, los títulos caben debajo de una caja
  stats::setNames(c(meses, paste("Acum.", tolower(sub(" .*", "", meses))))[c(1, 3, 2, 4)], c("Mes", "Acum", "MesAnt", "AcumAnt"))
}
## Los mismos títulos para racafeTablaIndicadores(); NULL deja los suyos, que son los del año anterior
.columnas_mes_previo <- function(periodo) {
  stats::setNames(.titulos_periodos(periodo, TRUE), c("mes", "acum", "mes_ant", "acum_ant"))
}
.titulos_variacion <- c(VarMes = "Var. mes", VarAcum = "Var. acum.")

.grupos_producto <- function(producto) {
  convencionales <- c("EXCELSOS", "SUPREMOS, DUNKIN Y MILLSTONE", "PRODUCTO DE COLOMBIA", "PRACTICES", "4C Y CRECER")
  diferenciados <- c("CERTIFICADOS", "REGIONALES", "PERFIL DE TAZA", "FINCA")
  ifelse(producto %in% convencionales, "CONVENCIONALES", ifelse(producto %in% diferenciados, "DIFERENCIADOS",
    ifelse(producto == "CONSUMOS Y PASILLAS SACOS DE 70KG", "COPRODUCTOS", producto)))
}

## Rojos y grises corporativos, con cafés de apoyo. Cada grupo de producto conserva siempre su color
.colores_serie <- c("#DA291C", "#495057", "#B08968", "#7A1712", "#A1A1A1", "#E6A19A", "#5C4033", "#D6D6D6")
.colores_grupo <- c("DIFERENCIADOS" = "#DA291C", "CONVENCIONALES" = "#495057", "A LA MEDIDA" = "#7A1712",
                    "COPRODUCTOS" = "#B08968", "TRILLAS PARA TERCEROS" = "#C8C8C8")

## Participación de cada grupo en los cuatro periodos; un periodo sin un total positivo queda vacío
.grafica_distribucion <- function(datos, titulos, agrupar) {
  datos <- datos[datos$Concepto != "TOTAL", ]
  valores <- rowsum(as.matrix(datos[names(titulos)]), agrupar(datos$Concepto), reorder = FALSE)
  valores <- valores[rowSums(abs(valores)) > 0, , drop = FALSE]
  shiny::validate(shiny::need(nrow(valores), "No hay registros en estos periodos."))
  total <- colSums(valores)
  partes <- sweep(valores, 2, ifelse(total > 0, total, NA), "/")
  colores <- rep_len(.colores_serie, nrow(partes))
  if (all(rownames(partes) %in% names(.colores_grupo))) colores <- unname(.colores_grupo[rownames(partes)])
  periodos <- factor(titulos, rev(titulos))
  grafica <- plotly::plot_ly(height = 300)
  for (i in seq_len(nrow(partes))) {
    # El porcentaje va dentro de la barra cuando cabe
    texto <- ifelse(is.finite(partes[i, ]) & partes[i, ] >= 0.08, .formatear(partes[i, ], "porcentaje"), "")
    claro <- colores[i] %in% c("#C8C8C8", "#D6D6D6", "#E6A19A", "#A1A1A1", "#B08968")
    grafica <- plotly::add_bars(grafica, x = partes[i, ], y = periodos, name = rownames(partes)[i], orientation = "h",
      marker = list(color = colores[i], line = list(color = "#FFFFFF", width = 1)), hoverinfo = "text",
      hovertext = paste0(titulos, "<br><b>", rownames(partes)[i], "</b>: ", .porcentaje(partes[i, ])),
      text = texto, textposition = "inside", insidetextanchor = "middle", textangle = 0,
      textfont = list(color = if (claro) "#212529" else "#FFFFFF", size = 11))
  }
  grafica <- plotly::layout(grafica, barmode = "stack", margin = list(l = 10, r = 10, t = 10),
    xaxis = list(title = "", tickformat = ",.0%"), yaxis = list(title = ""),
    legend = list(orientation = "h", y = -0.15, traceorder = "normal"))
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
  # Una serie sin ningún dato, como el año anterior al primero cargado, no se dibuja
  linea <- function(grafica, valor, nombre, color, tipo = "solid") {
    if (!any(is.finite(valor))) return(grafica)
    plotly::add_trace(grafica, y = valor / escala, name = nombre, type = "scatter", mode = "lines+markers",
      line = list(color = color, dash = tipo), marker = list(color = color), hoverinfo = "text",
      hovertext = ayuda(nombre, valor))
  }
  grafica <- plotly::plot_ly(x = meses, height = 320)
  grafica <- plotly::add_bars(grafica, y = datos$Valor / escala, name = anho, marker = list(color = "#DA291C"),
    hoverinfo = "text", hovertext = ayuda(anho, datos$Valor), textposition = "none")
  # El mes anterior ya es la barra de al lado
  if (!isTRUE(indicador$contra_mes)) grafica <- linea(grafica, datos$Anterior, periodo$anho_ant, "#8E99A8")
  if (!is.null(datos$Comparado)) {
    grafica <- linea(grafica, datos$Comparado, indicador$comparar$nombre, "#212529", "dash")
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

## Una tabla de textos ya con formato: el total en negrilla, el año anterior en gris, las variaciones en su color y los
## textos a la izquierda. `bueno` es uno para toda la tabla o uno por concepto
.tabla_textos <- function(id, datos, titulos, ..., bueno = 1) {
  estilo <- function(valor, indice, columna) {
    primera <- datos()[[1]][indice]
    negrilla <- if (primera %in% c("TOTAL", "ACUMULADO") || startsWith(primera, "7. ")) "bold"
    signo <- if (length(bueno) > 1) bueno[[primera]] else bueno
    if (startsWith(columna, "Var")) {
      cambio <- switch(substr(valor, 1, 1), "+" = 1, "-" = -1, 0)
      return(list(fontWeight = negrilla, color = .color_cambio(cambio, signo)))
    }
    if (columna == "Cumplimiento") {
      parte <- suppressWarnings(as.numeric(gsub("[%,]", "", valor))) / 100
      cumple <- if (signo > 0) parte >= 1 else parte <= .limite_ejecucion
      return(list(fontWeight = negrilla, color = if (!is.na(parte)) if (cumple) "#1A7A5E" else "#C0392B"))
    }
    list(fontWeight = negrilla, color = if (columna %in% c("MesAnt", "AcumAnt", "Anterior")) "#6C757D")
  }
  columnas <- c("Concepto", "Mes", "Valor", "Acum", "MesAnt", "AcumAnt", "Anterior", "Variacion", "VarMes", "VarAcum",
                "Comparado", "Cumplimiento", "Participacion", "Producto", "CostoEstandar", "Sacos", "Ingresos",
                "Costos", "Utilidad", "PorSaco", "Rubro", "Subgrupo", "Calculo")
  racafeModulos::TablaVancouver(id, data = datos, sortable = FALSE, searchable = FALSE, descargable = FALSE,
    page_size = .sin_paginas, tabla_fn = .tabla_base,
    col_specs = sapply(columnas, function(x) {
      c(list(style = estilo), if (x %in% c("Calculo", "Subgrupo")) list(align = "left"))
    }, simplify = FALSE),
    etiquetas_fn = function(x) as.list(titulos()[x]), ...)
}

## Los cuatro periodos con la variación debajo de cada valor. `bueno` dice si subir es favorable
.tabla_periodos <- function(x, periodo, bueno, formato = x$Formato, ...) {
  racafeModulos::racafeTablaIndicadores(periodo = periodo$mes, ..., datos = data.frame(indicador = x$Concepto,
    mes = x$Mes, acum = x$Acum, mes_ant = x$MesAnt, acum_ant = x$AcumAnt, formato = formato, sentido = bueno,
    destacar = x$Concepto == "TOTAL"))
}

# Mes a mes, con interruptor para ver el acumulado ----
.meses_ui <- function(id, titulo = NULL) {
  ns <- shiny::NS(id)
  shiny::div(class = "mt-3",
    if (!is.null(titulo)) shiny::h6(class = "font-weight-bold", shiny::span(titulo)),
    racafeForms::racafeInputSwitch("acumulado", "Ver acumulado", ns = ns),
    plotly::plotlyOutput(ns("grafica"), height = "320px"),
    shiny::div(style = "overflow-x:auto;", .tabla_ui(ns("tabla"))))
}

## `indicador` es un reactivo: en los costos cambia con el rubro y el punto elegidos
.meses_server <- function(id, indicador, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    datos <- shiny::reactive(.mes_a_mes(indicador(), periodo(), isTRUE(input$acumulado)))
    output$grafica <- racafeShiny::racafeRenderPlotly(.grafica_meses(datos(), indicador(), periodo()))
    .tabla_textos("tabla", shiny::reactive({
      x <- datos()
      formato <- indicador()$formato
      x$Variacion <- .texto_cambio(x$Variacion, formato)
      for (n in intersect(c("Valor", "Anterior", "Comparado"), names(x))) x[[n]] <- .formatear(x[[n]], formato)
      if (!is.null(x$Cumplimiento)) x$Cumplimiento <- .formatear(x$Cumplimiento, "porcentaje")
      x
    }), shiny::reactive(.titulos_meses(indicador(), periodo())), bueno = shiny::isolate(indicador()$bueno))
  })
}
.titulos_meses <- function(indicador, periodo) {
  c(Mes = "Mes", Valor = format(periodo$mes, "%Y"), Variacion = "Variación",
    Anterior = if (isTRUE(indicador$contra_mes)) "Mes anterior" else periodo$anho_ant,
    Comparado = indicador$comparar$nombre, Cumplimiento = "Cumplimiento")
}

## Hoja de la descarga: los valores en pesos y el % en el título, que deja la columna como porcentaje
.hoja_meses <- function(indicador, periodo) {
  x <- .mes_a_mes(indicador, periodo)
  titulos <- .titulos_meses(indicador, periodo)
  con_medida <- names(titulos) %in% c("Valor", "Anterior", "Comparado")
  titulos[con_medida] <- sprintf("%s (%s)", titulos[con_medida], .medida_excel(indicador))
  titulos[c("Variacion", "Cumplimiento")] <- c("Variación (%)", "Cumplimiento (%)")
  stats::setNames(x, titulos[names(x)])
}
.medida_excel <- function(indicador) {
  if (indicador$formato == "porcentaje") "%" else if (startsWith(indicador$formato, "miles")) "$COP" else
    indicador$unidad
}

# UI ----
.cajas_indicador <- function(indicador) {
  c(list(mes = c("Valor del mes", "calendar-day"), acumulado = c("Acumulado del año", "chart-simple")),
    if (!is.null(indicador$comparar) && indicador$comparar$cumplimiento) {
      list(comparado = c("Cumplimiento acumulado", "gauge-high"))
    } else if (indicador$sumable) list(promedio = c("Promedio mensual del año", "calculator"))
    else list(menor = c("Mes más bajo del año", "arrow-down")),
    if (!is.null(indicador$calidades)) list(principal = c("Pergamino seco en el acumulado", "seedling"))
    else if (!is.null(indicador$desglose)) list(principal = c("Mayor participación acumulada", "ranking-star"))
    else list(mayor = c("Mes más alto del año", "arrow-up")))
}

.indicador_ui <- function(id, indicador) {
  ns <- shiny::NS(id)
  tabla <- function(nombre) shiny::div(style = "overflow-x:auto;", .tabla_ui(ns(nombre)))
  titulo <- function(x) shiny::h6(class = "mt-3 font-weight-bold", shiny::span(x))
  .detalle_ui(ns, .cajas_indicador(indicador), NULL, metodologia = indicador$metodologia,
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      if (!is.null(indicador$calidades)) shiny::tabPanel("Calidades", value = "calidades",
        .boton_plegar(ns), tabla("calidades"),
        plotly::plotlyOutput(ns("grafica_calidades"), height = "300px")),
      if (!is.null(indicador$desglose)) shiny::tabPanel("Composición", value = "desglose",
        shiny::fluidRow(class = "mt-3", shiny::column(12, class = "col-lg-7", shiny::uiOutput(ns("desglose"))),
          shiny::column(12, class = "col-lg-5", plotly::plotlyOutput(ns("distribucion"), height = "300px")))),
      if (!is.null(indicador$adicional)) shiny::tabPanel(indicador$adicional$titulo, value = "adicional",
        lapply(seq_along(indicador$adicional$tablas), function(i) {
          shiny::tagList(titulo(names(indicador$adicional$tablas)[i]), shiny::uiOutput(ns(paste0("adicional", i))))
        })),
      shiny::tabPanel("Mes a mes", value = "meses", lapply(seq_along(indicador$partes), function(i) {
        .meses_ui(ns(paste0("meses", i)), names(indicador$partes)[i])
      }))))
}

# Cajas de la vista ----
## Un indicador con su detalle: el mes arriba y el acumulado debajo, cada uno con el del año anterior
.caja_indicador_ui <- function(ns, clave, x, ayuda = x$metodologia) {
  racafeModulos::cajaValor_ui(ns(clave), icono = x$icono, texto = .titulo_caja(x$titulo, ayuda),
    mostrar_boton = x$con_detalle, label_boton = NULL, icono_boton = "magnifying-glass-chart", button_size = "icon",
    tooltip = paste("Ver detalle de", x$titulo), detalle = shiny::uiOutput(ns(paste0(clave, "_acumulado"))),
    footer = shiny::uiOutput(ns(paste0(clave, "_notas"))))
}

.bloque_indicador <- function(x, q, corte) {
  negativo <- function(texto, valor) if (is.finite(valor) && valor < 0) .resaltar(texto, "#C0392B") else texto
  actual <- q[[corte]]
  anterior <- q[[paste0(corte, "Ant")]]
  valor <- x$valor(actual)
  previo <- x$valor(anterior)
  cambio <- .cambio(valor, previo, x$formato)
  flecha <- if (is.finite(cambio) && cambio != 0) if (cambio > 0) "\u25b2 " else "\u25bc "
  tono <- x$color(actual)
  texto <- paste0(flecha, .texto_cambio(cambio, x$formato))
  shiny::tagList(
    shiny::div(style = "font-size:12px;font-weight:600;color:#495057;", .largo_periodo(actual)),
    shiny::div(style = sprintf("font-size:%spx;font-weight:700;line-height:1.3;", if (corte == "Mes") 22 else 18),
      .resaltar(.formatear(valor, x$formato), if (is.null(tono)) "#212529" else tono),
      if (is.finite(cambio)) shiny::tags$span(style = paste0("font-size:12px;margin-left:6px;color:",
        .color_cambio(cambio, x$bueno), ";"), texto)),
    shiny::div(style = "font-size:12px;font-weight:400;color:#495057;", paste0(.largo_periodo(anterior), ": "),
               negativo(.formatear(previo, x$formato), previo)))
}

.caja_indicador_server <- function(clave, x, periodos, detalle) {
  output <- shiny::getDefaultReactiveDomain()$output
  control <- racafeModulos::cajaValor_server(clave, shiny::reactive(clave), formato = "coma",
                                             formatear = function(...) .bloque_indicador(x, periodos(), "Mes"))
  output[[paste0(clave, "_acumulado")]] <- racafeShiny::racafeRenderUI(.bloque_indicador(x, periodos(), "Acum"))
  output[[paste0(clave, "_notas")]] <- racafeShiny::racafeRenderUI(
    if (!is.null(x$notas)) lapply(x$notas(periodos()), shiny::div))
  if (x$con_detalle) shiny::observeEvent(control$click_detalle(), .abrir_detalle(detalle), ignoreInit = TRUE)
}

## Título y contenido del detalle de un indicador; el contenido avisa a su server que se abrió.
## `previo` es un reactiveVal que dice si se abre en el año anterior
.detalle_indicador <- function(clave, x, sucursal, periodo, previo) {
  ns <- shiny::getDefaultReactiveDomain()$ns
  id <- paste0("detalle_", clave)
  apertura <- shiny::reactiveVal(0)
  .indicador_server(id, x, sucursal, periodo, apertura)
  nombre <- paste0(tolower(substr(x$titulo, 1, 1)), substring(x$titulo, 2),
                   if (x$unidad == "Miles de $COP" && !grepl("$COP", x$titulo, fixed = TRUE)) " (miles de $COP)")
  list(titulo = function() .titulo_detalle(nombre, periodo(), sucursal),
       contenido = function(elegido, anterior = FALSE) {
         previo(anterior)
         apertura(apertura() + 1)
         .indicador_ui(ns(id), x)
       })
}

.abrir_detalle <- function(detalle, ...) {
  # El contenido fija el año del detalle y el título lo usa: va primero
  contenido <- detalle$contenido(...)
  shiny::showModal(racafeForms::racafeModalDetail(title = detalle$titulo(), contenido, size = "ventana",
    easy_close = TRUE, footer = racafeForms::racafeModalFooter()))
}

# Server ----
## `apertura` cambia cada vez que se abre el detalle
.indicador_server <- function(id, indicador, sucursal, periodo, apertura) {
  shiny::moduleServer(id, function(input, output, session) {
    formato <- indicador$formato
    contra_mes <- isTRUE(indicador$contra_mes)
    titulos <- shiny::reactive(.titulos_periodos(periodo(), contra_mes))
    meses <- shiny::reactive(.mes_a_mes(indicador, periodo()))
    valores <- shiny::reactive(vapply(.cuatro_periodos(periodo(), contra_mes), indicador$valor, 0))
    lapply(seq_along(indicador$partes), function(i) {
      .meses_server(paste0("meses", i), shiny::reactive(indicador$partes[[i]]), periodo)
    })

    ## Composición y tablas adicionales ----
    tabla_periodos <- function(nombre, tabla) {
      datos <- shiny::reactive(.desglosar(tabla, periodo(), sucursal, contra_mes))
      output[[nombre]] <- racafeShiny::racafeRenderUI(.tabla_periodos(datos(), periodo(), indicador$bueno,
        columnas = if (contra_mes) .columnas_mes_previo(periodo())))
      datos
    }
    desglose <- if (!is.null(indicador$desglose)) tabla_periodos("desglose", indicador$desglose)
    adicionales <- lapply(seq_along(indicador$adicional$tablas), function(i) {
      tabla_periodos(paste0("adicional", i), indicador$adicional$tablas[[i]])
    })
    if (!is.null(desglose)) output$distribucion <- racafeShiny::racafeRenderPlotly(
      .grafica_distribucion(desglose(), titulos(), indicador$agrupar))

    ## Calidades: los dos grupos abren sus calidades exactas ----
    if (!is.null(indicador$calidades)) {
      abiertos <- shiny::reactiveVal(character())
      shiny::observeEvent(apertura(), abiertos(character()))
      .plegar_server(abiertos, function() unique(calidades()$Grupo))
      calidades <- shiny::reactive(.por_calidad(indicador$calidades, periodo(), sucursal))
      cortes <- c("Mes", "MesAnt", "Acum", "AcumAnt")
      arbol <- shiny::reactive({
        x <- shiny::req(calidades())
        fila <- function(tipo, id, nombre, datos) {
          data.frame(Tipo = tipo, Id = id, Calidad = nombre, as.list(colSums(datos[cortes])))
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
        x <- do.call(rbind, c(bloques, list(fila("Total", "", "TOTAL", x))))
        total <- x[nrow(x), ]
        x$PartMes <- .dividir(x$Mes, total$Mes)
        x$PartAcum <- .dividir(x$Acum, total$Acum)
        x$VarMes <- .cambio(x$Mes, x$MesAnt, "coma")
        x$VarAcum <- .cambio(x$Acum, x$AcumAnt, "coma")
        x
      })
      estilo <- function(valor, indice, nombre) {
        list(fontWeight = if (arbol()$Tipo[indice] != "Calidad") "bold",
             color = if (startsWith(nombre, "Var")) .color_cambio(valor) else if (endsWith(nombre, "Ant")) "#6C757D")
      }
      columnas <- c("Calidad", "Mes", "PartMes", "MesAnt", "VarMes", "Acum", "PartAcum", "AcumAnt", "VarAcum")
      especificaciones <- sapply(columnas, function(x) {
        tipo <- if (x == "Calidad") "texto" else if (startsWith(x, "Part")) "porcentaje" else "kilos"
        celda <- if (startsWith(x, "Var")) list(cell = function(valor, ...) .texto_cambio(valor, "coma"))
        utils::modifyList(.especificar(NULL, tipo, align = if (x == "Calidad") "left" else "right", style = estilo),
                          c(celda, list()))
      }, simplify = FALSE)
      tabla <- racafeModulos::TablaVancouver("calidades", data = arbol, columnas = columnas,
        col_specs = especificaciones, modo_seleccion = "fila", sortable = FALSE, searchable = FALSE,
        descargable = FALSE, page_size = .sin_paginas, tabla_fn = .tabla_base,
        etiquetas_fn = function(x) as.list(c(Calidad = "Kilos por calidad", PartMes = "Part. mes",
          PartAcum = "Part. acum.", .titulos_periodos(periodo()), .titulos_variacion)[x]),
        footer = "Seleccione un grupo para ver sus calidades exactas, también en la gráfica.")
      shiny::observeEvent(tabla$seleccion(), {
        fila <- tabla$seleccion()$fila
        tabla$limpiar()
        if (fila$Tipo == "Grupo") abiertos(.alternar(abiertos(), fila$Id))
      })
      output$grafica_calidades <- racafeShiny::racafeRenderPlotly({
        # Un grupo abierto se reemplaza por sus calidades
        x <- arbol()[(arbol()$Tipo == "Grupo" & !arbol()$Id %in% abiertos()) | arbol()$Tipo == "Calidad", ]
        names(x)[names(x) == "Id"] <- "Concepto"
        .grafica_distribucion(x, .titulos_periodos(periodo()), identity)
      })
    }

    ## Cajas ----
    del_anho <- shiny::reactive(meses()[meses()$Mes != "ACUMULADO" & is.finite(meses()$Valor), ])
    extremo <- function(cual) {
      if (!nrow(del_anho())) return(list(valor = "\u2014", nota = ""))
      i <- cual(del_anho()$Valor)
      list(valor = .formatear(del_anho()$Valor[i], formato), nota = del_anho()$Mes[i])
    }
    principal <- shiny::reactive({
      if (!is.null(indicador$calidades)) {
        seco <- calidades()$Grupo == "PERGAMINO SECO"
        kilos <- sum(calidades()$Acum[seco])
        return(list(valor = .porcentaje(.dividir(kilos, sum(calidades()$Acum))),
                    nota = paste("Kilos:", .formatear(kilos, "coma"))))
      }
      if (is.null(desglose)) return(NULL)
      x <- desglose()
      total <- x$Acum[x$Concepto == "TOTAL"]
      x <- x[x$Concepto != "TOTAL", ]
      i <- which.max(x$Acum)
      if (!length(i) || !x$Acum[i] > 0) return(list(valor = "\u2014", nota = "Sin registros en el año"))
      list(valor = .porcentaje(.dividir(x$Acum[i], total)), nota = x$Concepto[i])
    })
    .cajas_server(names(.cajas_indicador(indicador)), shiny::reactive({
      if (!any(is.finite(c(meses()$Valor, meses()$Anterior)))) return(NULL)
      x <- valores()
      c(list(mes = .formatear(x[["Mes"]], formato), acumulado = .formatear(x[["Acum"]], formato),
             promedio = .formatear(x[["Acum"]] / as.integer(format(periodo()$mes, "%m")), formato),
             mayor = extremo(which.max)$valor, menor = extremo(which.min)$valor, principal = principal()$valor),
        if (!is.null(meses()$Cumplimiento)) list(comparado = .porcentaje(utils::tail(meses()$Cumplimiento, 1))))
    }), shiny::reactive({
      x <- valores()
      anterior <- function(corte) {
        cambio <- .cambio(x[[corte]], x[[paste0(corte, "Ant")]], formato)
        .con_cambio(paste0(titulos()[[paste0(corte, "Ant")]], ": ",
                           .formatear(x[[paste0(corte, "Ant")]], formato)), cambio, formato, indicador$bueno)
      }
      list(mes = anterior("Mes"), acumulado = anterior("Acum"), promedio = "Acumulado sobre los meses del año",
           mayor = extremo(which.max)$nota, menor = extremo(which.min)$nota, principal = principal()$nota,
           comparado = if (!is.null(meses()$Cumplimiento)) paste0(indicador$comparar$nombre, ": ", .formatear(
             utils::tail(meses()$Comparado, 1), formato)))
    }))

    ## Descarga: valores en pesos ----
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo(indicador$archivo, sucursal),
      content = function(file) {
        periodos <- function(datos, medida = NULL) {
          columnas <- titulos()
          datos$Concepto <- sub("MILES DE ", "", datos$Concepto, fixed = TRUE)
          stats::setNames(datos[c("Concepto", names(columnas))],
                          c("Concepto", paste0(columnas, if (!is.null(medida)) sprintf(" (%s)", medida))))
        }
        nombres <- names(indicador$partes)
        hojas <- c(
          list(Calidades = if (!is.null(indicador$calidades) && !is.null(calidades())) stats::setNames(
                 calidades()[c("Grupo", "Calidad", names(.titulos_periodos(periodo())))],
                 c("Grupo", "Calidad", paste(.titulos_periodos(periodo()), "(Kilos)"))),
               Composicion = if (!is.null(desglose)) periodos(desglose(), .medida_excel(indicador))),
          stats::setNames(lapply(adicionales, function(x) periodos(x())), names(indicador$adicional$tablas)),
          stats::setNames(lapply(indicador$partes, .hoja_meses, periodo()),
                          if (is.null(nombres)) "Meses" else paste("Meses", nombres)),
          list(Nota = .nota_excel(periodo(), sucursal, indicador$metodologia)))
        .guardar_excel(Filter(Negate(is.null), hojas), file, decimales = names(indicador$adicional$tablas))
      })
  })
}
