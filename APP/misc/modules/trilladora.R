# Vista de una trilladora: cajas con el periodo elegido, el año anterior y su detalle ----
# Los valores salen de las tablas del Consolidado, así que siempre coinciden con su columna

## Una sucursal solo ve los puntos de compra que tiene
.tiene_puntos <- function(sucursal) any(costos_puntos$Sucursal == sucursal) || length(.puntos_trilladora(sucursal)) > 0

# Indicadores ----
## Cada uno trae el título y el icono de su caja, su valor en un periodo y lo que necesita su detalle.
## `bueno`: 1 si subir es favorable, -1 si es desfavorable y 0 si no se califica
.indicadores_trilladora <- function(sucursal) {
  tablas <- .tablas_consolidado
  buscar <- function(tabla, concepto, p) {
    Find(function(x) x$concepto == concepto, .filas_sucursal(tabla, p, sucursal))
  }
  indicador <- function(titulo, icono, tabla, concepto = "TOTAL", formato = "coma", unidad = "", bueno = 1,
                        sumable = TRUE, fuente = NULL, notas = NULL, abre = "indicador", ...) {
    list(titulo = titulo, icono = icono, formato = formato, unidad = unidad, bueno = bueno, sumable = sumable,
         unidad_excel = if (startsWith(formato, "miles")) "$COP" else unidad, notas = notas, abre = abre,
         valor = function(p) buscar(tabla, concepto, p)$valor, color = function(p) buscar(tabla, concepto, p)$color,
         archivo = gsub(" ", "", stringr::str_to_title(.clave(titulo))),
         metodologia = if (!is.null(fuente)) .fuentes[[fuente]], ...)
  }
  de <- function(tabla, concepto, p) buscar(tablas[[tabla]], concepto, p)
  # Texto de una nota con el valor y, si la fila lo trae, su color
  nota <- function(rotulo, fila) {
    shiny::tagList(paste0(rotulo, ": "), .resaltar(shiny::tags$b(.formatear(fila$valor, fila$formato)),
                                                   if (is.null(fila$color)) "inherit" else fila$color))
  }
  comparar <- function(nombre, valor, cumplimiento = TRUE) {
    list(nombre = nombre, valor = valor, cumplimiento = cumplimiento)
  }
  por_producto <- list(agrupar = .grupos_producto)
  con_producto <- function(tabla, ...) do.call(indicador, c(list(...), list(tabla = tablas[[tabla]], fuente = tabla,
                                                                         desglose = tablas[[tabla]]), por_producto))
  miles <- "Miles de $COP"
  variables <- function(leer, periodo) {
    x <- leer(costos_variables[costos_variables$Item %in% c("ENERGÍA ELÉCTRICA", "MOVILIZACIONES"), ])
    .filas_detalle(x, "Item", c("ENERGÍA ELÉCTRICA", "MOVILIZACIONES"), "miles")
  }
  cortes_saco <- function(leer, periodo) {
    x <- leer(cortes)
    sacos <- .valores(x, "Sacos")
    list(.fila("SACOS CORTADOS", sacos), .fila("RESULTADO (MILES DE $COP)", .valores(x), "miles"),
         .fila("RESULTADO POR SACO ($COP)", .dividir(.valores(x), sacos), "dinero"))
  }
  talento <- function(titulo, icono, concepto, ...) {
    indicador(titulo, icono, tablas$talento, concepto, fuente = "talento", ...)
  }
  meta_unica <- function(valor) comparar("Meta", function(p) valor, cumplimiento = FALSE)

  list(
    compras = indicador("Compras (kg)", "scale-balanced", tablas$compras, "COMPRAS REALIZADAS", unidad = "Kilos",
      fuente = "compras", calidades = compras,
      comparar = comparar("Presupuesto", function(p) de("compras", "PRESUPUESTO DE COMPRAS", p)$valor),
      notas = function(p) list(nota("Presupuesto", de("compras", "PRESUPUESTO DE COMPRAS", p)),
                               nota("Cumplimiento", de("compras", "% DE CUMPLIMIENTO", p)))),
    entradas = indicador("Entradas (kg)", "truck-ramp-box", tablas$entradas, unidad = "Kilos", fuente = "entradas",
      calidades = entradas),
    proveedores = indicador("Proveedores", "users", tablas$proveedores, "NÚMERO DE PROVEEDORES", bueno = 0,
      fuente = "proveedores", abre = "proveedores",
      notas = function(p) list(nota("Pareto", de("proveedores", "PROVEEDORES PARETO", p)),
                               nota("Score ponderado", de("proveedores", "SCORE PONDERADO", p)))),
    procedencia = indicador("Municipios de procedencia", "location-dot", tablas$procedencia, "NÚMERO DE MUNICIPIOS",
      bueno = 0, fuente = "procedencia", abre = "procedencia",
      notas = function(p) list(nota("Pareto", de("procedencia", "MUNICIPIOS PARETO", p)))),
    produccion = con_producto("produccion", "Producción (sacos de 70 kg)", "industry", unidad = "Sacos"),
    despachos = con_producto("despachos", "Despachos (sacos de 70 kg)", "truck", unidad = "Sacos",
      comparar = comparar("Meta", function(p) de("meta_despachos", "META DE DESPACHOS (SACOS)", p)$valor),
      notas = function(p) list(nota("Meta", de("meta_despachos", "META DE DESPACHOS (SACOS)", p)),
                               nota("Cumplimiento", de("meta_despachos", "% DE CUMPLIMIENTO", p)))),
    superiores = indicador("Preparaciones superiores", "award", tablas$superiores,
      "% PREPARACIONES SUPERIORES / TOTAL EXCELSOS", "porcentaje", fuente = "superiores", abre = "superiores",
      notas = function(p) list(paste("Meta:", .porcentaje(meta_superiores)))),
    oportunidad = indicador("Oportunidad logística", "clock", tablas$oportunidad, "OPORTUNIDAD LOGÍSTICA", "porcentaje",
      sumable = FALSE, fuente = "oportunidad", comparar = meta_unica(.meta_oportunidad),
      notas = function(p) list(paste("Meta:", .porcentaje(.meta_oportunidad)))),
    rechazos = con_producto("rechazos", "Rechazos (sacos de 70 kg)", "ban", unidad = "Sacos", bueno = -1,
      notas = function(p) list(nota("Sobre despachos", de("rechazos_ind", "% DE RECHAZOS SOBRE DESPACHOS", p)),
                               paste("Meta: hasta", .porcentaje(.meta_rechazos[["meta"]])))),
    reclamos = con_producto("reclamos", "Reclamos (sacos de 70 kg)", "comment-dots", unidad = "Sacos", bueno = -1,
      notas = function(p) list(nota("Sobre despachos", de("reclamos_ind", "% DE RECLAMOS SOBRE DESPACHOS", p)))),
    ingresos = con_producto("ingresos", "Ingreso estándar", "money-bill-wave", formato = "miles", unidad = miles),
    costos_fijos = indicador("Costos fijos", "building", tablas$costos_fijos, formato = "miles", bueno = -1,
      fuente = "costos_fijos", abre = "costos_fijos",
      notas = function(p) list(nota("Ejecución del presupuesto", de("costos_fijos_ind", "% DE CUMPLIMIENTO", p)))),
    costos_variables = indicador("Costos variables", "bolt", variables, formato = "miles", unidad = miles, bueno = -1,
      fuente = "costos_variables", desglose = variables, agrupar = identity,
      adicional = list(titulo = "Energía y movilización por saco", tabla = function(leer, periodo) {
        c(tablas$energia(leer, periodo), tablas$movilizacion(leer, periodo))
      }),
      notas = function(p) list(
        shiny::tagList(nota("KW por saco", de("energia", "KW POR SACO", p)), sprintf(" (meta: %s)", .formatear(
          .meta_saco("KW POR SACO")[[sucursal]], "numero"))),
        shiny::tagList(nota("Movilización por saco", de("movilizacion", "COSTO DE MOVILIZACIÓN POR SACO ($COP)", p)),
          sprintf(" (meta: %s)", .formatear(.meta_saco("COSTO DE MOVILIZACIÓN POR SACO")[[sucursal]], "dinero"))))),
    ut_operacional = indicador("Utilidad operacional", "gears", tablas$ut_operacional, formato = "miles", abre = NULL,
      notas = function(p) list("Ingresos \u2212 costos fijos \u2212 costos variables")),
    otros_ingresos = indicador("Otros ingresos", "circle-plus", tablas$otros_ingresos, formato = "miles",
      unidad = miles, fuente = "otros_ingresos"),
    otros_costos = indicador("Otros costos", "circle-minus", tablas$otros_costos, formato = "miles", unidad = miles,
      bueno = -1, fuente = "otros_costos", desglose = tablas$otros_costos, agrupar = identity),
    puntos_compra = if (.tiene_puntos(sucursal)) indicador("Costos de puntos de compra", "store", tablas$puntos_compra,
      formato = "miles", bueno = -1, fuente = "puntos_compra", abre = "puntos_compra"),
    ut_antes_corte = indicador("Utilidad antes del corte", "scissors", tablas$ut_antes_corte, formato = "miles",
      abre = NULL, notas = function(p) list(paste0("Operacional + otros ingresos \u2212 otros costos",
                                                   if (.tiene_puntos(sucursal)) " \u2212 puntos de compra"))),
    cortes = indicador("Cortes de trilla", "filter", tablas$cortes, formato = "miles", unidad = miles,
      fuente = "cortes", adicional = list(titulo = "Resultado por saco", tabla = cortes_saco)),
    ut_neta = indicador("Utilidad neta", "chart-line", tablas$ut_neta, formato = "miles", abre = "ut_neta",
      notas = function(p) list("Utilidad antes del corte + cortes de trilla")),
    personal = talento("Personal", "users", "PLANTA DE PERSONAL TOTAL", unidad = "Empleados", bueno = 0,
      sumable = FALSE),
    horas = talento("Horas extras", "business-time", "HORAS EXTRAS", unidad = "Horas", bueno = -1),
    empleados_horas = talento("Empleados con horas extras", "user-clock", "HORAS EXTRAS - CANTIDAD EMPLEADOS",
      unidad = "Empleados", bueno = -1),
    costo_horas = talento("Costo de horas extras (miles de $COP)", "coins", "COSTO DE HORAS EXTRAS (MILES DE $COP)",
      formato = "miles", unidad = miles, bueno = -1),
    accidentes = talento("Accidentes", "kit-medical", "NÚMERO DE ACCIDENTES", unidad = "Accidentes", bueno = -1),
    ausencia = talento("Días de ausencia por accidentes", "calendar-xmark", "CANTIDAD EN DÍAS DE AUSENCIA - ACCIDENTES",
      unidad = "Días", bueno = -1))
}

## Orden de la vista: cada vector es una fila de cajas
.filas_trilladora <- list(
  operativa = list(c("compras", "entradas", "proveedores", "procedencia"),
                   c("produccion", "despachos", "superiores", "oportunidad"), c("rechazos", "reclamos")),
  financiera = list(c("ingresos", "costos_fijos", "costos_variables", "ut_operacional"),
                    c("otros_ingresos", "otros_costos", "puntos_compra", "ut_antes_corte"), c("cortes", "ut_neta")),
  otros = list(c("personal", "horas", "empleados_horas"), c("costo_horas", "accidentes", "ausencia")))
.secciones_trilladora <- c(operativa = "Información operativa", financiera = "Información financiera (miles de $COP)",
                           puntos = "Puntos de compra", otros = "Otros indicadores")

# Último cierre disponible ----
## No depende del mes de análisis. Cada concepto trae su valor, su formato y si va en la caja
.cierres <- list(
  existencias = list(titulo = "Existencias de pergamino (sacos de 70 kg)", icono = "warehouse",
    datos = function() existencias, conceptos = function(x) {
      total <- x$PergaminoSeco + x$PergaminoEspecial
      list("TOTAL" = list(total, "coma"), "PERGAMINO SECO" = list(x$PergaminoSeco, "coma"),
           "PERGAMINO ESPECIAL" = list(x$PergaminoEspecial, "coma"),
           "% PERGAMINO SECO" = list(.dividir(x$PergaminoSeco, total), "porcentaje"),
           "TOTAL EN KILOS" = list(70 * total, "coma"))
    }),
  sin_negociar = list(titulo = "Café sin negociar (kg)", icono = "handshake", datos = function() existencias,
    conceptos = function(x) {
      list("TOTAL" = list(x$CsnTotal, "coma"), "CON ANTICIPO" = list(x$CsnConAnticipo, "coma"),
           "SIN ANTICIPO" = list(x$CsnSinAnticipo, "coma"),
           "SALDO DE ANTICIPOS (MILES DE $COP)" = list(x$CsnSaldoAnticipos, "miles"),
           "% CON ANTICIPO" = list(.dividir(x$CsnConAnticipo, x$CsnTotal), "porcentaje"),
           "ANTICIPO POR KILO ($COP)" = list(.dividir(x$CsnSaldoAnticipos, x$CsnConAnticipo), "dinero"))
    }),
  ofertas = list(titulo = "Ofertas pendientes (kg)", icono = "file-signature", datos = function() ofertas,
    conceptos = function(x) {
      list("TOTAL" = list(x$Kilos, "coma"), "DE MÁS DE 30 DÍAS" = list(x$KilosMas30Dias, "coma"),
           "HASTA 30 DÍAS" = list(x$Kilos - x$KilosMas30Dias, "coma"),
           "SALDO DE ANTICIPOS (MILES DE $COP)" = list(x$SaldoAnticipos, "miles"),
           "% DE MÁS DE 30 DÍAS" = list(.dividir(x$KilosMas30Dias, x$Kilos), "porcentaje"))
    }))

.fecha_cierre <- function(datos) {
  fecha <- max(datos$Fecha)
  paste(as.integer(format(fecha, "%d")), "de", meses_es[as.integer(format(fecha, "%m"))], "de", format(fecha, "%Y"))
}

## Sin registro en el cierre no se sabe si es cero: queda en NA
.tabla_cierre <- function(cierre, sucursal) {
  datos <- cierre$datos()
  conceptos <- cierre$conceptos(datos[match(sucursal, datos$Sucursal), ])
  valor <- vapply(conceptos, function(x) as.numeric(x[[1]]), 0)
  data.frame(Concepto = names(conceptos), Valor = unname(valor), Texto = unname(mapply(
    .formatear, valor, vapply(conceptos, `[[`, "", 2))))
}

.cierre_ui <- function(id, cierre, sucursal) {
  tabla <- .tabla_cierre(cierre, sucursal)[c("Concepto", "Texto")]
  names(tabla)[2] <- paste("Al", .fecha_cierre(cierre$datos()))
  shiny::tagList(
    racafeForms::racafeActionBar(left = .nota(.fuentes$cierre),
      right = racafeForms::racafeButtonDownload("excel", NULL, icon = "circle-down", variant = "ghost", size = "md",
                                                ns = shiny::NS(id))),
    .tabla_base(tabla, width = "100%"))
}

.cierre_server <- function(id, cierre, sucursal, archivo) {
  shiny::moduleServer(id, function(input, output, session) {
    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo(archivo, sucursal),
      content = function(file) {
        tabla <- .tabla_cierre(cierre, sucursal)[c("Concepto", "Valor")]
        tabla$Concepto <- sub("MILES DE ", "", tabla$Concepto, fixed = TRUE)
        .guardar_excel(list(Cierre = tabla, Nota = data.frame(Nota = c(paste("Sucursal:", sucursal), paste(
          "Cierre:", .fecha_cierre(cierre$datos())), .fuentes$cierre))), file, decimales = "Cierre")
      })
  })
}

# UI ----
## La ayuda ocupa el ancho de su caja, para que no se corte en la última columna
.ayuda_caja <- function(fuente) {
  ayuda <- .ayuda("Origen de los datos", fuente)
  htmltools::attachDependencies(append = TRUE, value = htmltools::findDependencies(ayuda),
    htmltools::tagQuery(ayuda)$addAttrs(style = "position:static;")$
      find(".rf-help-panel")$addAttrs(style = "top:auto;left:0;right:0;width:auto;")$allTags())
}

.caja_ui <- function(ns, clave, titulo, icono, ancho = 3, con_detalle = TRUE, fuente = NULL) {
  # El nombre va en una etiqueta para que interactions.js no cambie sus mayúsculas
  nombre <- shiny::tagList(shiny::span(titulo), if (length(fuente)) .ayuda_caja(fuente))
  shiny::column(12, class = paste0("col-md-6 mb-3 col-lg-", ancho),
    racafeModulos::cajaValor_ui(ns(clave), icono = icono, texto = nombre, mostrar_boton = con_detalle,
      label_boton = NULL, icono_boton = "magnifying-glass-chart", button_size = "icon",
      tooltip = paste("Ver detalle de", titulo), detalle = shiny::uiOutput(ns(paste0(clave, "_comparacion"))),
      footer = shiny::uiOutput(ns(paste0(clave, "_notas")))))
}

.trilladora_ui <- function(id) {
  ns <- shiny::NS(id)
  sucursal <- toupper(.secciones[[id]])
  indicadores <- .indicadores_trilladora(sucursal)
  puntos <- .puntos_trilladora(sucursal)
  filas <- function(seccion) lapply(.filas_trilladora[[seccion]], function(claves) {
    claves <- intersect(claves, names(Filter(Negate(is.null), indicadores)))
    shiny::fluidRow(lapply(claves, function(clave) {
      x <- indicadores[[clave]]
      .caja_ui(ns, clave, x$titulo, x$icono, if (seccion == "otros") 4 else 3, !is.null(x$abre), x$metodologia)
    }))
  })
  seccion <- function(nombre, ...) {
    titulo <- .secciones_trilladora[[nombre]]
    racafeShiny::racafeCollapsible(ns(nombre), titulo, open = TRUE, ..., header = shiny::h5(class = "mb-0", titulo))
  }
  subtitulo <- function(...) shiny::h6(class = "mt-2 mb-2 font-weight-bold", shiny::span(...))
  shiny::tags$main(class = "template-main",
    shiny::tagAppendAttributes(class = "mb-3", racafeForms::racafeActionBar(
      left = shiny::div(shiny::h1(class = "mb-1", paste("Indicadores de gestión de", .secciones[[id]])),
                        shiny::div(class = "text-muted", shiny::textOutput(ns("periodo_titulo"), inline = TRUE))),
      right = shiny::tagList(
        .botones(ns("periodo"), c("Acumulado", "Mensual")),
        racafeForms::racafeButton("plegar", "Expandir / Contraer todo", variant = "secondary", ns = ns)))),
    seccion("operativa", filas("operativa")),
    seccion("financiera", filas("financiera")),
    if (length(puntos)) seccion("puntos",
      racafeForms::racafePanel("Cómo se calcula la utilidad", .nota(.metodologia_punto)),
      lapply(seq_along(puntos), function(i) shiny::tagList(
        subtitulo(puntos[i]),
        shiny::fluidRow(
          .caja_ui(ns, paste0("punto", i, "_sacos"), "Sacos de 70 kg", "scale-balanced"),
          .caja_ui(ns, paste0("punto", i, "_ingresos"), "Ingresos (miles de $COP)", "coins"),
          .caja_ui(ns, paste0("punto", i, "_costos"), "Costos (miles de $COP)", "receipt"),
          .caja_ui(ns, paste0("punto", i, "_utilidad"), "Utilidad (miles de $COP)", "chart-line"))))),
    seccion("otros", subtitulo("Talento humano"), filas("otros"),
      subtitulo("Último cierre disponible"),
      shiny::fluidRow(lapply(names(.cierres), function(x) {
        .caja_ui(ns, x, .cierres[[x]]$titulo, .cierres[[x]]$icono, 4, fuente = .fuentes$cierre)
      }))))
}

# Server ----
.trilladora_server <- function(id, mes) {
  # Siempre la sucursal de la vista, sin importar lo que envíe el navegador
  sucursal <- toupper(.secciones[[id]])
  indicadores <- Filter(Negate(is.null), .indicadores_trilladora(sucursal))
  shiny::moduleServer(id, function(input, output, session) {
    periodo <- shiny::reactive(.definir_periodo(mes(), shiny::req(input$periodo) == "Acumulado"))
    ## El otro corte: con el acumulado se muestra también el mes, y al contrario
    otro <- shiny::reactive(.definir_periodo(periodo()$mes, !periodo()$acumulado))
    output$periodo_titulo <- shiny::renderText(periodo()$titulo)

    shiny::observeEvent(input$plegar, {
      secciones <- setdiff(names(.secciones_trilladora), if (!length(.puntos_trilladora(sucursal))) "puntos")
      abrir <- !any(vapply(secciones, function(x) isTRUE(input[[x]]), NA))
      for (seccion in secciones) racafeShiny::racafeUpdateCollapsible(session, seccion, abrir)
    })

    ## Cajas ----
    corto <- function(p) paste0(if (p$acumulado) "Acum. ", .mes_corto(p$mes))
    comparar <- function(valor, p, formato, bueno) {
      anterior <- .definir_periodo(p$hasta_ant, p$acumulado)
      cambio <- .cambio(valor(p), valor(anterior), formato)
      color <- if (!is.finite(cambio) || cambio == 0) "#6C757D" else .color_signo(cambio * bueno)
      flecha <- if (is.finite(cambio) && cambio != 0) if (cambio > 0) "\u25b2 " else "\u25bc "
      list(anterior = paste0(corto(anterior), ": ", .formatear(valor(anterior), formato)),
           cambio = if (is.finite(cambio)) .resaltar(shiny::tags$b(paste0(flecha, .texto_cambio(cambio, formato))),
                                                     if (bueno == 0) "#6C757D" else color))
    }
    caja <- function(clave, valor, formato, bueno, color, notas, abrir = NULL) {
      control <- racafeModulos::cajaValor_server(clave, shiny::reactive(valor(periodo())), formato = formato,
        formatear = function(x) {
          tono <- color(periodo())
          .resaltar(.formatear(x, formato), if (is.null(tono)) "#212529" else tono)
        })
      output[[paste0(clave, "_comparacion")]] <- racafeShiny::racafeRenderUI({
        x <- comparar(valor, periodo(), formato, bueno)
        y <- comparar(valor, otro(), formato, bueno)
        shiny::tagList(
          shiny::div(x$cambio, " ", x$anterior),
          shiny::div(class = "mt-1", paste0(corto(otro()), ": "), shiny::tags$b(.formatear(valor(otro()), formato))),
          shiny::div(y$cambio, " ", y$anterior))
      })
      output[[paste0(clave, "_notas")]] <- racafeShiny::racafeRenderUI(
        if (!is.null(notas)) lapply(notas(periodo()), shiny::div))
      if (!is.null(abrir)) shiny::observeEvent(control$click_detalle(), abrir(), ignoreInit = TRUE)
    }
    mostrar <- function(titulo, contenido) {
      shiny::showModal(racafeForms::racafeModalDetail(title = titulo, contenido, size = "ventana", easy_close = TRUE,
                                                      footer = racafeForms::racafeModalFooter()))
    }

    ## Los detalles del Consolidado, con la sucursal de la vista. En los costos se elige el rubro ----
    rubros <- function(costos) sort(unique(.sin_clasificar(costos$Grupo[costos$Sucursal == sucursal])))
    compartidos <- list(
      proveedores = list(.proveedores_ui, .proveedores_server, "proveedores"),
      procedencia = list(.procedencia_ui, .procedencia_server, "procedencia"),
      superiores = list(.superiores_ui, .superiores_server, "preparaciones superiores"),
      costos_fijos = list(function(id) .costos_ui(id, TRUE, rubros(costos_fijos)),
        function(...) .costos_server(..., costos = costos_fijos, por_rubro = TRUE), "costos fijos (miles de $COP)"),
      puntos_compra = list(function(id) .costos_ui(id, FALSE, rubros(costos_puntos)),
        function(...) .costos_server(..., costos = costos_puntos, por_rubro = TRUE),
        "costos de puntos de compra (miles de $COP)"),
      ut_neta = list(.utilidad_neta_ui, .utilidad_neta_server, "utilidad neta (miles de $COP)"))

    lapply(names(indicadores), function(clave) {
      x <- indicadores[[clave]]
      id_detalle <- paste0("detalle_", clave)
      abrir <- if (!is.null(x$abre) && x$abre == "indicador") {
        apertura <- shiny::reactiveVal(0)
        .indicador_server(id_detalle, x, sucursal, periodo, apertura)
        nombre <- paste0(tolower(substr(x$titulo, 1, 1)), substring(x$titulo, 2),
                         if (x$unidad == "Miles de $COP" && !grepl("$COP", x$titulo, fixed = TRUE)) " (miles de $COP)")
        function() {
          apertura(apertura() + 1)
          mostrar(.titulo_detalle(nombre, periodo(), sucursal), .indicador_ui(session$ns(id_detalle), x))
        }
      } else if (!is.null(x$abre)) {
        detalle <- compartidos[[x$abre]]
        universo <- shiny::reactiveVal(NULL)
        detalle[[2]](id_detalle, universo, periodo)
        function() {
          universo(list(rubro = "TOTAL", sucursal = sucursal, apertura = sum(universo()$apertura, 1)))
          mostrar(.titulo_detalle(detalle[[3]], periodo(), sucursal), detalle[[1]](session$ns(id_detalle)))
        }
      }
      caja(clave, x$valor, x$formato, x$bueno, x$color, x$notas, abrir)
    })

    ## Puntos de compra: cuatro cajas por punto que abren el mismo detalle en su pestaña ----
    puntos <- .puntos_trilladora(sucursal)
    lapply(seq_along(puntos), function(i) {
      id_detalle <- paste0("detalle_punto", i)
      .punto_server(id_detalle, sucursal, puntos[i], periodo)
      pestanas <- c(Sacos = "calculo", Ingresos = "ingresos", Costos = "costos", Utilidad = "calculo")
      por_saco <- c(Ingresos = "IngresoSaco", Costos = "CostoSaco", Utilidad = "UtilidadSaco")
      lapply(names(pestanas), function(campo) {
        valor <- function(p, x = campo) .resultado_punto(sucursal, puntos[i], p)[[x]]
        caja(paste0("punto", i, "_", tolower(campo)), valor, if (campo == "Sacos") "coma" else "miles",
          if (campo == "Costos") -1 else 1, function(p) if (campo == "Utilidad") .color_signo(valor(p)),
          function(p) list(if (campo == "Sacos") paste("Kilos recibidos:", .formatear(valor(p, "Kilos"), "coma")) else
            paste("Por saco:", .formatear(valor(p, por_saco[[campo]]), "dinero"))),
          function() mostrar(.titulo_detalle("la utilidad del punto de compra", periodo(), puntos[i], sucursal),
                             .punto_ui(session$ns(id_detalle), pestanas[[campo]])))
      })
    })

    ## Último cierre ----
    lapply(names(.cierres), function(clave) {
      cierre <- .cierres[[clave]]
      tabla <- .tabla_cierre(cierre, sucursal)
      id_detalle <- paste0("detalle_", clave)
      .cierre_server(id_detalle, cierre, sucursal, paste0(toupper(substr(clave, 1, 1)), substring(clave, 2)))
      control <- racafeModulos::cajaValor_server(clave, shiny::reactive(tabla$Texto[1]), formato = "coma",
                                                 formatear = identity)
      output[[paste0(clave, "_comparacion")]] <- racafeShiny::racafeRenderUI(lapply(2:3, function(i) {
        shiny::div(paste0(stringr::str_to_sentence(tabla$Concepto[i]), ": "), shiny::tags$b(tabla$Texto[i]))
      }))
      output[[paste0(clave, "_notas")]] <- shiny::renderUI(paste("Al", .fecha_cierre(cierre$datos())))
      shiny::observeEvent(control$click_detalle(), ignoreInit = TRUE,
        mostrar(shiny::span(paste0("Detalle de ", tolower(cierre$titulo), " \u2013 ", sucursal)),
                .cierre_ui(session$ns(id_detalle), cierre, sucursal)))
    })
  })
}
