# Vista de una trilladora: cajas con el mes, el acumulado y su comparación con el año anterior ----
# Los valores salen de las tablas del Consolidado, así que siempre coinciden con su columna

## Una sucursal solo ve los puntos de compra que tiene
.tiene_puntos <- function(sucursal) any(costos_puntos$Sucursal == sucursal) || length(.puntos_trilladora(sucursal)) > 0

.corto_periodo <- function(p) paste0(if (p$acumulado) "Acum. ", .mes_corto(p$mes))
## En las cajas el periodo va sin abreviaturas
.largo_periodo <- function(p) {
  mes <- .definir_periodo(p$mes, FALSE)$titulo
  if (p$acumulado) paste("Acumulado a", tolower(mes)) else mes
}

# Indicadores ----
## Cada uno trae el título y el icono de su caja, su valor en un periodo y lo que necesita su detalle.
## `bueno`: 1 si subir es favorable, -1 si es desfavorable y 0 si no se califica.
## `notas` recibe los cuatro periodos: el mes y el acumulado del año y del anterior
.indicadores_trilladora <- function(sucursal) {
  tablas <- .tablas_consolidado
  buscar <- function(tabla, concepto, p) {
    Find(function(x) x$concepto == concepto, .filas_sucursal(tabla, p, sucursal))
  }
  indicador <- function(titulo, icono, tabla, concepto = "TOTAL", formato = "coma", unidad = "", bueno = 1,
                        sumable = TRUE, fuente = NULL, notas = NULL, con_detalle = TRUE, partes = NULL, ...) {
    x <- list(titulo = titulo, icono = icono, formato = formato, unidad = unidad, bueno = bueno, sumable = sumable,
              notas = notas, con_detalle = con_detalle, valor = function(p) buscar(tabla, concepto, p)$valor,
              color = function(p) buscar(tabla, concepto, p)$color,
              archivo = gsub(" ", "", stringr::str_to_title(.clave(titulo))),
              metodologia = if (!is.null(fuente)) .fuentes[[fuente]], ...)
    # Sin partes, el mes a mes es el del mismo indicador
    x$partes <- if (is.null(partes)) list(x) else partes
    x
  }
  de <- function(tabla, concepto, p) buscar(tablas[[tabla]], concepto, p)
  # Valor de una fila del Consolidado con su color, si lo trae
  dato <- function(fila) {
    .resaltar(shiny::tags$b(.formatear(fila$valor, fila$formato)), if (is.null(fila$color)) "inherit" else fila$color)
  }
  # Una línea por periodo con el valor que se compara y su cumplimiento
  contra <- function(rotulo, tabla, concepto, periodos) lapply(unname(periodos), function(p) {
    periodo <- tolower(.largo_periodo(p))
    shiny::tagList(paste0(rotulo, if (p$acumulado) " del " else " de ", periodo, ": "),
                   shiny::tags$b(.formatear(de(tabla, concepto, p)$valor, "coma")), " (",
                   dato(de(tabla, "% DE CUMPLIMIENTO", p)), ")")
  })
  # Una línea con el mes y el acumulado
  ambos <- function(rotulo, tabla, concepto, q, final = NULL) {
    list(shiny::tagList(paste0(rotulo, ": "), dato(de(tabla, concepto, q$Mes)), "; acumulado ",
                        dato(de(tabla, concepto, q$Acum)), final))
  }
  comparar <- function(nombre, valor, cumplimiento = TRUE) {
    list(nombre = nombre, valor = valor, cumplimiento = cumplimiento)
  }
  con_producto <- function(tabla, ...) indicador(..., tabla = tablas[[tabla]], fuente = tabla,
                                                 desglose = tablas[[tabla]], agrupar = .grupos_producto)
  miles <- "Miles de $COP"
  variables <- function(leer, periodo) {
    x <- leer(costos_variables[costos_variables$Item %in% c("ENERGÍA ELÉCTRICA", "MOVILIZACIONES"), ])
    .filas_detalle(x, "Item", c("ENERGÍA ELÉCTRICA", "MOVILIZACIONES"), "miles")
  }
  variable <- function(titulo, concepto) {
    indicador(titulo, "bolt", variables, concepto, formato = "miles", unidad = miles, bueno = -1)
  }
  meta_saco <- function(concepto, formato) sprintf(" (meta: %s)", .formatear(.meta_saco(concepto)[[sucursal]], formato))
  cortes_saco <- function(leer, periodo) {
    x <- leer(cortes)
    sacos <- .valores(x, "Sacos")
    list(.fila("SACOS CORTADOS", sacos), .fila("RESULTADO (MILES DE $COP)", .valores(x), "miles"),
         .fila("RESULTADO POR SACO ($COP)", .dividir(.valores(x), sacos), "dinero"))
  }
  talento <- function(titulo, icono, concepto, ...) {
    indicador(titulo, icono, tablas$talento, concepto, fuente = "talento", ...)
  }

  list(
    compras = indicador("Compras (kg)", "scale-balanced", tablas$compras, "COMPRAS REALIZADAS", unidad = "Kilos",
      fuente = "compras", calidades = compras,
      comparar = comparar("Presupuesto", function(p) de("compras", "PRESUPUESTO DE COMPRAS", p)$valor)),
    entradas = indicador("Entradas (kg)", "truck-ramp-box", tablas$entradas, unidad = "Kilos", fuente = "entradas",
      calidades = entradas),
    produccion = con_producto("produccion", "Producción (sacos de 70 kg)", "industry", unidad = "Sacos"),
    despachos = con_producto("despachos", "Despachos (sacos de 70 kg)", "truck", unidad = "Sacos",
      comparar = comparar("Meta", function(p) de("meta_despachos", "META DE DESPACHOS (SACOS)", p)$valor),
      notas = function(q) contra("Meta", "meta_despachos", "META DE DESPACHOS (SACOS)", q[c("Mes", "Acum")])),
    oportunidad = indicador("Oportunidad logística", "clock", tablas$oportunidad, "OPORTUNIDAD LOGÍSTICA", "porcentaje",
      sumable = FALSE, fuente = "oportunidad", comparar = comparar("Meta", function(p) .meta_oportunidad, FALSE)),
    rechazos = con_producto("rechazos", "Rechazos (sacos de 70 kg)", "ban", unidad = "Sacos", bueno = -1,
      notas = function(q) ambos("Sobre despachos", "rechazos_ind", "% DE RECHAZOS SOBRE DESPACHOS", q,
                                paste0(" (meta: hasta ", .porcentaje(.meta_rechazos[["meta"]]), ")"))),
    reclamos = con_producto("reclamos", "Reclamos (sacos de 70 kg)", "comment-dots", unidad = "Sacos", bueno = -1,
      notas = function(q) ambos("Sobre despachos", "reclamos_ind", "% DE RECLAMOS SOBRE DESPACHOS", q)),
    ingresos = con_producto("ingresos", "Ingreso estándar", "money-bill-wave", formato = "miles", unidad = miles),
    costos_fijos = indicador("Costos fijos", "building", tablas$costos_fijos, formato = "miles", bueno = -1,
      fuente = "costos_fijos",
      notas = function(q) ambos("Ejecución del presupuesto", "costos_fijos_ind", "% DE CUMPLIMIENTO", q)),
    costos_variables = indicador("Costos variables", "bolt", variables, formato = "miles", unidad = miles, bueno = -1,
      fuente = "costos_variables", desglose = variables, agrupar = identity,
      adicional = list(titulo = "Energía y movilización",
                       tablas = list("Energía" = tablas$energia, "Movilización" = tablas$movilizacion)),
      partes = list("Energía" = variable("Energía", "ENERGÍA ELÉCTRICA"),
                    "Movilización" = variable("Movilización", "MOVILIZACIONES")),
      notas = function(q) c(
        ambos("KW por saco", "energia", "KW POR SACO", q, meta_saco("KW POR SACO", "numero")),
        ambos("Movilización por saco", "movilizacion", "COSTO DE MOVILIZACIÓN POR SACO ($COP)", q,
              meta_saco("COSTO DE MOVILIZACIÓN POR SACO", "dinero")))),
    ut_operacional = indicador("Utilidad operacional", "gears", tablas$ut_operacional, formato = "miles",
      con_detalle = FALSE, notas = function(q) list("Ingresos \u2212 costos fijos \u2212 costos variables")),
    otros_ingresos = indicador("Otros ingresos", "circle-plus", tablas$otros_ingresos, formato = "miles",
      unidad = miles, fuente = "otros_ingresos"),
    otros_costos = indicador("Otros costos", "circle-minus", tablas$otros_costos, formato = "miles", unidad = miles,
      bueno = -1, fuente = "otros_costos", desglose = tablas$otros_costos, agrupar = identity),
    puntos_compra = if (.tiene_puntos(sucursal)) indicador("Costos de puntos de compra", "store", tablas$puntos_compra,
      formato = "miles", bueno = -1, fuente = "puntos_compra"),
    ut_antes_corte = indicador("Utilidad antes del corte", "scissors", tablas$ut_antes_corte, formato = "miles",
      con_detalle = FALSE, notas = function(q) list(paste0("Operacional + otros ingresos \u2212 otros costos",
                                                     if (.tiene_puntos(sucursal)) " \u2212 puntos de compra"))),
    cortes = indicador("Cortes de trilla", "filter", tablas$cortes, formato = "miles", unidad = miles,
      fuente = "cortes", adicional = list(titulo = "Resultado por saco", tablas = list("Cortes" = cortes_saco))),
    ut_neta = indicador("Utilidad neta", "chart-line", tablas$ut_neta, formato = "miles",
      notas = function(q) list("Utilidad antes del corte + cortes de trilla")),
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

## Orden de la vista: cada vector es una fila y NA deja el espacio de una caja
.filas_trilladora <- list(
  financiera = list(c("ingresos", "costos_fijos", "costos_variables", "ut_operacional"),
                    c("otros_ingresos", "otros_costos", "puntos_compra", "ut_antes_corte"),
                    c("cortes", NA, NA, "ut_neta")),
  otros = list(c("personal", "horas", "empleados_horas"), c("costo_horas", "accidentes", "ausencia")))
.secciones_trilladora <- c(operativa = "Información operativa", financiera = "Información financiera (miles de $COP)",
                           puntos = "Utilidad de los puntos de compra", otros = "Otros indicadores")

## Indicadores que van en tabla junto a su caja: concepto del Consolidado, rótulo y el detalle que abren.
## Las que traen `bueno` comparan con el año anterior dentro de la celda (ver .indicadores_trilladora)
.tablas_trilladora <- list(
  ejecucion = list(c("compras", "PRESUPUESTO DE COMPRAS", "Presupuesto", NA, bueno = 0),
                   c("compras", "% DE CUMPLIMIENTO", "Cumplimiento", NA, bueno = 1)),
  proveedores = list(
    c("proveedores", "NÚMERO DE PROVEEDORES", "Número de proveedores", "proveedores", bueno = 0),
    c("proveedores", "PROVEEDORES PARETO", "Proveedores Pareto", "proveedores", bueno = 0),
    c("proveedores", "SCORE PONDERADO", "Score de cumplimiento ponderado", "proveedores", bueno = 1)),
  procedencia = list(c("procedencia", "NÚMERO DE MUNICIPIOS", "Número de municipios", "procedencia", bueno = 0),
                     c("procedencia", "MUNICIPIOS PARETO", "Municipios Pareto", "procedencia", bueno = 0)),
  calidad = list(c("superiores", "% PREPARACIONES SUPERIORES / TOTAL EXCELSOS", "% PREPARACIONES SUPERIORES",
                   "superiores"),
                 c("oportunidad", "OPORTUNIDAD LOGÍSTICA", "% OPORTUNIDAD LOGÍSTICA", "oportunidad")))

## Variación entre paréntesis: tasa con un decimal o, si es un porcentaje, puntos con dos.
## El signo y el color salen de lo que se muestra, para no escribir -0.0%
.variacion_celda <- function(valor, anterior, formato, bueno) {
  puntos <- formato == "porcentaje"
  cambio <- round(100 * .cambio(valor, anterior, formato), if (puntos) 2 else 1)
  texto <- if (!is.finite(cambio)) "\u2014" else paste0(if (cambio > 0) "+",
    formatC(cambio + 0, format = "f", digits = if (puntos) 2 else 1, big.mark = ","), if (puntos) " pp" else "%")
  shiny::tags$span(style = paste0("font-size:0.85em;font-weight:400;margin-left:4px;color:",
                                  .color_cambio(cambio, bueno), ";"), paste0("(", texto, ")"))
}

## Un periodo sin presupuesto registrado no es un presupuesto de cero
.con_presupuesto <- function(sucursal, p) {
  x <- .en_periodo(ppto_compras[ppto_compras$Sucursal == sucursal, ], p$desde, p$hasta)
  any(!is.na(x$Presupuesto))
}

# Último cierre disponible ----
## No depende del mes de análisis
.cierres <- list(
  "Existencias de pergamino (sacos de 70 kg)" = function() list(datos = existencias, filas = c(
    "PERGAMINO ESPECIAL" = "PergaminoEspecial", "PERGAMINO SECO" = "PergaminoSeco", "TOTAL" = "Total")),
  "Café sin negociar" = function() list(datos = existencias, filas = c(
    "KILOS CON ANTICIPO" = "CsnConAnticipo", "KILOS SIN ANTICIPO" = "CsnSinAnticipo", "TOTAL DE KILOS" = "CsnTotal",
    "SALDO DE ANTICIPOS (MILES DE $COP)" = "CsnSaldoAnticipos")),
  "Ofertas pendientes" = function() list(datos = ofertas, filas = c(
    "KILOS EN OFERTAS" = "Kilos", "KILOS EN OFERTAS DE MÁS DE 30 DÍAS" = "KilosMas30Dias",
    "SALDO DE ANTICIPOS (MILES DE $COP)" = "SaldoAnticipos")))

.fecha_cierre <- function(datos) {
  fecha <- max(datos$Fecha)
  paste(as.integer(format(fecha, "%d")), "de", meses_es[as.integer(format(fecha, "%m"))], "de", format(fecha, "%Y"))
}

## Sin registro en el cierre no se sabe si es cero: queda en NA
.tabla_cierre <- function(cierre, sucursal) {
  x <- as.data.frame(cierre$datos)
  if ("PergaminoSeco" %in% names(x)) x$Total <- x$PergaminoSeco + x$PergaminoEspecial
  valor <- unlist(x[match(sucursal, x$Sucursal), cierre$filas])
  formato <- ifelse(grepl("Saldo", cierre$filas), "miles", "coma")
  data.frame(Concepto = names(cierre$filas), Valor = unname(mapply(.formatear, valor, formato)))
}

# UI ----
## La ayuda ocupa el ancho de su caja, para que no se corte en la última columna
.ayuda_caja <- function(fuente) {
  ayuda <- .ayuda("Origen de los datos", fuente)
  htmltools::attachDependencies(append = TRUE, value = htmltools::findDependencies(ayuda),
    htmltools::tagQuery(ayuda)$addAttrs(style = "position:static;")$
      find(".rf-help-panel")$addAttrs(style = "top:auto;left:0;right:0;width:auto;")$allTags())
}

## El nombre va en una etiqueta para que interactions.js no cambie sus mayúsculas
.titulo_caja <- function(titulo, fuente) {
  shiny::tagList(shiny::span(titulo), if (length(fuente)) .ayuda_caja(fuente))
}

.trilladora_ui <- function(id) {
  ns <- shiny::NS(id)
  sucursal <- toupper(.secciones[[id]])
  indicadores <- .indicadores_trilladora(sucursal)
  caja <- function(clave) {
    x <- indicadores[[clave]]
    racafeModulos::cajaValor_ui(ns(clave), icono = x$icono, texto = .titulo_caja(x$titulo, x$metodologia),
      mostrar_boton = x$con_detalle, label_boton = NULL, icono_boton = "magnifying-glass-chart", button_size = "icon",
      tooltip = paste("Ver detalle de", x$titulo), detalle = shiny::uiOutput(ns(paste0(clave, "_acumulado"))),
      footer = shiny::uiOutput(ns(paste0(clave, "_notas"))))
  }
  # Sin puntos de compra queda su espacio, para que las utilidades sigan en la última columna
  columna <- function(ancho, ...) {
    contenido <- list(...)
    shiny::column(12, class = paste0("col-md-6 col-lg-", ancho,
                                    if (length(contenido)) " mb-3" else " d-none d-lg-block"),
                  contenido)
  }
  filas <- function(seccion) lapply(.filas_trilladora[[seccion]], function(claves) {
    shiny::fluidRow(lapply(claves, function(clave) {
      if (is.na(clave) || is.null(indicadores[[clave]])) return(columna(3))
      columna(12 / length(claves), caja(clave))
    }))
  })
  tabla <- function(nombre, ...) {
    shiny::div(style = "overflow-x:auto;", shiny::h6(class = "font-weight-bold mb-2", ...),
               shiny::uiOutput(ns(paste0("tabla_", nombre, "-tabla"))))
  }
  con_icono <- function(icono, titulo, fuente) {
    shiny::tagList(shiny::icon(icono, class = "mr-2", style = "color:#DA291C;"), .titulo_caja(titulo, fuente))
  }
  seccion <- function(nombre, ..., ayuda = NULL) {
    titulo <- .secciones_trilladora[[nombre]]
    racafeShiny::racafeCollapsible(ns(nombre), titulo, open = TRUE, ...,
      header = shiny::h5(class = "mb-0", titulo, ayuda))
  }
  subtitulo <- function(...) shiny::h6(class = "mt-2 mb-2 font-weight-bold", ...)
  shiny::tags$main(class = "template-main",
    shiny::div(class = "mb-3", shiny::h1(class = "mb-1", paste("Indicadores de gestión de", .secciones[[id]])),
      shiny::div(class = "text-muted", shiny::textOutput(ns("periodo_titulo"), inline = TRUE))),
    seccion("operativa",
      # Dentro de un div, la caja conserva su altura y no se estira hasta la de las tablas
      shiny::fluidRow(
        columna(4, shiny::div(caja("compras")), shiny::div(class = "mt-3", tabla("ejecucion",
          con_icono("bullseye", "Ejecución presupuestal", c("Presupuesto: valor estimado de compras, en kilos.",
            "Cumplimiento: kilos comprados \u00f7 presupuesto.",
            "Entre paréntesis, la variación frente al mismo periodo del año anterior.",
            "La del cumplimiento va en puntos porcentuales (pp)."))))),
        columna(3, shiny::div(caja("entradas"))),
        columna(5,
          tabla("proveedores", con_icono("users", "Indicadores de proveedores", c(
            "Número de proveedores: los que entregaron café en el periodo.", .fuentes$proveedores))),
          shiny::hr(class = "my-2"),
          tabla("procedencia", con_icono("map-location-dot", "Indicadores de procedencia", c(
            "Número de municipios: los de origen del café recibido en el periodo.", .fuentes$procedencia))),
          .nota(paste("Entre paréntesis, la variación frente al mismo periodo del año anterior.",
                      "Seleccione un valor para ver su detalle.")))),
      shiny::fluidRow(columna(6, caja("produccion")), columna(6, caja("despachos")), columna(6),
        columna(6, tabla("calidad", .titulo_caja("Calidad y oportunidad de los despachos",
          c(.fuentes$superiores, paste("Oportunidad logística:", .fuentes$oportunidad)))))),
      shiny::fluidRow(columna(6, caja("rechazos")), columna(6, caja("reclamos")))),
    seccion("financiera", filas("financiera")),
    if (length(.puntos_trilladora(sucursal))) seccion("puntos",
      ayuda = .ayuda("Cómo se calcula la utilidad", .metodologia_punto),
      shiny::div(style = "overflow-x:auto;", shiny::uiOutput(ns("tabla_puntos-tabla")))),
    seccion("otros", subtitulo("Talento humano"), filas("otros"),
      subtitulo("Último cierre disponible", .ayuda("Origen de los datos", .fuentes$cierre)),
      shiny::fluidRow(lapply(names(.cierres), function(nombre) {
        cierre <- .cierres[[nombre]]()
        datos <- stats::setNames(.tabla_cierre(cierre, sucursal), c(" ", "Valor"))
        columna(4, shiny::h6(class = "font-weight-bold mb-0", shiny::span(nombre)),
          shiny::div(class = "text-muted small mb-2", paste("Fecha de consulta:", .fecha_cierre(cierre$datos))),
          .tabla_base(datos, width = "100%", font_size = 11, row_padding = 2))
      }))))
}

# Server ----
.trilladora_server <- function(id, mes) {
  # Siempre la sucursal de la vista, sin importar lo que envíe el navegador
  sucursal <- toupper(.secciones[[id]])
  indicadores <- Filter(Negate(is.null), .indicadores_trilladora(sucursal))
  shiny::moduleServer(id, function(input, output, session) {
    periodo <- shiny::reactive(.definir_periodo(mes(), FALSE))
    periodos <- shiny::reactive(.cuatro_periodos(periodo()))
    output$periodo_titulo <- shiny::renderText(periodo()$titulo)

    ## Detalles ----
    # Los que usan un solo periodo lo eligen dentro del detalle
    previo <- shiny::reactiveVal(FALSE)
    corte <- shiny::reactive(.definir_periodo(if (previo()) periodo()$hasta_ant else mes(),
                                              !identical(input$corte, "Mensual")))
    output$corte_titulo <- shiny::renderText(corte()$titulo)
    por_corte <- function(ui, elegido, anterior = FALSE) {
      previo(anterior)
      shiny::tagList(
        shiny::div(class = "mb-2", .botones(session$ns("corte"), c("Acumulado", "Mensual"), elegido)), ui)
    }
    titulo_corte <- function(...) {
      shiny::span(paste0("Detalle de ", ..., ", ", sucursal, ". "),
                  shiny::textOutput(session$ns("corte_titulo"), inline = TRUE))
    }

    valores_de <- function(costos, campo) sort(unique(.sin_clasificar(costos[[campo]][costos$Sucursal == sucursal])))
    compartidos <- list(
      proveedores = list("proveedores", .proveedores_ui, .proveedores_server),
      procedencia = list("procedencia", .procedencia_ui, .procedencia_server),
      superiores = list("preparaciones superiores", .superiores_ui, .superiores_server),
      costos_fijos = list("costos fijos (miles de $COP)",
        function(id) .costos_ui(id, TRUE, valores_de(costos_fijos, "Grupo")),
        function(...) .costos_server(..., costos = costos_fijos, por_rubro = TRUE)),
      puntos_compra = list("costos de puntos de compra (miles de $COP)",
        function(id) .costos_ui(id, FALSE, valores_de(costos_puntos, "Grupo"),
                                  valores_de(costos_puntos, "PuntoCompra")),
        function(...) .costos_server(..., costos = costos_puntos, por_rubro = TRUE)),
      ut_neta = list("utilidad neta (miles de $COP)", .utilidad_neta_ui, .utilidad_neta_server))

    # Cada detalle trae su título y su contenido; el contenido avisa a su server que se abrió
    detalles <- lapply(stats::setNames(nm = names(compartidos)), function(clave) {
      x <- compartidos[[clave]]
      universo <- shiny::reactiveVal(NULL)
      x[[3]](paste0("detalle_", clave), universo, corte)
      list(titulo = function() titulo_corte(x[[1]]), contenido = function(elegido = "Acumulado", ...) {
        universo(list(rubro = "TOTAL", sucursal = sucursal, apertura = sum(universo()$apertura, 1)))
        por_corte(x[[2]](session$ns(paste0("detalle_", clave))), elegido, ...)
      })
    })
    propios <- setdiff(names(Filter(function(x) x$con_detalle, indicadores)), names(compartidos))
    detalles <- c(detalles, lapply(stats::setNames(nm = propios), function(clave) {
      x <- indicadores[[clave]]
      apertura <- shiny::reactiveVal(0)
      .indicador_server(paste0("detalle_", clave), x, sucursal, periodo, apertura)
      nombre <- paste0(tolower(substr(x$titulo, 1, 1)), substring(x$titulo, 2),
                       if (x$unidad == "Miles de $COP" && !grepl("$COP", x$titulo, fixed = TRUE)) " (miles de $COP)")
      list(titulo = function() .titulo_detalle(nombre, periodo(), sucursal), contenido = function(...) {
        apertura(apertura() + 1)
        .indicador_ui(session$ns(paste0("detalle_", clave)), x)
      })
    }))

    ## Cajas: el mes arriba y el acumulado debajo, cada uno con el del año anterior ----
    negativo <- function(texto, valor) if (is.finite(valor) && valor < 0) .resaltar(texto, "#C0392B") else texto
    bloque <- function(x, q, corte) {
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
    cajas <- setdiff(names(indicadores), "oportunidad")
    lapply(cajas, function(clave) {
      x <- indicadores[[clave]]
      control <- racafeModulos::cajaValor_server(clave, shiny::reactive(clave), formato = "coma",
                                                 formatear = function(...) bloque(x, periodos(), "Mes"))
      output[[paste0(clave, "_acumulado")]] <- racafeShiny::racafeRenderUI(bloque(x, periodos(), "Acum"))
      output[[paste0(clave, "_notas")]] <- racafeShiny::racafeRenderUI(
        if (!is.null(x$notas)) lapply(x$notas(periodos()), shiny::div))
      if (x$con_detalle) shiny::observeEvent(control$click_detalle(), ignoreInit = TRUE, {
        shiny::showModal(racafeForms::racafeModalDetail(title = detalles[[clave]]$titulo(),
          detalles[[clave]]$contenido(), size = "ventana", easy_close = TRUE,
          footer = racafeForms::racafeModalFooter()))
      })
    })

    ## Tablas de indicadores: cada valor abre su detalle en el mes o en el acumulado ----
    elegido <- function(sel) if (startsWith(sel$col, "Mes")) "Mensual" else "Acumulado"
    notas <- c(paste("Meta de preparaciones superiores:", .porcentaje(meta_superiores)),
               paste("Meta de oportunidad logística:", .porcentaje(.meta_oportunidad)),
               "Seleccione un valor para ver su detalle.")
    # El valor del año lleva al lado su variación; por eso la celda se arma aquí y no en TablaVancouverCeldas,
    # que solo admite texto. Sin detalle, la celda no se puede seleccionar
    comparada <- function(nombre, filas, rotulos, valores, abre) {
      id <- paste0("tabla_", nombre)
      evento <- session$ns(paste0(id, "_celda"))
      columnas <- c("Mes", "Acum", "MesAnt", "AcumAnt")
      celda <- function(valor, indice, columna) {
        x <- valores()[[indice]]
        contenido <- shiny::tagList(valor, if (!endsWith(columna, "Ant")) .variacion_celda(x[[columna]]$valor,
          x[[paste0(columna, "Ant")]]$valor, x[[columna]]$formato, as.numeric(filas[[indice]][["bueno"]])))
        if (is.na(filas[[indice]][4])) return(shiny::span(style = "white-space:nowrap;", contenido))
        shiny::tags$button(type = "button", class = "btn btn-link crm-tabla-enlace",
          style = "padding:0;font:inherit;color:inherit;white-space:nowrap;",
          onclick = sprintf("Shiny.setInputValue('%s',{fila:%s,col:'%s'},{priority:'event'});", evento,
                            indice, columna),
          `aria-label` = paste(rotulos[indice], .titulos_periodos(periodo())[[columna]], valor), contenido)
      }
      estilo <- function(valor, indice, columna) {
        x <- valores()[[indice]][[columna]]
        historico <- endsWith(columna, "Ant")
        list(color = if (!is.null(x$color) && is.finite(x$valor)) x$color else if (historico) "#6C757D",
             fontWeight = if (!historico) "bold", background = if (historico) "#F1F3F5")
      }
      base <- function(datos, ...) {
        tabla <- .tabla_base(datos, ..., column_padding = 4)
        # Las dos del mismo costado llevan las columnas alineadas; la de compras se ajusta a su contenido
        if (nombre == "ejecucion") return(tabla)
        gt::cols_width(tabla, Concepto ~ gt::pct(34), c(Mes, Acum) ~ gt::pct(18), gt::everything() ~ gt::pct(15))
      }
      racafeModulos::TablaVancouver(id, data = shiny::reactive({
        textos <- lapply(valores(), function(x) lapply(x, function(y) .formatear(y$valor, y$formato)))
        cbind(Concepto = rotulos, do.call(rbind, lapply(textos, as.data.frame)))
      }), col_specs = sapply(columnas, function(x) list(cell = celda, style = estilo), simplify = FALSE),
        etiquetas_fn = function(x) {
          titulos <- .titulos_periodos(periodo())
          as.list(c(Concepto = "Indicador", stats::setNames(sub("^(\\w+) ", "\\1. ", titulos), names(titulos)))[x])
        }, tabla_fn = base, sortable = FALSE, searchable = FALSE, descargable = FALSE)
      shiny::observeEvent(input[[paste0(id, "_celda")]], {
        sel <- input[[paste0(id, "_celda")]]
        shiny::req(is.list(sel), sel$fila %in% seq_along(filas), sel$col %in% columnas, !is.na(filas[[sel$fila]][4]))
        detalle <- abre(list(id = rotulos[sel$fila]))
        shiny::showModal(racafeForms::racafeModalDetail(title = detalle$titulo(),
          detalle$contenido(elegido(sel), endsWith(sel$col, "Ant")), size = "ventana", easy_close = TRUE,
          footer = racafeForms::racafeModalFooter()))
      })
    }
    lapply(names(.tablas_trilladora), function(nombre) {
      filas <- .tablas_trilladora[[nombre]]
      rotulos <- vapply(filas, `[[`, "", 3)
      # Una lista por indicador con sus cuatro periodos
      valores <- shiny::reactive(lapply(filas, function(x) lapply(periodos(), function(p) {
        y <- Find(function(y) y$concepto == x[2], .filas_sucursal(.tablas_consolidado[[x[1]]], p, sucursal))
        if (nombre == "ejecucion" && !.con_presupuesto(sucursal, p)) y$valor <- NA_real_
        y
      })))
      abre <- function(sel) detalles[[filas[[match(sel$id, rotulos)]][4]]]
      if ("bueno" %in% names(filas[[1]])) return(comparada(nombre, filas, rotulos, valores, abre))
      estilo <- function(valor, indice, columna) {
        color <- valores()[[indice]][[columna]]$color
        list(color = color, fontWeight = if (!is.null(color)) "bold",
             background = if (endsWith(columna, "Ant")) "#F1F3F5")
      }
      racafeModulos::TablaVancouverCeldas(paste0("tabla_", nombre), id_col = "Concepto", data = shiny::reactive({
        textos <- lapply(valores(), function(x) lapply(x, function(y) .formatear(y$valor, y$formato)))
        cbind(Concepto = rotulos, do.call(rbind, lapply(textos, as.data.frame)))
      }), col_specs = sapply(c("Mes", "Acum", "MesAnt", "AcumAnt"), function(x) list(style = estilo), simplify = FALSE),
        datos_fn = function(...) racafeModulos::TablaVancouverDatos(..., tabla_fn = .tabla_base,
          etiquetas_fn = function(x) as.list(c(Concepto = " ", .titulos_periodos(periodo()))[x])),
        footer = notas,
        modal_titulo_fn = function(sel) abre(sel)$titulo(),
        modal_contenido_fn = function(sel) abre(sel)$contenido(elegido(sel)))
    })

    ## Utilidad de los puntos de compra ----
    if (length(.puntos_trilladora(sucursal))) {
      punto <- shiny::reactiveVal(NULL)
      .punto_server("detalle_punto", sucursal, punto, corte)
      campos <- c(Sacos = "Sacos", Ingresos = "Ingresos (miles de $COP)", Costos = "Costos (miles de $COP)",
                  Utilidad = "Utilidad (miles de $COP)", UtilidadSaco = "Utilidad por saco ($COP)")
      pestanas <- c(Sacos = "calculo", Ingresos = "ingresos", Costos = "costos", Utilidad = "calculo",
                    UtilidadSaco = "calculo")
      titulos <- c(Punto = "Punto de compra", stats::setNames(campos, paste0("Mes", names(campos))),
                   stats::setNames(campos, paste0("Acum", names(campos))))
      resumen <- shiny::reactive(.resumen_puntos(sucursal, periodo()))
      estilo <- function(valor, indice, columna) {
        list(color = if (grepl("Utilidad", columna)) .color_signo(resumen()[[columna]][indice]),
             fontWeight = if (resumen()$Punto[indice] == "TOTAL") "bold",
             background = if (startsWith(columna, "Acum")) "#F1F3F5")
      }
      con_grupos <- function(datos, ...) {
        tabla <- .tabla_base(datos, ..., min_width = "1000px")
        for (x in list(periodos()$Mes, periodos()$Acum)) {
          prefijo <- if (x$acumulado) "Acum" else "Mes"
          tabla <- gt::tab_spanner(tabla, .corto_periodo(x), columns = paste0(prefijo, names(campos)), id = prefijo)
        }
        tabla
      }
      racafeModulos::TablaVancouverCeldas("tabla_puntos", id_col = "Punto", data = shiny::reactive({
        x <- resumen()
        for (columna in names(x)[-1]) x[[columna]] <- .formatear(x[[columna]],
          if (endsWith(columna, "UtilidadSaco")) "dinero" else if (endsWith(columna, "Sacos")) "coma" else "miles")
        x
      }), col_specs = sapply(names(titulos)[-1], function(x) list(style = estilo), simplify = FALSE),
        datos_fn = function(...) racafeModulos::TablaVancouverDatos(..., tabla_fn = con_grupos,
          etiquetas_fn = function(x) as.list(titulos[x])),
        footer = shiny::reactive(c(.costos_sin_entradas(sucursal, periodos()$Acum),
                                    "Seleccione un valor para ver cómo se calcula y su detalle.")),
        modal_titulo_fn = function(sel) titulo_corte("la utilidad del punto de compra \u2013 ",
                                                     if (sel$id == "TOTAL") "Todos los puntos" else sel$id),
        modal_contenido_fn = function(sel) {
          punto(sel$id)
          por_corte(.punto_ui(session$ns("detalle_punto"), pestanas[[sub("^(Mes|Acum)", "", sel$col)]]), elegido(sel))
        })
    }
  })
}
