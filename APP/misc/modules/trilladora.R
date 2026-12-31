# Vista de una trilladora: cajas con el mes, el acumulado y su comparación con el año anterior ----
# Los valores salen de las tablas del Consolidado, así que siempre coinciden con su columna

## Una sucursal solo ve los puntos de compra que tiene
.tiene_puntos <- function(sucursal) any(costos_puntos$Sucursal == sucursal) || length(.puntos_trilladora(sucursal)) > 0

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
      comparar = comparar("Meta", function(p) de("meta_despachos", "META DE DESPACHOS (SACOS)", p)$valor)),
    oportunidad = indicador("Oportunidad logística", "clock", tablas$oportunidad, "OPORTUNIDAD LOGÍSTICA", "porcentaje",
      sumable = FALSE, fuente = "oportunidad", comparar = comparar("Meta", .metas_porcentuales$oportunidad, FALSE)),
    rechazos = con_producto("rechazos", "Rechazos (sacos de 70 kg)", "ban", unidad = "Sacos", bueno = -1),
    reclamos = con_producto("reclamos", "Reclamos (sacos de 70 kg)", "comment-dots", unidad = "Sacos", bueno = -1),
    ingresos = con_producto("ingresos", "Ingreso estándar", "money-bill-wave", formato = "miles", unidad = miles),
    costos_fijos = indicador("Costos fijos", "building", tablas$costos_fijos, formato = "miles", bueno = -1,
      fuente = "costos_fijos",
      notas = function(q) ambos("Ejecución del presupuesto", "costos_fijos_ind", "% DE CUMPLIMIENTO", q)),
    costos_variables = indicador("Costos variables", "bolt", variables, formato = "miles", unidad = miles, bueno = -1,
      fuente = "costos_variables", desglose = variables, agrupar = identity,
      adicional = list(titulo = "Energía y movilización",
                       tablas = list("Energía" = tablas$energia, "Movilización" = tablas$movilizacion)),
      partes = list("Energía" = variable("Energía", "ENERGÍA ELÉCTRICA"),
                    "Movilización" = variable("Movilización", "MOVILIZACIONES"))),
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

## Tablas junto a las cajas. La que solo amplía la caja que tiene encima no lleva título: su ayuda va en la de la caja.
## Cada fila trae la tabla y el concepto del Consolidado, su rótulo y el detalle que abre; `bueno` dice si su
## variación se califica (.indicadores_trilladora)
.tablas_trilladora <- list(
  ejecucion = list(filas = list(c("compras", "PRESUPUESTO DE COMPRAS", "Presupuesto", NA, bueno = 0),
                                c("compras", "% DE CUMPLIMIENTO", "Cumplimiento", NA, bueno = 1))),
  proveedores = list(titulo = "Indicadores de proveedores", icono = "users",
    ayuda = c("Número de proveedores: los que entregaron café en el periodo.", .fuentes$proveedores),
    filas = list(c("proveedores", "NÚMERO DE PROVEEDORES", "Número de proveedores", "proveedores", bueno = 0),
                 c("proveedores", "PROVEEDORES PARETO", "Proveedores Pareto", "proveedores", bueno = 0),
                 c("proveedores", "SCORE PONDERADO", "Score de cumplimiento ponderado", "proveedores", bueno = 1))),
  procedencia = list(titulo = "Indicadores de procedencia", icono = "map-location-dot",
    ayuda = c("Número de municipios: los de origen del café recibido en el periodo.", .fuentes$procedencia),
    filas = list(c("procedencia", "NÚMERO DE MUNICIPIOS", "Número de municipios", "procedencia", bueno = 0),
                 c("procedencia", "MUNICIPIOS PARETO", "Municipios Pareto", "procedencia", bueno = 0))),
  despachos = list(titulo = "Cumplimiento de despachos", icono = "bullseye",
    ayuda = c(.fuentes$meta_despachos[1],
              "Cumplimiento: sacos despachados \u00f7 meta. Un guion indica que no hay meta registrada."),
    filas = list(c("meta_despachos", "META DE DESPACHOS (SACOS)", "Meta (sacos)", NA, bueno = 0),
                 c("meta_despachos", "% DE CUMPLIMIENTO", "Cumplimiento", NA, bueno = 1))),
  superiores = list(titulo = "Preparaciones superiores", icono = "award", metas = c("Meta mínima" = "superiores"),
    ayuda = c(.fuentes$superiores, "Verde si alcanza la meta de su año y rojo si no."),
    filas = list(c("superiores", "% PREPARACIONES SUPERIORES / TOTAL EXCELSOS", "Resultado", "superiores", bueno = 0))),
  oportunidad = list(titulo = "Oportunidad logística", icono = "clock", metas = c("Meta mínima" = "oportunidad"),
    ayuda = c("Digitada manualmente, la del mes y la acumulada.",
              "Verde si alcanza la meta y rojo si no. Un año sin meta registrada no se califica."),
    filas = list(c("oportunidad", "OPORTUNIDAD LOGÍSTICA", "Resultado", "oportunidad", bueno = 0))),
  rechazos = list(metas = c("Meta máxima" = "rechazos", "Límite aceptable" = "rechazos_limite"),
    ayuda = c("Sobre despachos: sacos rechazados \u00f7 sacos despachados en el mismo periodo.",
              "Verde hasta la meta, ámbar hasta el límite aceptable y rojo si lo supera.",
              "Un año sin meta registrada no se califica."),
    filas = list(c("rechazos_ind", "% DE RECHAZOS SOBRE DESPACHOS", "Sobre despachos", "rechazos", bueno = 0))),
  reclamos = list(
    ayuda = c("Sobre despachos: sacos con reclamo \u00f7 sacos despachados en el mismo periodo.",
              "No tiene meta: no se califica."),
    filas = list(c("reclamos_ind", "% DE RECLAMOS SOBRE DESPACHOS", "Sobre despachos", "reclamos", bueno = 0))),
  energia = list(metas = c(Meta = "KW POR SACO"),
    ayuda = "kWh por saco: energía consumida \u00f7 sacos producidos en el mismo periodo.",
    filas = list(c("energia", "KW POR SACO", "kWh por saco", "costos_variables", bueno = -1))),
  movilizacion = list(metas = c(Meta = "COSTO DE MOVILIZACIÓN POR SACO"),
    ayuda = c("Movilización por saco: costo \u00f7 sacos producidos en el mismo periodo, en $COP y no en miles.",
              "Los dos van en verde hasta la meta y en rojo si la superan."),
    filas = list(c("movilizacion", "COSTO DE MOVILIZACIÓN POR SACO ($COP)", "Movilización por saco", "costos_variables",
                   bueno = -1))))

## Metas de una tabla en cada periodo: las porcentuales cambian con el año y las de por saco, con la sucursal
.metas_periodos <- function(metas, periodos, sucursal, formato) {
  unname(Map(function(etiqueta, meta) {
    del_periodo <- .metas_porcentuales[[meta]]
    list(etiqueta = etiqueta, formato = formato,
         valores = if (is.null(del_periodo)) .meta_saco(meta)[[sucursal]] else vapply(periodos, del_periodo, 0))
  }, names(metas), metas))
}

## Un periodo sin presupuesto registrado no es un presupuesto de cero
.con_presupuesto <- function(sucursal, p) {
  x <- .en_periodo(ppto_compras[ppto_compras$Sucursal == sucursal, ], p$desde, p$hasta)
  any(!is.na(x$Presupuesto))
}

# Último cierre disponible ----
## No depende del mes de análisis
.cierres <- list(
  list(titulo = "Existencias de pergamino (sacos de 70 kg)", icono = "boxes-stacked", datos = function() existencias,
    filas = c("Pergamino especial" = "PergaminoEspecial", "Pergamino seco" = "PergaminoSeco", "Total" = "Total")),
  list(titulo = "Café sin negociar", icono = "hourglass-half", datos = function() existencias,
    filas = c("Kilos con anticipo" = "CsnConAnticipo", "Kilos sin anticipo" = "CsnSinAnticipo",
              "Total de kilos" = "CsnTotal", "Saldo de anticipos (miles de $COP)" = "CsnSaldoAnticipos")),
  list(titulo = "Ofertas pendientes", icono = "file-signature", datos = function() ofertas,
    filas = c("Kilos en ofertas" = "Kilos", "Kilos en ofertas de más de 30 días" = "KilosMas30Dias",
              "Saldo de anticipos (miles de $COP)" = "SaldoAnticipos")))

.fecha_cierre <- function(datos) {
  fecha <- max(datos$Fecha)
  paste(as.integer(format(fecha, "%d")), "de", meses_es[as.integer(format(fecha, "%m"))], "de", format(fecha, "%Y"))
}

## Sin registro en el cierre no se sabe si es cero: queda en NA
.tabla_cierre <- function(cierre, sucursal) {
  x <- as.data.frame(cierre$datos())
  if ("PergaminoSeco" %in% names(x)) x$Total <- x$PergaminoSeco + x$PergaminoEspecial
  valor <- unlist(x[match(sucursal, x$Sucursal), cierre$filas])
  filas <- data.frame(indicador = names(cierre$filas), mes = as.numeric(valor),
                      destacar = grepl("^Total", names(cierre$filas)),
                      formato = ifelse(grepl("Saldo", cierre$filas), "miles", "coma"))
  racafeModulos::racafeTablaIndicadores(filas, titulo = cierre$titulo, icono = cierre$icono,
    columnas = c(mes = paste("Información a:", .fecha_cierre(cierre$datos()))))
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
    # Las tablas sin título que abren el detalle de esta caja son las que van debajo
    debajo <- Filter(function(y) is.null(y$titulo) && y$filas[[1]][4] %in% clave, .tablas_trilladora)
    ayuda <- c(x$metodologia, unlist(lapply(debajo, `[[`, "ayuda"), use.names = FALSE))
    racafeModulos::cajaValor_ui(ns(clave), icono = x$icono, texto = .titulo_caja(x$titulo, ayuda),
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
  tabla <- function(nombre) shiny::uiOutput(ns(paste0("tabla_", nombre)))
  filas <- function(seccion) lapply(.filas_trilladora[[seccion]], function(claves) {
    shiny::fluidRow(lapply(claves, function(clave) {
      if (is.na(clave) || is.null(indicadores[[clave]])) return(columna(3))
      columna(12 / length(claves), caja(clave))
    }))
  })
  nota_puntos <- function() .nota("Debajo de cada valor del año, su variación frente al mismo periodo del anterior.",
    "En los porcentajes, la variación va en puntos porcentuales (pp).", "Seleccione un resultado para ver su detalle.")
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
      # Dentro de un div, la caja conserva su altura natural y no se estira hasta la de las tablas
      shiny::fluidRow(
        columna(3, shiny::div(class = "mb-3", caja("compras")), tabla("ejecucion")),
        columna(3, shiny::div(caja("entradas"))),
        shiny::column(12, class = "col-lg-6 mb-3",
          tabla("proveedores"), shiny::hr(class = "my-2"), tabla("procedencia"),
          .nota("Debajo de cada valor del año, su variación frente al mismo periodo del año anterior.",
                "Seleccione un valor para ver su detalle."))),
      shiny::fluidRow(
        columna(3, shiny::div(caja("produccion"))), columna(3, shiny::div(caja("despachos"))),
        shiny::column(12, class = "col-lg-6 mb-3",
          tabla("despachos"), shiny::hr(class = "my-2"), tabla("superiores"), shiny::hr(class = "my-2"),
          tabla("oportunidad"), nota_puntos())),
      shiny::fluidRow(
        columna(6, shiny::div(class = "mb-3", caja("rechazos")), tabla("rechazos")),
        columna(6, shiny::div(class = "mb-3", caja("reclamos")), tabla("reclamos")),
        shiny::column(12, class = "mb-3", nota_puntos()))),
    seccion("financiera", filas("financiera")[1],
      # Bajo Costos variables, en su propia fila para que las cuatro cajas conserven la misma altura
      shiny::fluidRow(columna(3), columna(3), columna(3, tabla("energia"), shiny::div(class = "mt-2",
                                                                                     tabla("movilizacion")))),
      filas("financiera")[-1]),
    if (length(.puntos_trilladora(sucursal))) seccion("puntos",
      ayuda = .ayuda("Cómo se calcula la utilidad", .metodologia_punto),
      do.call(racafeForms::racafeTabs, c(
        lapply(seq_along(.tabs_puntos(sucursal)), function(i) {
          shiny::tabPanel(.tabs_puntos(sucursal)[i], shiny::div(class = "mt-3", tabla(paste0("punto_", i))))
        }),
        list(id = "pestana_puntos", ns = ns, engine = "bs4dash"))),
      shiny::uiOutput(ns("tabla_sin_entradas"), class = "mt-3"),
      .nota("Sacos de excelso de 70 kg. Ingresos, costos y utilidad en miles de $COP; utilidad por saco en $COP.",
            "Debajo de cada valor del año, su variación frente al mismo periodo del año anterior.",
            "Un guion indica que no hay información.",
            "Seleccione un valor para ver cómo se calcula y su detalle.")),
    seccion("otros", subtitulo("Talento humano"), filas("otros"),
      subtitulo("Último cierre disponible", .ayuda("Origen de los datos", .fuentes$cierre)),
      shiny::fluidRow(lapply(.cierres, function(cierre) columna(4, .tabla_cierre(cierre, sucursal))))))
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
    periodo_detalle <- shiny::reactive(.definir_periodo(if (previo()) periodo()$hasta_ant else mes(), FALSE))
    corte <- shiny::reactive(.definir_periodo(periodo_detalle()$mes, !identical(input$corte, "Mensual")))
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
      .indicador_server(paste0("detalle_", clave), x, sucursal, periodo_detalle, apertura)
      nombre <- paste0(tolower(substr(x$titulo, 1, 1)), substring(x$titulo, 2),
                       if (x$unidad == "Miles de $COP" && !grepl("$COP", x$titulo, fixed = TRUE)) " (miles de $COP)")
      list(titulo = function() .titulo_detalle(nombre, periodo_detalle(), sucursal),
           contenido = function(elegido, anterior = FALSE) {
        previo(anterior)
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
        contenido <- detalles[[clave]]$contenido()
        shiny::showModal(racafeForms::racafeModalDetail(title = detalles[[clave]]$titulo(), contenido, size = "ventana",
          easy_close = TRUE, footer = racafeForms::racafeModalFooter()))
      })
    })

    ## Tablas de indicadores: cada valor abre su detalle en el mes o en el acumulado ----
    lapply(names(.tablas_trilladora), function(nombre) {
      x <- .tablas_trilladora[[nombre]]
      ayuda <- if (!is.null(x$titulo)) .ayuda_caja(x$ayuda)
      output[[paste0("tabla_", nombre)]] <- racafeShiny::racafeRenderUI({
        datos <- lapply(x$filas, function(fila) {
          q <- lapply(periodos(), function(p) {
            y <- Find(function(y) y$concepto == fila[2], .filas_sucursal(.tablas_consolidado[[fila[1]]], p, sucursal))
            if (nombre == "ejecucion" && !.con_presupuesto(sucursal, p)) y$valor <- NA_real_
            y
          })
          color <- lapply(q, function(y) if (is.null(y$color)) NA_character_ else y$color)
          columnas <- c("mes", "acum", "mes_ant", "acum_ant")
          data.frame(id = fila[[4]], indicador = fila[[3]], formato = q$Mes$formato,
                     sentido = as.numeric(fila[["bueno"]]), seleccionable = !is.na(fila[[4]]),
                     stats::setNames(lapply(q, `[[`, "valor"), columnas),
                     stats::setNames(color, paste0("color_", columnas)))
        })
        datos <- do.call(rbind, datos)
        racafeModulos::racafeTablaIndicadores(datos, periodo()$mes, titulo = x$titulo, icono = x$icono, tooltip = ayuda,
          metas = .metas_periodos(x$metas, periodos(), sucursal, datos$formato[1]), evento = session$ns("tabla_celda"))
      })
    })
    abren <- unique(unlist(lapply(.tablas_trilladora, function(x) vapply(x$filas, `[[`, "", 4))))
    shiny::observeEvent(input$tabla_celda, {
      sel <- input$tabla_celda
      shiny::req(is.list(sel), !is.na(sel$id), sel$id %in% abren,
                 sel$col %in% c("mes", "acum", "mes_ant", "acum_ant"))
      detalle <- detalles[[sel$id]]
      # El contenido fija el año del detalle y el título lo usa: va primero
      contenido <- detalle$contenido(if (startsWith(sel$col, "mes")) "Mensual" else "Acumulado",
                                     endsWith(sel$col, "_ant"))
      shiny::showModal(racafeForms::racafeModalDetail(title = detalle$titulo(), contenido, size = "ventana",
        easy_close = TRUE, footer = racafeForms::racafeModalFooter()))
    })

    ## Utilidad de los puntos de compra ----
    if (length(.puntos_trilladora(sucursal))) {
      punto <- shiny::reactiveVal(NULL)
      .punto_server("detalle_punto", sucursal, punto, corte)
      puntos <- .tabs_puntos(sucursal)
      utilidad <- shiny::reactive(.tabla_puntos(sucursal, puntos, periodos()))
      sin_entradas <- shiny::reactive(.tabla_puntos(sucursal, .puntos_sin_entradas(sucursal, periodos()), periodos(),
                                                    .campos_punto[.campos_punto$campo == "Costos", ]))
      lapply(seq_along(puntos), function(i) {
        output[[paste0("tabla_punto_", i)]] <- racafeShiny::racafeRenderUI({
          # El nombre del punto ya está en la pestaña
          datos <- utilidad()[utilidad()$grupo == puntos[i], names(utilidad()) != "grupo"]
          racafeModulos::racafeTablaIndicadores(datos, periodo()$mes, evento = session$ns("punto_celda"))
        })
      })
      ayuda_sin <- .ayuda_caja(c("Tienen costos, pero no han recibido café: no se les mide utilidad.",
                                 "Sus costos sí están en los costos de puntos de compra de la trilladora."))
      output$tabla_sin_entradas <- racafeShiny::racafeRenderUI(if (!is.null(sin_entradas()))
        racafeModulos::racafeTablaIndicadores(sin_entradas(), periodo()$mes, icono = "store", tooltip = ayuda_sin,
          titulo = "Puntos de compra sin entradas de café", evento = session$ns("punto_celda")))
      shiny::observeEvent(input$punto_celda, {
        sel <- input$punto_celda
        shiny::req(is.list(sel), sel$col %in% c("mes", "acum", "mes_ant", "acum_ant"))
        filas <- rbind(utilidad(), sin_entradas())
        fila <- filas[filas$id %in% sel$id, ]
        shiny::req(nrow(fila) == 1)
        punto(fila$grupo)
        contenido <- por_corte(.punto_ui(session$ns("detalle_punto"), fila$pestana),
          if (startsWith(sel$col, "mes")) "Mensual" else "Acumulado", endsWith(sel$col, "_ant"))
        shiny::showModal(racafeForms::racafeModalDetail(contenido, size = "ventana", easy_close = TRUE,
          title = titulo_corte("la utilidad del punto de compra \u2013 ",
                               if (fila$grupo == "TOTAL") "Todos los puntos" else fila$grupo),
          footer = racafeForms::racafeModalFooter()))
      })
    }
  })
}
