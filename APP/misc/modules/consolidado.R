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
                            talento = "Indicadores de talento humano", cierre = "Último cierre disponible")

# Origen de los datos de cada sección y tabla ----
## Orienta a la operación: qué significa cada dato y de dónde sale. Sin nombres de tablas
.reparto <- "Los kilos son los del resumen diario, repartidos según los tiquetes de entrada."
.pareto_nota <- "Pareto: los que suman cerca del 80% de los kilos."
.fuentes <- list(
  compras = c("Compras: kilos comprados según el resumen diario del sistema.",
              "Presupuesto: valor estimado de compras."),
  entradas = "Kilos recibidos en la trilladora, con sus ajustes, según el resumen diario del sistema.",
  proveedores = c(.reparto, .pareto_nota,
                  paste("Score: calificación de la probabilidad de incumplimiento de ofertas;",
                        "si el proveedor no tiene, se usa un estimado de la sucursal.")),
  procedencia = c(.reparto, "Municipio: el que se registra en el tiquete de entrada.", .pareto_nota),
  produccion = c("Sacos producidos en cada lote, según los movimientos del sistema.",
                 "El producto nacional se lleva a sacos de 70 kg.",
                 "Traslados entre trilladoras y trillas para terceros: digitados manualmente."),
  despachos = c("Sacos despachados de cada lote, según los movimientos del sistema.",
                "El producto nacional se lleva a sacos de 70 kg.",
                "Trillas para terceros: digitadas manualmente."),
  superiores = c("Sacos despachados cuya preparación y defecto están marcados como superiores.",
                 "El porcentaje es sobre los despachos sin consumos ni pasillas."),
  rechazos = "Sacos rechazados, digitados manualmente por el área de Calidad.",
  reclamos = "Sacos con reclamo, digitados manualmente.",
  ingresos = c("Sacos despachados por el costo estándar de su producto.",
               "Costo estándar por saco: valor por saco consensuado para el año vigente."),
  costos_fijos = c("Movimientos contables de las cuentas de costo fijo, por rubro.",
                   "No incluye los puntos de compra."),
  costos_variables = c("Energía y movilizadores: digitados manualmente.",
                       "Costo de movilización: contabilidad, sin los puntos de compra.",
                       "Los valores por saco se calculan sobre la producción."),
  otros_ingresos = "Digitados manualmente.",
  otros_costos = c("Rechazos: sacos rechazados por su costo estándar.",
                   "Cisco: merma de los cortes de trilla, por su costo.",
                   "Otros costos: digitados manualmente."),
  puntos_compra = "Movimientos contables de los centros de costo de los puntos de compra.",
  cortes = "Cortes de trilla registrados en el periodo.",
  meta_despachos = c("La meta del año se reparte en doce partes iguales: se toma una por cada mes del periodo.",
                     "El total compara solo las trilladoras que tienen meta."),
  oportunidad = "Digitada manualmente por trilladora, la del mes y la acumulada. No tiene un total.",
  puntos_utilidad = c("Sacos: kilos recibidos en el punto, llevados a sacos de 70 kg.",
                      "Ingresos: sacos por el costo estándar de la trilladora, según su mezcla de producción.",
                      "Costos: movimientos contables del centro de costo del punto.",
                      "Un punto sin entradas de café no aparece."),
  cierre = c("Son del último día procesado en el sistema y no cambian con el mes de análisis.",
             "Café sin negociar: recibido y aún sin precio acordado.",
             "Un guion indica que la trilladora no tiene registro en ese cierre."),
  talento = c("Personal, horas extras y accidentes: digitados manualmente.",
              "La planta es el promedio de los meses y su total, el promedio de las trilladoras."))

## Ayuda que se abre con un clic y no cambia al pasar el cursor
.ayuda <- function(titulo, textos) {
  ayuda <- racafeForms::racafeMethodology(title = titulo, icon = "info",
    racafeForms::racafeNoticeList(textos, variant = "footnote"))
  dependencias <- htmltools::findDependencies(ayuda)
  ayuda <- htmltools::tagQuery(ayuda)$
    find("summary")$removeAttrs("title")$addAttrs(style = "background:#fff;color:#DA291C;")$resetSelected()$
    # Dentro del encabezado de una sección, un clic en el texto no debe cerrarla
    find(".rf-help-panel")$addAttrs(onclick = "event.preventDefault();")$allTags()
  htmltools::attachDependencies(ayuda, dependencias, append = TRUE)
}

## Título con la ayuda de su origen, si la tiene
.con_fuente <- function(titulo, nombre) {
  if (is.null(.fuentes[[nombre]])) return(titulo)
  shiny::tagList(titulo, .ayuda("Origen de los datos", .fuentes[[nombre]]))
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

## Fila de una tabla: valores con su formato, el color de cada celda si se resalta, su meta, única o por columna,
## y lo que deba explicar la nota de la tabla
.fila <- function(concepto, valor, formato = "coma", color = NULL, meta = NULL, nota = NULL) {
  columnas <- c(.trilladoras, "TOTAL")
  if (!is.null(color)) color <- c(Concepto = "#212529", stats::setNames(rep_len(color, length(columnas)), columnas))
  # Una trilladora sin dato queda en NA, con su nombre
  if (length(meta) > 1) meta <- stats::setNames(meta[columnas], columnas)
  list(concepto = concepto, valor = stats::setNames(valor[columnas], columnas), formato = formato, color = color,
       meta = meta, nota = nota)
}

## Los rubros en su orden, aunque estén en cero, y el total. Un rubro nuevo con valor aparece al final
.filas_detalle <- function(datos, detalle, orden, formato = "coma") {
  rubro <- .sin_clasificar(datos[[detalle]])
  nuevos <- setdiff(sort(unique(rubro[!datos$Valor %in% 0])), orden)
  filas <- lapply(c(orden, nuevos), function(x) .fila(x, .valores(datos[rubro == x, ]), formato))
  c(filas, list(.fila("TOTAL", .valores(datos), formato)))
}

## Metas de una tabla: si cambia entre trilladoras va en una fila después de la suya; si es la misma, en la nota
.meta_unica <- function(fila) length(unique(fila$meta)) == 1
.con_metas <- function(filas) {
  do.call(c, lapply(filas, function(x) {
    c(list(x), if (length(x$meta) && !.meta_unica(x)) list(.fila("META", x$meta, x$formato)))
  }))
}
.nota_metas <- function(filas) {
  notas <- vapply(Filter(.meta_unica, filas), function(x) {
    paste0("Meta", if (length(filas) > 1) paste(" de", x$concepto), ": ", .formatear(x$meta[[1]], x$formato), ".")
  }, "")
  c(notas, unlist(lapply(filas, `[[`, "nota")))
}
.meta_rechazos <- c(meta = 0.005, aceptable = 0.02)
.meta_oportunidad <- 0.987

## Resultado del PyG en verde o rojo
.fila_utilidad <- function(datos, concepto) {
  valor <- .valores(datos, concepto)
  list(.fila("TOTAL", valor, "miles", .color_meta(valor, 0)))
}

## Un concepto de los costos variables y su meta por saco
.variable <- function(leer, item, ...) {
  datos <- leer(costos_variables)
  .valores(datos[datos$Item == item, ], ...)
}
.meta_saco <- function(item) .directo(metas_sacos[metas_sacos$Item == item, ], "Meta")[c(.trilladoras, "TOTAL")]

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
  meta_despachos = function(leer, periodo) {
    meses <- if (periodo$acumulado) as.integer(format(periodo$mes, "%m")) else 1
    del_anho <- metas_despachos[metas_despachos$Anho == as.integer(format(periodo$mes, "%Y")), ]
    meta <- meses * stats::setNames(.directo(del_anho, "MetaMes")[.trilladoras], .trilladoras)
    despachado <- .valores(leer(despachos))[.trilladoras]
    # El total compara solo las trilladoras con meta
    con_meta <- is.finite(meta)
    sumar <- function(x) c(x, TOTAL = if (any(con_meta)) sum(x[con_meta]) else NA)
    valor <- .dividir(sumar(despachado), sumar(meta))
    list(.fila("META DE DESPACHOS (SACOS)", sumar(meta)),
         .fila("% DE CUMPLIMIENTO", valor, "porcentaje", .color_meta(valor, 1)))
  },
  superiores = function(leer, periodo) {
    datos <- leer(despachos_superiores)
    valor <- .valores(datos, "Superiores") / .valores(datos, "Total")
    list(.fila("% PREPARACIONES SUPERIORES / TOTAL EXCELSOS", valor, "porcentaje",
               .color_meta(valor, meta_superiores), meta_superiores))
  },
  oportunidad = function(leer, periodo) {
    valor <- .directo(.del_periodo(oportunidad_logistica, periodo), "Valor")[c(.trilladoras, "TOTAL")]
    list(.fila("OPORTUNIDAD LOGÍSTICA", valor, "porcentaje", .color_meta(valor, .meta_oportunidad),
               .meta_oportunidad))
  },
  rechazos = function(leer, periodo) .filas_detalle(leer(rechazos), "Item", .productos),
  rechazos_ind = function(leer, periodo) {
    valor <- .valores(leer(rechazos)) / .valores(leer(despachos))
    limites <- .porcentaje(.meta_rechazos)
    list(.fila("% DE RECHAZOS SOBRE DESPACHOS", valor, "porcentaje",
      .color_meta(valor, .meta_rechazos[["meta"]], menor = TRUE, limite = .meta_rechazos[["aceptable"]]),
      nota = c(sprintf("Cumple la meta: hasta el %s (verde).", limites[1]),
               sprintf("Aceptable: más del %s y hasta el %s (ámbar).", limites[1], limites[2]),
               sprintf("No cumple: más del %s (rojo).", limites[2]))))
  },
  reclamos = function(leer, periodo) .filas_detalle(leer(reclamos), "Item", .productos),
  reclamos_ind = function(leer, periodo) {
    # No tiene meta: se resalta sin color
    list(.fila("% DE RECLAMOS SOBRE DESPACHOS", .valores(leer(reclamos)) / .valores(leer(despachos)), "porcentaje",
               "#212529"))
  },
  ingresos = function(leer, periodo) .filas_detalle(leer(ingresos), "Item", .productos, "miles"),
  costos_fijos = function(leer, periodo) .filas_detalle(leer(costos_fijos), "Grupo", .rubros_fijos, "miles"),
  costos_fijos_ind = function(leer, periodo) {
    valor <- .valores(leer(costos_fijos)) / .valores(leer(costos_fijos), "Presupuesto")
    list(.fila("% DE CUMPLIMIENTO", valor, "porcentaje", .color_meta(valor, .limite_ejecucion, menor = TRUE)))
  },
  energia = function(leer, periodo) {
    kilovatios <- .variable(leer, "ENERGÍA KW")
    por_saco <- kilovatios / .valores(leer(produccion))
    meta <- .meta_saco("KW POR SACO")
    list(.fila("ENERGÍA (KW)", kilovatios),
         .fila("COSTO DE ENERGÍA (MILES DE $COP)", .variable(leer, "ENERGÍA ELÉCTRICA"), "miles0"),
         .fila("KW POR SACO", por_saco, "numero", .color_meta(por_saco, meta, menor = TRUE), meta))
  },
  movilizacion = function(leer, periodo) {
    costo <- .variable(leer, "MOVILIZACIONES")
    por_saco <- costo / .valores(leer(produccion))
    meta <- .meta_saco("COSTO DE MOVILIZACIÓN POR SACO")
    list(.fila("NÚMERO DE MOVILIZADORES", .variable(leer, "MOVILIZADORES", promedio = TRUE)),
         .fila("COSTO DE MOVILIZACIÓN (MILES DE $COP)", costo, "miles0"),
         # En miles y sin decimales no se distinguiría una trilladora de otra
         .fila("COSTO DE MOVILIZACIÓN POR SACO ($COP)", por_saco, "dinero",
               .color_meta(por_saco, meta, menor = TRUE), meta))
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
      if (x == "COSTO $ HORAS EXTRAS") return(.fila("COSTO DE HORAS EXTRAS (MILES DE $COP)", valor, "miles0"))
      .fila(x, valor)
    })
  }
)

# Tablas que solo van en la vista de cada trilladora ----
## Utilidad de sus puntos de compra, una tabla por punto. Un punto sin entradas de café no tiene utilidad que medir
.puntos_trilladora <- function(sucursal) {
  de_sucursal <- function(x) unique(x$PuntoCompra[x$Sucursal == sucursal])
  sort(intersect(union(de_sucursal(ingresos_puntos), de_sucursal(costos_puntos)), ingresos_puntos$PuntoCompra))
}

.tablas_puntos <- function(sucursal) {
  puntos <- .puntos_trilladora(sucursal)
  tablas <- lapply(puntos, function(punto) function(leer, periodo) {
    del_punto <- function(datos, columna) .valores(leer(datos[datos$PuntoCompra == punto, ]), columna)
    sacos <- del_punto(ingresos_puntos, "Sacos")
    ingresos <- del_punto(ingresos_puntos, "Ingresos")
    costos <- del_punto(costos_puntos, "Valor")
    utilidad <- ingresos - costos
    por_saco <- .dividir(utilidad, sacos)
    list(.fila("SACOS DE 70 KG", sacos),
         .fila("INGRESOS (MILES DE $COP)", ingresos, "miles"),
         .fila("COSTOS (MILES DE $COP)", costos, "miles"),
         .fila("UTILIDAD (MILES DE $COP)", utilidad, "miles", .color_meta(utilidad, 0)),
         .fila("UTILIDAD POR SACO ($COP)", por_saco, "dinero", .color_meta(por_saco, 0)))
  })
  stats::setNames(tablas, sprintf("punto_%d", seq_along(puntos)))
}

## Último cierre disponible: no depende del mes de análisis
.tablas_cierre <- list(
  existencias = list(titulo = "Existencias de pergamino", datos = existencias, filas = function(x) {
    list(.fila("PERGAMINO SECO (SACOS DE 70 KG)", .valores(x, "PergaminoSeco")),
         .fila("PERGAMINO ESPECIAL (SACOS DE 70 KG)", .valores(x, "PergaminoEspecial")),
         .fila("TOTAL", .valores(x, "PergaminoSeco") + .valores(x, "PergaminoEspecial")))
  }),
  sin_negociar = list(titulo = "Café sin negociar", datos = existencias, filas = function(x) {
    list(.fila("KILOS CON ANTICIPO", .valores(x, "CsnConAnticipo")),
         .fila("KILOS SIN ANTICIPO", .valores(x, "CsnSinAnticipo")),
         .fila("TOTAL KILOS", .valores(x, "CsnTotal")),
         .fila("SALDO DE ANTICIPOS (MILES DE $COP)", .valores(x, "CsnSaldoAnticipos"), "miles"))
  }),
  ofertas = list(titulo = "Ofertas pendientes", datos = ofertas, filas = function(x) {
    list(.fila("KILOS EN OFERTAS PENDIENTES", .valores(x, "Kilos")),
         .fila("KILOS EN OFERTAS DE MÁS DE 30 DÍAS", .valores(x, "KilosMas30Dias")),
         .fila("SALDO DE ANTICIPOS (MILES DE $COP)", .valores(x, "SaldoAnticipos"), "miles"))
  })
)

.fecha_cierre <- function(datos) {
  fecha <- max(datos$Fecha)
  paste(as.integer(format(fecha, "%d")), "de", meses_es[as.integer(format(fecha, "%m"))], "de", format(fecha, "%Y"))
}

.textos_cierre <- function(tabla, sucursal) {
  filas <- tabla$filas(tabla$datos)
  # Sin registro en el cierre no se sabe si es cero
  hay <- sucursal %in% tabla$datos$Sucursal
  data.frame(Concepto = vapply(filas, `[[`, "", "concepto"),
             Valor = vapply(filas, function(x) .formatear(if (hay) x$valor[[sucursal]] else NA, x$formato), ""))
}

# Presentación de las tablas ----
## Base corporativa: textos a la izquierda y valores a la derecha
.tabla_base <- function(datos, ...) {
  racafeShiny::racafeTableVancouver(datos, header_color = "#495057", header_width = 1.5, decimals = NULL,
                                    align = c("left", rep("right", ncol(datos) - 1)), ...)
}

## Columnas iguales en todas las tablas. Con pocas columnas se angosta; en pantallas pequeñas se desplaza
.tabla_trilladoras <- function(datos, ...) {
  if (ncol(datos) == 4) {
    tabla <- gt::tab_options(.tabla_base(datos, width = "860px", ...), table.align = "left")
    return(gt::cols_width(tabla, Concepto ~ gt::pct(46), gt::everything() ~ gt::pct(18)))
  }
  if (ncol(datos) == 2) {
    tabla <- gt::tab_options(.tabla_base(datos, width = "560px", ...), table.align = "left")
    return(gt::cols_width(tabla, Concepto ~ gt::pct(70), gt::everything() ~ gt::pct(30)))
  }
  gt::cols_width(.tabla_base(datos, min_width = "1050px", ...), Concepto ~ gt::pct(28), gt::everything() ~ gt::pct(9))
}

# Vista de una trilladora: el año de análisis frente al mismo periodo del anterior ----
.columnas_anhos <- function() {
  anho <- as.integer(format(fecha_ej, "%Y"))
  c("Concepto", anho, anho - 1L, "Variación")
}

## Deja en los dos años las mismas filas, en el orden del vigente; un rubro que falta en uno está en cero
.igualar_filas <- function(filas, otras) {
  conceptos <- vapply(filas, `[[`, "", "concepto")
  faltan <- Filter(function(x) !x$concepto %in% conceptos, otras)
  ceros <- lapply(faltan, function(x) .fila(x$concepto, 0 * replace(x$valor, TRUE, 1), x$formato))
  append(filas, ceros, length(filas) - 1)
}

## Los porcentajes se comparan en puntos porcentuales
.variacion <- function(valor, anterior, formato) {
  if (formato != "porcentaje") return(.con_signo(.dividir(valor - anterior, anterior), "porcentaje"))
  paste0(.con_signo(100 * (valor - anterior), "numero"), if (is.finite(valor - anterior)) " pp")
}

.textos_anhos <- function(filas, anteriores, sucursal) {
  previos <- stats::setNames(anteriores, vapply(anteriores, `[[`, "", "concepto"))
  textos <- lapply(filas, function(x) {
    valor <- x$valor[[sucursal]]
    anterior <- previos[[x$concepto]]$valor[[sucursal]]
    c(x$concepto, .formatear(c(valor, anterior), x$formato), .variacion(valor, anterior, x$formato))
  })
  stats::setNames(as.data.frame(do.call(rbind, textos)), .columnas_anhos())
}

## Color y negrilla de las filas resaltadas. En la vista de una trilladora solo se colorea el año de análisis,
## porque las metas son las vigentes
.especificaciones <- function(filas, sucursal) {
  estilo <- function(valor, indice, columna) {
    color <- filas()[[indice]]$color
    if (columna %in% .columnas_anhos()[-1]) {
      if (columna != .columnas_anhos()[2]) return(list(color = "#6C757D"))
      columna <- sucursal
    }
    if (!is.null(color)) list(color = color[[columna]], fontWeight = "bold")
  }
  columnas <- if (sucursal == "TOTAL") c("Concepto", .trilladoras, "TOTAL") else .columnas_anhos()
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
## La misma vista para el consolidado (sucursal TOTAL) y para cada trilladora
.sucursal_vista <- function(id) if (id == "consolidado") "TOTAL" else toupper(.secciones[[id]])

.consolidado_ui <- function(id) {
  ns <- shiny::NS(id)
  puntos <- if (id != "consolidado") .puntos_trilladora(.sucursal_vista(id))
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
      left = shiny::div(shiny::h1(class = "mb-1", if (id == "consolidado") "Indicadores de gestión consolidados" else
                          paste("Indicadores de gestión de", .secciones[[id]])),
                        shiny::div(class = "text-muted", shiny::textOutput(ns("periodo_titulo"), inline = TRUE))),
      right = shiny::tagList(
        .botones(ns("periodo"), c("Acumulado", "Mensual")),
        if (id == "consolidado") .botones(ns("detalle"), c("Sucursal", "Total")),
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
      tabla("meta_despachos", .con_fuente("Meta de despachos", "meta_despachos")),
      shiny::div(class = "mt-3", shiny::uiOutput(ns("superiores-tabla"))),
      tabla("oportunidad", .con_fuente("Oportunidad logística", "oportunidad"))),
    seccion("rechazos", tabla("rechazos"), tabla("rechazos_ind")),
    seccion("reclamos", tabla("reclamos"), tabla("reclamos_ind")),
    seccion("ingresos", tabla("ingresos")),
    seccion("costos_fijos", shiny::uiOutput(ns("costos_fijos-tabla")),
      tabla("costos_fijos_ind", "Ejecución del presupuesto")),
    seccion("costos_variables", tabla("energia", "Energía"), tabla("movilizacion", "Movilización")),
    seccion("ut_operacional", tabla("ut_operacional")),
    seccion("otros_ingresos", tabla("otros_ingresos")),
    seccion("otros_costos", tabla("otros_costos")),
    seccion("puntos_compra", shiny::uiOutput(ns("puntos_compra-tabla")),
      lapply(seq_along(puntos), function(i) {
        tabla(paste0("punto_", i), .con_fuente(shiny::span(paste("Utilidad de", puntos[i])), "puntos_utilidad"))
      })),
    seccion("ut_antes_corte", tabla("ut_antes_corte")),
    seccion("cortes", tabla("cortes")),
    seccion("ut_neta", shiny::uiOutput(ns("ut_neta-tabla"))),
    seccion("talento", tabla("talento")),
    if (id != "consolidado") seccion("cierre", lapply(names(.tablas_cierre), function(x) {
      tabla(x, paste(.tablas_cierre[[x]]$titulo, "al", .fecha_cierre(.tablas_cierre[[x]]$datos)))
    })))
}

# Server ----
.consolidado_server <- function(id, mes) {
  sucursal <- .sucursal_vista(id)
  es_total <- sucursal == "TOTAL"
  shiny::moduleServer(id, function(input, output, session) {
    periodo <- shiny::reactive(.definir_periodo(mes(), shiny::req(input$periodo) == "Acumulado"))

    ## Si hay alguna sección abierta las cierra todas; si no, las abre
    shiny::observeEvent(input$plegar, {
      secciones <- setdiff(names(.secciones_consolidado), if (es_total) "cierre")
      abrir <- !any(vapply(secciones, function(x) isTRUE(input[[x]]), NA))
      for (seccion in secciones) racafeShiny::racafeUpdateCollapsible(session, seccion, abrir)
    })

    output$periodo_titulo <- shiny::renderText(periodo()$titulo)

    ## Cajas: valor del periodo y el del año anterior
    caja <- function(nombre, datos, columna, formato = "coma") {
      total <- function(desde, hasta) .valores(.en_periodo(datos, desde, hasta), columna)[[sucursal]]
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
    # El universo es la celda elegida y el conteo distingue cada apertura. En la vista de una trilladora siempre es
    # la suya, sin importar lo que envíe el navegador
    elegida <- function(sel) if (es_total) sel$col else sucursal
    abrir <- function(nombre, footer, encabezado, ui, server, ...) {
      universo <- shiny::reactiveVal(NULL)
      id_detalle <- paste0("detalle_", nombre)
      server(id_detalle, universo, periodo)
      list(footer = footer, modal_titulo_fn = encabezado,
           modal_pre_fn = function(sel) {
             universo(list(rubro = sel$id, sucursal = elegida(sel), apertura = sum(universo()$apertura, 1)))
           },
           # En la vista de una trilladora solo abre el año de análisis
           seleccion_permitida = function(sel) es_total || identical(sel$col, .columnas_anhos()[2]),
           modal_contenido_fn = function(sel) ui(session$ns(id_detalle)), ...)
    }
    titulo <- function(nombre, con_rubro = FALSE) {
      function(sel) {
        rubro <- if (con_rubro) if (sel$id == "TOTAL") "Todos los rubros" else sel$id
        .titulo_detalle(nombre, periodo(), rubro, .nombre_universo(elegida(sel)))
      }
    }
    nota <- function(nombre) {
      if (!es_total) nombre <- sub(" (de|y) la columna", "", nombre)
      paste("Seleccione un valor para ver el detalle de", nombre)
    }
    detalles <- list(
      proveedores = abrir("proveedores", nota("proveedores de la columna."), titulo("proveedores"),
        .proveedores_ui, .proveedores_server, titulo = .con_fuente("Indicadores de proveedores", "proveedores")),
      procedencia = abrir("procedencia", nota("procedencia de la columna."), titulo("procedencia"),
        .procedencia_ui, .procedencia_server, titulo = .con_fuente("Indicadores de procedencia", "procedencia")),
      superiores = abrir("superiores", nota("preparaciones de la columna."), titulo("preparaciones superiores"),
        .superiores_ui, .superiores_server, titulo = .con_fuente("Preparaciones superiores", "superiores")),
      costos_fijos = abrir("costos_fijos", nota("costos del rubro y la columna."),
        titulo("costos fijos (miles de $COP)", con_rubro = TRUE), .costos_fijos_ui, .costos_fijos_server),
      puntos_compra = abrir("puntos_compra", nota("costos del rubro y la columna."),
        titulo("costos de puntos de compra (miles de $COP)", con_rubro = TRUE), .puntos_compra_ui,
        .puntos_compra_server),
      ut_neta = abrir("ut_neta", nota("utilidad de la columna."), titulo("utilidad neta (miles de $COP)"),
        .utilidad_neta_ui, .utilidad_neta_server))

    tablas <- c(.tablas_consolidado, if (!es_total) .tablas_puntos(sucursal))
    lapply(names(tablas), function(nombre) {
      calcular <- function(p) tablas[[nombre]](function(datos) .en_periodo(datos, p$desde, p$hasta), p)
      anteriores <- shiny::reactive(calcular(.definir_periodo(periodo()$hasta_ant, periodo()$acumulado)))
      filas <- shiny::reactive({
        if (es_total) return(calcular(periodo()))
        # Con una sola trilladora la meta siempre es única
        lapply(.igualar_filas(calcular(periodo()), anteriores()), function(x) {
          if (length(x$meta) > 1) x$meta <- x$meta[[sucursal]]
          if (length(x$meta) && !is.finite(x$meta)) x$meta <- NULL
          x
        })
      })
      visibles <- shiny::reactive(.con_metas(filas()))
      # La nota lleva, en líneas aparte, las metas comunes y, si la tabla abre un detalle, cómo abrirlo
      nota <- shiny::reactive({
        texto <- c(.nota_metas(filas()), detalles[[nombre]]$footer)
        if (length(texto)) unname(texto)
      })
      datos <- shiny::reactive({
        if (!es_total) return(.textos_anhos(filas(), .igualar_filas(anteriores(), filas()), sucursal))
        textos <- lapply(visibles(), function(x) c(x$concepto, .formatear(x$valor, x$formato)))
        textos <- stats::setNames(as.data.frame(do.call(rbind, textos)), c("Concepto", .trilladoras, "TOTAL"))
        if (shiny::req(input$detalle) == "Total") textos[c("Concepto", "TOTAL")] else textos
      })
      especificaciones <- .especificaciones(visibles, sucursal)
      if (nombre %in% names(detalles)) {
        do.call(racafeModulos::TablaVancouverCeldas, c(utils::modifyList(detalles[[nombre]], list(footer = nota)),
          list(id = nombre, data = datos, id_col = "Concepto", col_specs = especificaciones,
               datos_fn = function(...) racafeModulos::TablaVancouverDatos(..., tabla_fn = .tabla_trilladoras))))
      } else {
        racafeModulos::TablaVancouver(nombre, data = datos, col_specs = especificaciones,
          tabla_fn = .tabla_trilladoras, sortable = FALSE, searchable = FALSE, descargable = FALSE, page_size = 50,
          footer = nota)
      }
    })

    ## Último cierre disponible ----
    if (!es_total) lapply(names(.tablas_cierre), function(nombre) {
      racafeModulos::TablaVancouver(nombre, data = shiny::reactive(.textos_cierre(.tablas_cierre[[nombre]], sucursal)),
        col_specs = list(Concepto = list(name = " ")), tabla_fn = .tabla_trilladoras, sortable = FALSE,
        searchable = FALSE, descargable = FALSE)
    })
  })
}
