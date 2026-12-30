# Descarga en las plantillas de Excel de data/ ----
# Cada valor se ubica por el título de la sección y el rótulo de la fila, no por la posición de la celda: en las
# plantillas se pueden mover, agregar o quitar filas y columnas y cambiar el formato. Las fórmulas se respetan.
# Si cambia el texto de un título o de un rótulo, se cambia igual aquí.

## Sección de cada tabla en las plantillas y rótulos distintos a los de la vista; NA no se descarga.
## Los conceptos que comparten rótulo se suman y "SECCIÓN|RÓTULO" envía la fila a otra sección
.destinos <- list(
  compras = c(seccion = "COMPRAS"),
  entradas = c(seccion = "ENTRADAS", "TOTAL" = "ENTRADAS REALIZADAS"),
  entradas_ind = c(seccion = "ENTRADAS", "MUNICIPIOS PARETO" = "NÚMERO DE PARETO"),
  produccion = c(seccion = "PRODUCCIÓN", "TOTAL" = "TOTAL PRODUCCIÓN"),
  despachos = c(seccion = "DESPACHOS", "TOTAL" = "TOTAL DESPACHOS"),
  superiores = c(seccion = "DESPACHOS",
                 "% PREPARACIONES SUPERIORES / TOTAL EXCELSOS" = "% PREPARACIONES SUPERIORES / TOTAL DE EXCELSOS"),
  oportunidad = c(seccion = "DESPACHOS"),
  rechazos = c(seccion = "RECHAZOS", "TOTAL" = "TOTAL RECHAZOS"),
  reclamos = c(seccion = "RECLAMOS", "TOTAL" = "TOTAL RECLAMOS"),
  ingresos = c(seccion = "INGRESOS", "TOTAL" = "TOTAL INGRESOS"),
  costos_fijos = c(seccion = "COSTOS FIJOS", "TOTAL" = "TOTAL COSTOS GESTIONABLES"),
  costos_variables = c(seccion = "VARIABLES MOVILIZACIÓN",
                       "ENERGÍA (KW)" = "VARIABLES ENERGÍA|KW CONSUMIDOS",
                       "COSTO DE ENERGÍA (MILES $COP)" = "VARIABLES ENERGÍA|COSTOS DE ENERGÍA",
                       "KW POR SACO" = "VARIABLES ENERGÍA|KW POR SACO",
                       "NÚMERO DE MOVILIZADORES" = "MOVILIZADORES",
                       "COSTO DE MOVILIZACIÓN (MILES $COP)" = "COSTOS DE MOVILIZACIÓN",
                       "COSTO DE MOVILIZACIÓN POR SACO ($COP)" = "COSTOS DE MOVILIZACIÓN POR SACO"),
  ut_operacional = c(seccion = "UTILIDAD OPERACIONAL", "TOTAL" = "UTILIDAD OPERACIONAL"),
  otros_ingresos = c(seccion = "OTROS INGRESOS", "TOTAL" = "OTROS INGRESOS"),
  # La plantilla solo tiene el total, que también se llama OTROS COSTOS
  otros_costos = c(seccion = "OTROS COSTOS", "TOTAL" = "OTROS COSTOS", "COSTOS DE RECHAZOS" = NA,
                   "COSTO DE CISCO" = NA, "OTROS COSTOS" = NA),
  puntos_compra = c(seccion = "COSTOS PUNTO DE COMPRA", "TOTAL" = "TOTAL COSTOS PUNTO DE COMPRA",
                    "MANTENIMIENTO SUCURSALES" = "FUNCIONAMIENTO", "SEGUROS SUCURSALES" = "FUNCIONAMIENTO",
                    "COSTOS DE VIAJE SUCURSALES" = "FUNCIONAMIENTO", "COSTOS LEGALES SUCURSALES" = "FUNCIONAMIENTO",
                    "ENERGÍA" = "OTROS VARIABLES"),
  ut_antes_corte = c(seccion = "UTILIDAD ANTES DEL CORTE", "TOTAL" = "UTILIDAD ANTES DEL CORTE"),
  cortes = c(seccion = "RESULTADO EN EL CORTE", "TOTAL" = "CORTES DE TRILLA"),
  ut_neta = c(seccion = "UTILIDAD NETA", "TOTAL" = "UTILIDAD NETA"),
  talento = c(seccion = "INDICADORES DE TALENTO HUMANO", "PLANTA DE PERSONAL TOTAL" = "PLANTA DE PERSONAL",
              "COSTO $ HORAS EXTRAS" = "COSTO HORAS EXTRAS"))

## Texto comparable: sin lo que va entre paréntesis, tildes, signos ni espacios sobrantes
.clave <- function(x) {
  racafeCore::LimpiarNombres(racafeCore::LimpiarCadena(gsub("\\([^)]*\\)", "", x), rem_numeros = FALSE))
}
.llave <- function(seccion, rotulo) paste(.clave(seccion), .clave(rotulo), sep = "|")

# Valores del informe ----
## Los mismos de la vista: una fila por rótulo de la plantilla y una columna por trilladora y total
.valores_trilladoras <- function(periodo, tablas = names(.destinos)) {
  leer <- function(datos) .en_periodo(datos, periodo$desde, periodo$hasta)
  oportunidad <- function(leer, periodo) {
    tipo <- if (periodo$acumulado) "ACUMULADO" else "MES"
    datos <- oportunidad_logistica[oportunidad_logistica$Periodo == tipo & oportunidad_logistica$Fecha == periodo$mes, ]
    list(.fila("OPORTUNIDAD LOGÍSTICA", .directo(datos, "Valor")))
  }
  valores <- lapply(tablas, function(tabla) {
    filas <- c(.tablas_consolidado, oportunidad = oportunidad)[[tabla]](leer, periodo)
    concepto <- vapply(filas, `[[`, "", "concepto")
    destino <- .destinos[[tabla]]
    rotulo <- ifelse(concepto %in% names(destino), destino[concepto], concepto)
    seccion <- ifelse(grepl("|", rotulo, fixed = TRUE), sub("[|].*", "", rotulo), destino[["seccion"]])
    valor <- do.call(rbind, lapply(filas, `[[`, "valor"))
    colnames(valor) <- c(.trilladoras, "TOTAL")
    rownames(valor) <- .llave(seccion, sub(".*[|]", "", rotulo))
    valor <- valor[!is.na(rotulo), , drop = FALSE]
    rowsum(valor, rownames(valor))
  })
  do.call(rbind, valores)
}

.valores_arenales <- function(periodo) {
  leer <- function(datos) .en_periodo(datos, periodo$desde, periodo$hasta)
  sumar <- function(seccion, datos, detalle, columna = "Valor") {
    if (!nrow(datos)) return(NULL)
    x <- tapply(datos[[columna]], datos[[detalle]], sum, na.rm = TRUE)
    stats::setNames(as.vector(x), .llave(seccion, names(x)))
  }
  entradas <- leer(entradas_arenales)
  pyg <- leer(pyg_arenales)
  categoria <- function(x) pyg[pyg$Categoria == x, ]
  resultado <- colSums(leer(utilidad_arenales)[c("UtBruta", "UtOperacional", "UtAntesImpuesto", "Impuesto", "UtNeta")])
  resumen <- c("UTILIDAD BRUTA", "UTILIDAD OPERACIONAL", "UTILIDAD ANTES DE IMPUESTOS", "IMPUESTO DE RENTA",
               "UTILIDAD NETA")
  c(sumar("ENTRADAS PROPIAS", entradas[entradas$Tipo == "PROPIAS", ], "Item"),
    sumar("ENTRADAS TRASLADADAS", entradas[entradas$Tipo == "TRASLADADAS", ], "Item"),
    sumar("DESPACHOS", leer(despachos_arenales), "Item"),
    sumar("FACTURACIÓN", leer(facturacion_arenales), "Producto", "Sacos"),
    sumar("RECHAZOS", leer(rechazos_arenales), "Producto"),
    sumar("INGRESOS", categoria("INGRESOS"), "Producto"),
    sumar("COSTOS DE VENTA", categoria("COSTOS"), "Producto"),
    sumar("COSTOS OPERACIONALES", categoria("COSTOS OPERACIONALES"), "Rubro"),
    sumar("OTROS INGRESOS", categoria("OTROS INGRESOS"), "Rubro"),
    sumar("OTROS COSTOS", categoria("OTROS GASTOS"), "Rubro"),
    stats::setNames(resultado, .llave(resumen, resumen)))
}

## Una columna por mes, de enero al mes de análisis, y el acumulado
.valores_por_mes <- function(mes, valores) {
  meses <- seq(racafeCore::PrimerDia(mes, uni = "year"), mes, by = "month")
  columnas <- c(lapply(meses, function(x) valores(.definir_periodo(x, FALSE))),
                list(valores(.definir_periodo(mes, TRUE))))
  llaves <- unique(unlist(lapply(columnas, names)))
  matrix(unlist(lapply(columnas, function(x) x[llaves])), length(llaves),
         dimnames = list(llaves, c(as.integer(format(meses, "%m")), "ACUM")))
}

# Escritura en la plantilla ----
## Ubica los títulos de las columnas: las trilladoras o los doce meses que van antes de cada acumulado.
## El primer grupo es el año de análisis y el segundo, el anterior
.columnas_plantilla <- function(celdas, por_mes) {
  if (por_mes) {
    fila <- which(rowSums(array(grepl("ACUM", celdas), dim(celdas))) > 0)[1]
    acumulados <- which(grepl("ACUM", celdas[fila, ]))
    grupos <- lapply(acumulados, function(x) stats::setNames(x - 12:0, c(1:12, "ACUM")))
  } else {
    titulos <- c(.trilladoras, "TOTAL")
    claves <- array(.clave(celdas), dim(celdas))
    fila <- which(apply(claves, 1, function(x) all(.clave(titulos) %in% x)))[1]
    posiciones <- lapply(.clave(titulos), function(x) which(claves[fila, ] == x))
    grupos <- lapply(1:2, function(i) stats::setNames(vapply(posiciones, `[`, 1L, i), titulos))
  }
  if (is.na(fila) || length(grupos) != 2 || anyNA(unlist(grupos)) || min(unlist(grupos)) < 2) {
    stop("no se encuentran los títulos de las columnas de los dos años", call. = FALSE)
  }
  list(fila = fila, grupos = grupos)
}

## Separa posiciones en tramos seguidos y con el mismo patrón
.seguidos <- function(x, patron = rep("", length(x))) {
  split(x, cumsum(c(TRUE, diff(x) != 1 | patron[-1] != patron[-length(patron)])[seq_along(x)]))
}

## Escribe los valores de los dos años en una hoja y devuelve las llaves con valor que no tienen fila
.llenar_hoja <- function(wb, hoja, mes, vigente, anterior, por_mes) {
  if (!hoja %in% wb$get_sheet_names()) stop("falta la hoja ", hoja, call. = FALSE)
  celdas <- as.matrix(openxlsx2::wb_to_df(wb, hoja, col_names = FALSE, show_formula = TRUE,
                                          skip_empty_rows = FALSE, skip_empty_cols = FALSE))
  celdas[is.na(celdas)] <- ""
  libre <- array(!nzchar(trimws(celdas)) | grepl("^-?[0-9.]+$", celdas), dim(celdas))
  # La fecha del informe es la celda que calcula el último mes cerrado
  fecha <- which(array(grepl("TODAY()", celdas, fixed = TRUE), dim(celdas)), arr.ind = TRUE)
  if (nrow(fecha)) wb$add_data(hoja, mes, start_row = fecha[1, 1], start_col = fecha[1, 2], col_names = FALSE)

  titulos <- .columnas_plantilla(celdas, por_mes)
  sin_fila <- character()
  for (i in 1:2) {
    valores <- list(vigente, anterior)[[i]]
    columnas <- titulos$grupos[[i]]
    # Los rótulos están a la izquierda de los valores; los del segundo año pueden ser los mismos del primero
    con_texto <- which(nzchar(trimws(celdas[titulos$fila, seq_len(min(columnas) - 1)])))
    con_texto <- setdiff(con_texto, unlist(titulos$grupos))
    rotulos <- celdas[, max(con_texto)]
    # Una sección empieza donde se repiten los títulos de las columnas
    titulo <- paste0(openxlsx2::int2col(columnas[[1]]), titulos$fila)
    encabezado <- gsub("$", "", celdas[, columnas[[1]]], fixed = TRUE) == titulo
    encabezado[titulos$fila] <- TRUE
    seccion <- rotulos[c(NA, which(encabezado))[cumsum(encabezado) + 1]]
    llaves <- ifelse(encabezado | is.na(seccion) | !nzchar(trimws(rotulos)), NA, .llave(seccion, rotulos))

    con_valor <- rownames(valores)[rowSums(valores != 0, na.rm = TRUE) > 0]
    sin_fila <- union(sin_fila, setdiff(con_valor, llaves))
    valores <- valores[rownames(valores) %in% llaves, , drop = FALSE]
    filas <- match(rownames(valores), llaves)
    columnas <- columnas[colnames(valores)]
    datos <- matrix(NA_real_, nrow(celdas), ncol(celdas))
    datos[filas, columnas] <- valores
    datos[!is.finite(datos) | !libre] <- NA

    # Las filas seguidas con las mismas columnas se escriben de una sola vez
    ocupadas <- !is.na(datos)
    filas <- which(rowSums(ocupadas) > 0)
    patron <- apply(ocupadas[filas, , drop = FALSE], 1, function(x) paste(which(x), collapse = " "))
    for (grupo in .seguidos(filas, patron)) {
      for (columna in .seguidos(which(ocupadas[grupo[1], ]))) {
        wb$add_data(hoja, datos[grupo, columna, drop = FALSE], start_row = grupo[1], start_col = columna[1],
                    col_names = FALSE)
      }
    }
  }
  sin_fila
}

## Detalle de los costos fijos del año, en pesos
.hoja_costos <- function(mes, sucursal = NULL) {
  anual <- .definir_periodo(mes, TRUE)
  datos <- .en_periodo(costos_fijos, anual$desde, anual$hasta)
  if (!is.null(sucursal)) datos <- datos[datos$Sucursal == sucursal, ]
  datos <- data.frame(Sucursal = datos$Sucursal, Fecha = datos$Fecha, Item = .sin_clasificar(datos$Grupo),
                      Detalle = .sin_clasificar(datos$Subgrupo), Valor = datos$Valor,
                      PresupuestoMes = datos$Presupuesto)
  datos$CumplimientoMes <- ifelse(datos$PresupuestoMes %in% 0, NA, datos$Valor / datos$PresupuestoMes)
  datos <- datos[order(datos$Sucursal, datos$Fecha, datos$Item, datos$Detalle), ]
  if (is.null(sucursal)) datos else datos[-1]
}

## Formación de la utilidad neta por mes, en pesos; los costos van en negativo
.hoja_utilidad <- function(mes, sucursal) {
  anual <- .definir_periodo(mes, TRUE)
  datos <- .en_periodo(utilidad, anual$desde, anual$hasta)
  datos <- as.data.frame(datos[datos$Sucursal == sucursal, ])
  costos <- c("CostosFijos", "CostosVariables", "OtrosCostos", "PuntosCompra")
  datos[costos] <- -datos[costos]
  datos[order(datos$Fecha), c("Fecha", names(.conceptos_pyg))]
}

# Archivo de una vista; devuelve los conceptos con valor que la plantilla no tiene ----
.descargar_informe <- function(id, mes, archivo) {
  anterior <- .definir_periodo(mes, FALSE)$hasta_ant
  plantilla <- switch(id, consolidado = "Acumulado", arenales = "Arenales", "Trilladoras")
  wb <- openxlsx2::wb_load(sprintf("data/Plantilla%s.xlsx", plantilla))
  if (id == "consolidado") {
    sin_fila <- lapply(c(FALSE, TRUE), function(acumulado) {
      .llenar_hoja(wb, if (acumulado) "Consolidado Acumulado" else "Consolidado Mensual", mes,
                   .valores_trilladoras(.definir_periodo(mes, acumulado)),
                   .valores_trilladoras(.definir_periodo(anterior, acumulado)), por_mes = FALSE)
    })
    wb$add_data("Costos", .hoja_costos(mes))
  } else {
    sucursal <- toupper(.secciones[[id]])
    valores <- if (id == "arenales") .valores_arenales else function(periodo) {
      # Esta plantilla no tiene los indicadores de proveedores y municipios
      .valores_trilladoras(periodo, setdiff(names(.destinos), "entradas_ind"))[, sucursal]
    }
    sin_fila <- .llenar_hoja(wb, "Informe de Gestion", mes, .valores_por_mes(mes, valores),
                             .valores_por_mes(anterior, valores), por_mes = TRUE)
    if (id != "arenales") {
      wb$add_data("Utilidad", .hoja_utilidad(mes, sucursal))
      wb$add_data("Costos", .hoja_costos(mes, sucursal))
    }
  }
  # Las fórmulas se recalculan al abrir el archivo
  wb$workbook$calcPr <- '<calcPr fullCalcOnLoad="1"/>'
  openxlsx2::wb_save(wb, archivo)
  unique(unlist(sin_fila))
}
