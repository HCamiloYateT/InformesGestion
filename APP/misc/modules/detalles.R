# Estructura común de los detalles ----
# Todos llevan, en este orden: cajas con nota, filtros a la izquierda, descarga a la derecha y contenido.
# Usan el periodo elegido en la vista y se descargan en Excel con una hoja de notas

# Datos ----
## Registros del periodo de una sucursal o de todas las trilladoras
.universo <- function(datos, periodo, sucursal) {
  datos <- .en_periodo(datos, periodo$desde, periodo$hasta)
  datos[sucursal == "TOTAL" | datos$Sucursal == sucursal, ]
}

# El umbral es el de .pareto() en DataPrep.R
.umbral_pareto <- 0.81
## Ordena de mayor a menor y agrega participación, acumulado y Pareto; los empates van en orden alfabético
.clasificar <- function(datos) {
  datos <- datos[order(-datos$Kilos, datos$Origen, method = "radix"), ]
  total <- sum(datos$Kilos)
  datos$Participacion <- if (total > 0) datos$Kilos / total else rep(NA_real_, nrow(datos))
  datos$Acumulado <- cumsum(datos$Participacion)
  datos$Pareto <- ifelse(seq_len(nrow(datos)) <= sum(datos$Acumulado < .umbral_pareto, na.rm = TRUE), "Sí", "No")
  datos
}

# UI ----
.nombre_universo <- function(sucursal) if (sucursal == "TOTAL") "Todas las trilladoras" else sucursal

.titulo_detalle <- function(nombre, periodo, ...) {
  # Dentro de una etiqueta, interactions.js no cambia las mayúsculas del rubro
  shiny::span(paste0("Detalle de ", nombre, " \u2013 ", paste(c(...), collapse = ", "), ". ", periodo$titulo))
}

## Preloader de una descarga; `id` es el ID completo del botón
.preloader_descarga <- function(id) {
  racafeShiny::racafeLoaderUI(startup = FALSE, busy = FALSE, triggers = c(descargar = id),
    animaciones = list(descargar = racafeShiny::racafePreloaderAnimado("descargar", "Descargando")))
}

## `cajas` trae el título y el icono de cada una; `metodologia`, los textos de la ayuda junto a los filtros
.detalle_ui <- function(ns, cajas, filtros, ..., metodologia = NULL) {
  shiny::tagList(
    shiny::fluidRow(lapply(names(cajas), function(x) {
      shiny::column(12, class = "col-md-6 col-lg-3", racafeModulos::cajaValor_ui(ns(x), icono = cajas[[x]][[2]],
        texto = cajas[[x]][[1]], mostrar_boton = FALSE, compact = TRUE,
        footer = shiny::uiOutput(ns(paste0(x, "_nota")), inline = TRUE)))
    })),
    racafeForms::racafeActionBar(
      left = shiny::div(class = "d-flex flex-wrap align-items-center", style = "gap:10px;", filtros,
        if (length(metodologia)) .ayuda("Metodología", metodologia)),
      right = shiny::tagAppendAttributes(title = "Descargar en Excel", `aria-label` = "Descargar en Excel",
        racafeForms::racafeButtonDownload("excel", NULL, icon = "circle-down", variant = "ghost", size = "md",
                                          ns = ns))),
    .preloader_descarga(ns("excel")),
    shiny::uiOutput(ns("vacio")),
    # Con pocas filas, la ayuda abierta quedaría cortada por el borde del detalle
    if (length(metodologia)) shiny::div(style = "min-height:380px;", ...) else shiny::tagList(...))
}

.buscador <- function(ns, texto) {
  htmltools::tagAppendAttributes(class = "mb-0", racafeForms::racafeInputText(
    "buscar", NULL, placeholder = texto, width = "260px", ns = ns))
}

## Nota con el tamaño de las notas de las tablas
.nota <- function(...) racafeForms::racafeNoticeList(c(...), variant = "footnote", font_size = 12)

## Tabla de un detalle; el buscador, los filtros y la descarga son los del detalle.
## Las largas van completas, con desplazamiento y el encabezado siempre visible
.tabla_ui <- function(id, titulo = NULL, footer = NULL, larga = FALSE) {
  tabla <- racafeModulos::TablaVancouverUI(id, titulo, footer = footer, searchable = FALSE, descargable = FALSE)
  if (!larga) return(tabla)
  shiny::div(class = "tabla-larga", tabla, shiny::tags$style(shiny::HTML(paste(
    '.tabla-larga [id$="-tabla-tabla"]{max-height:480px;overflow:auto;}',
    ".tabla-larga div:has(>table){overflow:visible!important;}",
    ".tabla-larga thead{position:sticky;top:0;z-index:1;background:#fff;}"))))
}
.sin_paginas <- 1e5

## Agrega o quita un elemento de los expandidos
.alternar <- function(abiertos, id) if (id %in% abiertos) setdiff(abiertos, id) else c(abiertos, id)

## Botón de las tablas con desplegables, que siempre empiezan contraídas.
## Si hay algo abierto lo contrae todo; si no, abre lo que devuelva `todos`
.boton_plegar <- function(ns) {
  shiny::div(class = "text-right my-2",
             racafeForms::racafeButton("plegar", "Expandir / Contraer todo", variant = "secondary", ns = ns))
}
.plegar_server <- function(abiertos, todos) {
  input <- shiny::getDefaultReactiveDomain()$input
  shiny::observeEvent(input$plegar, abiertos(if (length(abiertos())) character() else todos()))
}

# Server ----
## `valores` y `notas` traen los textos de las cajas ya con formato, o NULL si no hay registros
.cajas_server <- function(nombres, valores, notas) {
  output <- shiny::getDefaultReactiveDomain()$output
  lapply(nombres, function(x) {
    racafeModulos::cajaValor_server(x, shiny::reactive(valores()[[x]]), formato = "coma",
                                    formatear = function(valor) if (length(valor)) valor else "\u2014")
    output[[paste0(x, "_nota")]] <- racafeShiny::racafeRenderUI(
      if (!is.null(valores())) notas()[[x]])
  })
  output$vacio <- racafeShiny::racafeRenderUI(
    if (is.null(valores())) racafeForms::racafeNoticeList("No hay registros en el periodo."))
}

## Texto con la variación al final, en su color
.con_cambio <- function(texto, cambio, formato = "coma", bueno = 1) {
  if (!is.finite(cambio)) return(texto)
  shiny::tagList(paste0(texto, " "),
                 .resaltar(paste0("(", .texto_cambio(cambio, formato), ")"), .color_cambio(cambio, bueno)))
}

## Valor del mismo periodo del año anterior y su variación
.nota_anterior <- function(valor, anterior, periodo, formato = "coma", bueno = 1) {
  # Al abrir el detalle del año anterior, el previo a ese no está cargado y no es cero
  if (periodo$desde_ant < fecha_ini) return(paste0(periodo$anho_ant, ": sin datos"))
  .con_cambio(paste0(periodo$anho_ant, ": ", .formatear(anterior, formato)), .dividir(valor - anterior, anterior),
              bueno = bueno)
}

.anterior <- function(datos, periodo, sucursal, columna = "Valor") {
  .valores(.en_periodo(datos, periodo$desde_ant, periodo$hasta_ant), columna)[[sucursal]]
}

.contiene <- function(texto, ...) {
  texto <- toupper(trimws(.texto(texto)))
  Reduce(`|`, lapply(list(...), function(x) grepl(texto, toupper(x), fixed = TRUE)))
}

.nombre_archivo <- function(prefijo, sucursal) {
  sprintf("%s_%s_%s.xlsx", prefijo, gsub(" ", "", .clave(.nombre_universo(sucursal))),
          format(Sys.time(), "%Y%m%d_%H%M%S"))
}

## Libro con una tabla por hoja; los porcentajes quedan como números.
## Las hojas de `decimales` mezclan unidades: los valores menores de mil llevan dos decimales
.guardar_excel <- function(hojas, archivo, decimales = character()) {
  wb <- openxlsx2::wb_workbook()
  for (hoja in names(hojas)) {
    datos <- hojas[[hoja]]
    wb$add_worksheet(hoja)$add_data(hoja, datos, na.strings = "")
    wb$add_font(hoja, openxlsx2::wb_dims(rows = 1, cols = seq_along(datos)), bold = TRUE)
    for (columna in names(datos)[vapply(datos, is.numeric, NA)]) {
      if (nrow(datos)) wb$add_numfmt(hoja, openxlsx2::wb_dims(x = datos, cols = columna, select = "data"),
                                     if (grepl("%", columna)) "0.00%" else
                                       if (hoja %in% decimales) "[<1000]#,##0.00;#,##0" else "#,##0")
    }
    wb$set_col_widths(hoja, seq_along(datos), widths = "auto")
  }
  openxlsx2::wb_save(wb, archivo)
}

.nota_excel <- function(periodo, sucursal, ...) {
  data.frame(Nota = c(paste("Sucursal:", .nombre_universo(sucursal)), paste("Periodo:", periodo$titulo), ...))
}

# Tablas ----
## Columna de una tabla: los valores conservan su tipo para ordenar y se les da formato al dibujar
.especificar <- function(nombre, tipo = "texto", ...) {
  formato <- c(kilos = "coma", porcentaje = "porcentaje", miles = "miles")[tipo]
  celda <- if (!is.na(formato)) list(cell = function(valor, ...) .formatear(valor, formato))
  c(list(name = nombre), celda, list(...))
}
.marca_pareto <- function(valor, ...) if (identical(valor, "Sí")) list(color = "#1A7A5E", fontWeight = "bold")

## Filtro por condición Pareto
.selector_pareto <- function(id) .botones(id, c("Todos", "Pareto", "No Pareto"))
.filtrar_pareto <- function(datos, condicion) {
  if (.texto(condicion) %in% c("", "Todos")) datos else datos[(datos$Pareto == "Sí") == (condicion == "Pareto"), ]
}

.nota_pareto <- function(datos) {
  paste("Concentran", .porcentaje(sum(datos$Participacion[datos$Pareto == "Sí"])), "de los kilos")
}
