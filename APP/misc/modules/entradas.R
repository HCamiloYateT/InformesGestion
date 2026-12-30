# Detalle de proveedores y de procedencia de las entradas ----
# Ambos salen de entradas_origen con los mismos kilos, orden y Pareto de los indicadores del Consolidado.
# El umbral del Pareto está solo en DataPrep: aquí se marcan los primeros del orden, según la cantidad publicada
.sin_procedencia <- "SIN PROCEDENCIA IDENTIFICADA"

# Datos ----
## Entradas del periodo de una sucursal o de todas las trilladoras
.entradas_universo <- function(datos, periodo, sucursal) {
  datos <- .en_periodo(datos, periodo$desde, periodo$hasta)
  datos[sucursal == "TOTAL" | datos$Sucursal == sucursal, ]
}

## Ordena de mayor a menor y agrega participación, acumulado y Pareto; los empates van en orden alfabético
.clasificar <- function(datos, tipo, periodo, sucursal) {
  datos <- datos[order(-datos$Kilos, datos$Origen, method = "radix"), ]
  total <- sum(datos$Kilos)
  datos$Participacion <- if (total > 0) datos$Kilos / total else rep(NA_real_, nrow(datos))
  datos$Acumulado <- cumsum(datos$Participacion)
  pareto <- .del_periodo(paretos[paretos$Tipo == tipo & paretos$Sucursal == sucursal, ], periodo)
  datos$Pareto <- ifelse(seq_len(nrow(datos)) <= sum(pareto$Pareto), "Sí", "No")
  datos
}

.detalle_proveedores <- function(periodo, sucursal) {
  datos <- .entradas_universo(entradas_origen, periodo, sucursal)
  puntaje <- as.data.frame(.entradas_universo(score_mensual, periodo, sucursal))
  if (!nrow(datos)) return(NULL)
  ## En el acumulado cuenta el mayor score mensual de cada proveedor en la sucursal
  llave <- interaction(puntaje$Sucursal, puntaje$Proveedor, drop = TRUE)
  puntaje$Score <- stats::ave(puntaje$Score, llave, FUN = max)
  kilos <- rowsum(cbind(Kilos = datos$Kilos), datos$Proveedor)
  score <- rowsum(cbind(Kilos = puntaje$Kilos, Puntos = puntaje$Kilos * puntaje$Score), puntaje$Proveedor)
  origen <- rownames(kilos)
  # Un proveedor puede estar registrado con más de una identificación
  identificacion <- tapply(datos$Identificacion, datos$Proveedor, function(x) paste(sort(unique(x)), collapse = " / "))
  resultado <- data.frame(Origen = origen, Identificacion = as.vector(identificacion[origen]), Kilos = kilos[, "Kilos"],
                          Score = score[origen, "Puntos"] / score[origen, "Kilos"],
                          Estimado = origen %in% puntaje$Proveedor[puntaje$Estimado])
  .clasificar(resultado, "PROVEEDORES", periodo, sucursal)
}

.detalle_procedencia <- function(periodo, sucursal) {
  datos <- .entradas_universo(entradas_origen, periodo, sucursal)
  if (!nrow(datos)) return(NULL)
  datos$Origen <- as.character(datos$CodMun)
  datos$Origen[is.na(datos$Origen)] <- "SIN CÓDIGO"
  kilos <- rowsum(cbind(Kilos = datos$Kilos), datos$Origen)
  proveedores <- tapply(datos$Proveedor, datos$Origen, function(x) length(unique(x)))
  lugar <- datos[match(rownames(kilos), datos$Origen), ]
  conocido <- !is.na(lugar$Municipio)
  coordenada <- function(x, desde, hasta) {
    x <- suppressWarnings(as.numeric(x))
    ifelse(!is.na(x) & x >= desde & x <= hasta, x, NA)
  }
  resultado <- data.frame(
    Origen = rownames(kilos), Kilos = kilos[, "Kilos"], Proveedores = as.vector(proveedores[rownames(kilos)]),
    Dane = ifelse(conocido, sprintf("%05.0f", lugar$CodMun), NA),
    Departamento = ifelse(conocido, lugar$Departamento, .sin_procedencia),
    Municipio = ifelse(conocido, lugar$Municipio,
                       ifelse(is.na(lugar$CodMun), "SIN CÓDIGO", paste("CÓDIGO", lugar$CodMun))),
    # Fuera de los límites de Colombia la coordenada no es válida
    Lat = coordenada(lugar$lat, -4.3, 13.5), Lng = coordenada(lugar$lng, -82, -66.8))
  resultado[is.na(resultado$Lat) | is.na(resultado$Lng), c("Lat", "Lng")] <- NA
  resultado <- .clasificar(resultado, "MUNICIPIOS", periodo, sucursal)
  ## Los proveedores de un departamento se cuentan una sola vez
  departamento <- resultado$Departamento[match(datos$Origen, resultado$Origen)]
  unicos <- tapply(datos$Proveedor, departamento, function(x) length(unique(x)))
  suma <- rowsum(cbind(Kilos = resultado$Kilos, Participacion = resultado$Participacion), resultado$Departamento)
  departamentos <- data.frame(Departamento = rownames(suma), suma, Proveedores = as.vector(unicos[rownames(suma)]))
  departamentos <- departamentos[order(departamentos$Departamento == .sin_procedencia, -departamentos$Kilos), ]
  list(municipios = resultado, departamentos = departamentos, proveedores = length(unique(datos$Proveedor)))
}

# Presentación ----
.nombre_universo <- function(sucursal) if (sucursal == "TOTAL") "Consolidado nacional" else sucursal

.nombre_archivo <- function(prefijo, sucursal) {
  sprintf("%s_%s_%s.xlsx", prefijo, gsub(" ", "", .clave(sucursal)), format(Sys.time(), "%Y%m%d_%H%M%S"))
}

## Libro con una tabla por hoja; los porcentajes quedan como números
.guardar_excel <- function(hojas, archivo) {
  wb <- openxlsx2::wb_workbook()
  for (hoja in names(hojas)) {
    datos <- hojas[[hoja]]
    wb$add_worksheet(hoja)$add_data(hoja, datos, na.strings = "")
    wb$add_font(hoja, openxlsx2::wb_dims(rows = 1, cols = seq_along(datos)), bold = TRUE)
    for (columna in names(datos)[vapply(datos, is.numeric, NA)]) {
      if (nrow(datos)) wb$add_numfmt(hoja, openxlsx2::wb_dims(x = datos, cols = columna, select = "data"),
                                     if (grepl("%", columna)) "0.00%" else "#,##0")
    }
    wb$set_col_widths(hoja, seq_along(datos), widths = "auto")
  }
  openxlsx2::wb_save(wb, archivo)
}

.nota_excel <- function(periodo, sucursal, total, ...) {
  data.frame(Nota = c(paste("Universo:", .nombre_universo(sucursal)), paste("Periodo:", periodo$titulo),
                      paste("Entradas del universo (kg):", .formatear(total, "coma")), ...))
}

.indicadores <- function(...) {
  valores <- c(...)
  tarjetas <- lapply(names(valores), function(x) racafeForms::racafeMetric(valores[[x]], x, padding = "compact"))
  do.call(racafeForms::racafeMetricGrid, c(tarjetas, columns = 4L))
}

## La tabla de entradas viene del resumen diario y el detalle, de los tiquetes: se avisa si no son iguales
.nota_conciliacion <- function(periodo, sucursal, total) {
  resumen <- .valores(.en_periodo(entradas, periodo$desde, periodo$hasta), "Kilos")[[sucursal]]
  if (abs(resumen - total) >= 1) {
    sprintf("La tabla de Entradas registra %s kg en el resumen diario; el detalle suma %s kg de los tiquetes.",
            .formatear(resumen, "coma"), .formatear(total, "coma"))
  }
}

.especificar <- function(nombre, tipo = "texto", ...) {
  formato <- switch(tipo, kilos = list(digits = 0), porcentaje = list(digits = 2, percent = TRUE))
  c(list(name = nombre, format = if (!is.null(formato)) list(cell = formato)), list(...))
}
.marca_pareto <- function(valor, ...) if (identical(valor, "Sí")) list(color = "#1A7A5E", fontWeight = "bold")

## Selector de condición Pareto y su filtro
.selector_pareto <- function(id) {
  filtro <- racafeShiny::BotonesRadiales(id, choices = c("Todos", "Pareto", "No Pareto"), color_activo = "#DA291C",
                                         size = "sm")
  htmltools::tagQuery(filtro)$find(".form-group")$addClass("mb-0")$allTags()
}
.filtrar_pareto <- function(datos, condicion) {
  if (.texto(condicion) %in% c("", "Todos")) datos else datos[(datos$Pareto == "Sí") == (condicion == "Pareto"), ]
}

# Proveedores ----
.proveedores_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("resumen")),
    racafeForms::racafeActionBar(
      left = shiny::div(class = "d-flex flex-wrap align-items-center", style = "gap:10px;",
        htmltools::tagAppendAttributes(class = "mb-0", racafeForms::racafeInputText(
          "buscar", NULL, placeholder = "Buscar identificación o proveedor", width = "300px", ns = ns)),
        .selector_pareto(ns("pareto"))),
      right = racafeForms::racafeButtonDownload("excel", "Descargar XLSX", ns = ns)),
    racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE))
}

.proveedores_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    detalle <- shiny::reactive(.detalle_proveedores(periodo(), shiny::req(universo())$sucursal))
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)

    ## Los filtros no cambian la participación, el acumulado ni el Pareto del universo
    visibles <- shiny::reactive({
      datos <- .filtrar_pareto(shiny::req(detalle()), input$pareto)
      texto <- toupper(trimws(.texto(buscar())))
      if (nzchar(texto)) {
        datos <- datos[grepl(texto, toupper(datos$Origen), fixed = TRUE) |
                         grepl(texto, datos$Identificacion, fixed = TRUE), ]
      }
      datos
    })

    output$resumen <- racafeShiny::racafeRenderUI({
      datos <- detalle()
      if (is.null(datos)) return(racafeForms::racafeNoticeList("No hay entradas para este universo."))
      .indicadores("Entradas (kg)" = .formatear(sum(datos$Kilos), "coma"),
                   "Proveedores" = .formatear(nrow(datos), "coma"),
                   "Proveedores Pareto" = .formatear(sum(datos$Pareto == "Sí"), "coma"),
                   "Score ponderado" = .formatear(stats::weighted.mean(datos$Score, datos$Kilos), "coma"))
    })

    especificaciones <- list(
      Identificacion = .especificar("Identificación", align = "left"),
      Origen = .especificar("Proveedor", align = "left"),
      Kilos = .especificar("Entradas (kg)", "kilos", align = "right"),
      Participacion = .especificar("Participación (%)", align = "right", cell = function(valor, ...) {
        mayor <- max(detalle()$Participacion)
        ancho <- if (is.finite(valor) && mayor > 0) max(100 * valor / mayor, 0) else 0
        shiny::tags$div(.formatear(valor, "porcentaje"), style = sprintf(
          "background:linear-gradient(90deg,#CED4DA %1$.1f%%,transparent %1$.1f%%);padding:0 4px;", ancho))
      }),
      Acumulado = .especificar("Acumulado (%)", "porcentaje", align = "right"),
      Score = .especificar("Score", "kilos", align = "right"),
      Pareto = .especificar("Pareto", align = "center", style = .marca_pareto))

    racafeModulos::TablaVancouver("tabla", data = shiny::reactive(visibles()[names(especificaciones)]),
      col_specs = especificaciones, searchable = FALSE, descargable = FALSE, page_size = 15,
      footer = shiny::reactive({
        datos <- shiny::req(detalle())
        filas <- visibles()
        c(sprintf("Total del universo: %s kg de %s proveedores.", .formatear(sum(datos$Kilos), "coma"),
                  .formatear(nrow(datos), "coma")),
          sprintf("Registros visibles: %s de %s, con %s kg (%s del universo).", .formatear(nrow(filas), "coma"),
                  .formatear(nrow(datos), "coma"), .formatear(sum(filas$Kilos), "coma"),
                  .formatear(sum(filas$Participacion), "porcentaje")),
          "El acumulado sigue el orden de mayor a menor entrada, aunque se ordene o filtre la tabla.",
          sprintf("La barra compara con el mayor proveedor del universo (%s).",
                  .formatear(max(datos$Participacion), "porcentaje")),
          if (any(datos$Estimado)) sprintf("%s proveedores no tienen score y usan el estimado de su sucursal.",
                                           .formatear(sum(datos$Estimado), "coma")),
          .nota_conciliacion(periodo(), universo()$sucursal, sum(datos$Kilos)))
      }))

    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("Proveedores", universo()$sucursal),
      content = function(file) {
        datos <- visibles()
        tabla <- stats::setNames(datos[c(names(especificaciones), "Estimado")],
                                 c(vapply(especificaciones, `[[`, "", "name"), "Score estimado"))
        tabla[["Score estimado"]] <- ifelse(datos$Estimado, "Sí", "No")
        .guardar_excel(list(Proveedores = tabla, Nota = .nota_excel(
          periodo(), universo()$sucursal, sum(detalle()$Kilos),
          paste("Filtro Pareto:", input$pareto), paste("Búsqueda:", .texto(buscar())),
          "La participación, el acumulado y el Pareto son los del universo completo.")), file)
      })
  })
}

# Procedencia ----
.procedencia_ui <- function(id) {
  ns <- shiny::NS(id)
  lista <- function(nombre, vacio) {
    htmltools::tagAppendAttributes(class = "mb-0", racafeForms::racafeInputSelect(
      nombre, NULL, choices = character(), empty_label = vacio, uppercase = FALSE, width = "220px", ns = ns))
  }
  shiny::tagList(
    shiny::uiOutput(ns("resumen")),
    racafeForms::racafeActionBar(
      left = shiny::div(class = "d-flex flex-wrap align-items-center", style = "gap:10px;",
                        lista("departamento", "Todos los departamentos"), lista("municipio", "Ubicar un municipio"),
                        .selector_pareto(ns("pareto")),
                        racafeForms::racafeButton("restablecer", "Restablecer", variant = "secondary", ns = ns)),
      right = racafeForms::racafeButtonDownload("excel", "Descargar XLSX", ns = ns)),
    shiny::fluidRow(
      shiny::column(12, class = "col-lg-5 mb-3", leaflet::leafletOutput(ns("mapa"), height = "400px")),
      shiny::column(12, class = "col-lg-7",
        shiny::div(style = "max-height:400px;overflow:auto;",
          racafeModulos::TablaVancouverUI(ns("tabla"), searchable = FALSE, descargable = FALSE, sortable = FALSE,
            footer = "Seleccione un departamento para ver sus municipios y un municipio para ubicarlo en el mapa.")))),
    shiny::uiOutput(ns("notas")))
}

## Texto de un municipio en el mapa
.ficha_municipio <- function(datos) {
  escapar <- htmltools::htmlEscape
  sprintf(paste0("<b>%s</b><br>%s<br>Entradas: %s kg<br>Participación: %s<br>Proveedores: %s<br>Pareto: %s"),
          escapar(datos$Municipio), escapar(datos$Departamento), .formatear(datos$Kilos, "coma"),
          .formatear(datos$Participacion, "porcentaje"), .formatear(datos$Proveedores, "coma"), datos$Pareto)
}

## Capas de calor y municipios. La intensidad se compara siempre con el mayor municipio del universo
.capas_mapa <- function(mapa, datos, mayor) {
  mapa <- leaflet::clearGroup(leaflet::clearGroup(mapa, "Calor"), "Municipios")
  datos <- datos[!is.na(datos$Lat) & datos$Kilos > 0, ]
  if (!nrow(datos)) return(mapa)
  mapa <- leaflet.extras::addHeatmap(mapa, lng = datos$Lng, lat = datos$Lat, intensity = datos$Kilos / mayor,
    max = 1, maxZoom = 0, minOpacity = 0.25, radius = 22, blur = 18, gradient = .colores_calor, group = "Calor")
  leaflet::addCircleMarkers(mapa, lng = datos$Lng, lat = datos$Lat, layerId = datos$Origen, group = "Municipios",
    radius = 3 + 9 * sqrt(datos$Kilos / mayor), weight = 1, color = "#495057", fillOpacity = 0.15,
    label = datos$Municipio)
}
.colores_calor <- c("#FDE0C5", "#F8A07E", "#EB4A40", "#A01A1F")

.vista_colombia <- function(mapa) leaflet::setView(mapa, -73.5, 4.8, 5)

.procedencia_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    abiertos <- shiny::reactiveVal(character())
    detalle <- shiny::reactive(.detalle_procedencia(periodo(), shiny::req(universo())$sucursal))
    ## Municipios de los filtros: los usan el mapa, la tabla, la lista y la descarga
    visibles <- shiny::reactive({
      datos <- .filtrar_pareto(shiny::req(detalle())$municipios, input$pareto)
      if (nzchar(.texto(input$departamento))) datos[datos$Departamento == input$departamento, ] else datos
    })
    departamentos_visibles <- shiny::reactive({
      departamentos <- detalle()$departamentos
      departamentos[departamentos$Departamento %in% visibles()$Departamento, ]
    })
    ## La lista de municipios es la única selección: la tabla y el mapa la cambian y todos la leen
    elegir <- function(origen) racafeForms::racafeUpdateSelect(session, "municipio", selected = origen)
    elegido <- shiny::reactive({
      municipios <- shiny::req(detalle())$municipios
      municipios[municipios$Origen %in% input$municipio, ]
    })
    opciones_municipio <- function(datos) {
      nombres <- sprintf("%s (%s)", datos$Municipio, datos$Departamento)
      stats::setNames(c("", datos$Origen), c("Ubicar un municipio", nombres))
    }

    ## Cada apertura empieza sin filtros. Las listas se llenan cuando ya están en pantalla
    shiny::observeEvent(universo(), {
      abiertos(character())
      datos <- detalle()
      session$onFlushed(function() {
        shinyWidgets::updateRadioGroupButtons(session, "pareto", selected = "Todos")
        racafeForms::racafeUpdateSelect(session, "departamento", selected = "",
          choices = c("Todos los departamentos" = "", datos$departamentos$Departamento))
        racafeForms::racafeUpdateSelect(session, "municipio", selected = "",
                                        choices = opciones_municipio(datos$municipios))
      })
    })
    shiny::observeEvent(list(input$departamento, input$pareto), {
      datos <- visibles()
      racafeForms::racafeUpdateSelect(session, "municipio", choices = opciones_municipio(datos),
                                      selected = if (.texto(input$municipio) %in% datos$Origen) input$municipio else "")
      mapa <- .capas_mapa(leaflet::leafletProxy("mapa"), datos, max(detalle()$municipios$Kilos))
      ubicados <- datos[!is.na(datos$Lat), ]
      if (nzchar(.texto(input$departamento)) && nrow(ubicados)) {
        leaflet::fitBounds(mapa, min(ubicados$Lng) - 0.3, min(ubicados$Lat) - 0.3, max(ubicados$Lng) + 0.3,
                           max(ubicados$Lat) + 0.3)
      } else .vista_colombia(mapa)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$restablecer, {
      abiertos(character())
      shinyWidgets::updateRadioGroupButtons(session, "pareto", selected = "Todos")
      racafeForms::racafeUpdateSelect(session, "departamento", selected = "")
      elegir("")
      .vista_colombia(leaflet::leafletProxy("mapa"))
    })
    shiny::observeEvent(input$mapa_marker_click, elegir(input$mapa_marker_click$id))
    shiny::observeEvent(elegido(), {
      mapa <- leaflet::clearPopups(leaflet::clearGroup(leaflet::leafletProxy("mapa"), "Selección"))
      datos <- elegido()
      if (!nrow(datos)) return()
      abiertos(union(abiertos(), datos$Departamento))
      if (is.na(datos$Lat)) return()
      mapa <- leaflet::addCircleMarkers(mapa, datos$Lng, datos$Lat, group = "Selección", radius = 14, weight = 3,
        color = "#DA291C", fill = FALSE, options = leaflet::pathOptions(interactive = FALSE))
      leaflet::addPopups(leaflet::setView(mapa, datos$Lng, datos$Lat, 8), datos$Lng, datos$Lat, .ficha_municipio(datos))
    })

    output$resumen <- racafeShiny::racafeRenderUI({
      datos <- detalle()
      if (is.null(datos)) return(racafeForms::racafeNoticeList("No hay entradas para este universo."))
      .indicadores("Entradas (kg)" = .formatear(sum(datos$municipios$Kilos), "coma"),
                   "Municipios" = .formatear(nrow(datos$municipios), "coma"),
                   "Municipios Pareto" = .formatear(sum(datos$municipios$Pareto == "Sí"), "coma"),
                   "Departamentos" = .formatear(sum(datos$departamentos$Departamento != .sin_procedencia), "coma"))
    })

    ## Mapa: se dibuja una vez por apertura; los filtros solo cambian sus capas
    output$mapa <- leaflet::renderLeaflet({
      datos <- shiny::req(detalle())$municipios
      mayor <- max(datos$Kilos)
      mapa <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 4, maxZoom = 12))
      mapa <- leaflet::addProviderTiles(mapa, "CartoDB.Positron")
      mapa <- leaflet::addLayersControl(.vista_colombia(mapa), overlayGroups = c("Calor", "Municipios"),
                                        options = leaflet::layersControlOptions(collapsed = TRUE))
      if (mayor > 0) {
        mapa <- leaflet::addLegend(mapa, "bottomleft", title = "Entradas (kg)", opacity = 1,
          pal = leaflet::colorNumeric(.colores_calor, c(0, mayor)), values = c(0, mayor), bins = 4)
      }
      .capas_mapa(mapa, datos, mayor)
    })

    ## Tabla: departamentos con sus municipios al expandirlos
    filas <- shiny::reactive({
      datos <- shiny::req(detalle())
      departamentos <- departamentos_visibles()
      municipios <- visibles()
      expandidos <- if (nzchar(.texto(input$departamento))) input$departamento else abiertos()
      bloques <- lapply(seq_len(nrow(departamentos)), function(i) {
        fila <- departamentos[i, ]
        abierto <- fila$Departamento %in% expandidos
        titulo <- data.frame(Tipo = "Departamento", Id = fila$Departamento,
                             Lugar = paste(if (abierto) "\u25be" else "\u25b8", fila$Departamento), Kilos = fila$Kilos,
                             Proveedores = fila$Proveedores, Participacion = fila$Participacion, Acumulado = NA_real_,
                             Pareto = "")
        if (!abierto) return(titulo)
        x <- municipios[municipios$Departamento == fila$Departamento, ]
        rbind(titulo, data.frame(Tipo = "Municipio", Id = x$Origen, Lugar = paste0("\u2003\u2003", x$Municipio),
                                 x[c("Kilos", "Proveedores", "Participacion", "Acumulado", "Pareto")]))
      })
      todos <- datos$municipios
      total <- data.frame(Tipo = "Total", Id = "", Lugar = "TOTAL DEL UNIVERSO", Kilos = sum(todos$Kilos),
                          Proveedores = datos$proveedores, Participacion = sum(todos$Participacion),
                          Acumulado = NA_real_, Pareto = "")
      do.call(rbind, c(bloques, list(total)))
    })
    estilo <- function(valor, indice, columna) {
      fila <- filas()[indice, ]
      if (fila$Tipo != "Municipio") return(list(fontWeight = "bold"))
      if (fila$Id %in% input$municipio) return(list(background = "#FBE3E1", fontWeight = "bold"))
      if (columna == "Pareto") .marca_pareto(valor)
    }
    especificaciones <- list(
      Lugar = .especificar("Departamento / Municipio", align = "left", style = estilo),
      Kilos = .especificar("Entradas (kg)", "kilos", align = "right", style = estilo),
      Proveedores = .especificar("Proveedores", "kilos", align = "right", style = estilo),
      Participacion = .especificar("Participación (%)", "porcentaje", align = "right", style = estilo),
      Acumulado = .especificar("Acumulado (%)", "porcentaje", align = "right", style = estilo),
      Pareto = .especificar("Pareto", align = "center", style = estilo))
    tabla <- racafeModulos::TablaVancouver("tabla", data = filas, columnas = names(especificaciones),
      col_specs = especificaciones, modo_seleccion = "fila", sortable = FALSE, searchable = FALSE,
      descargable = FALSE, page_size = 2000, subtitulo = shiny::reactive({
        datos <- elegido()
        if (nrow(datos)) sprintf("Seleccionado: %s, %s. %s kg.", datos$Municipio, datos$Departamento,
                                 .formatear(datos$Kilos, "coma"))
      }))
    shiny::observeEvent(tabla$seleccion(), {
      fila <- tabla$seleccion()$fila
      tabla$limpiar()
      if (fila$Tipo == "Municipio") elegir(fila$Id)
      if (fila$Tipo == "Departamento") {
        abiertos(if (fila$Id %in% abiertos()) setdiff(abiertos(), fila$Id) else c(abiertos(), fila$Id))
      }
    })

    output$notas <- racafeShiny::racafeRenderUI({
      datos <- shiny::req(detalle())$municipios
      total <- sum(datos$Kilos)
      sin_lugar <- datos$Departamento == .sin_procedencia
      sin_punto <- !sin_lugar & is.na(datos$Lat)
      cobertura <- function(texto, filas) {
        if (any(filas)) sprintf("%s: %s municipios o códigos con %s kg (%s).", texto, sum(filas),
                                .formatear(sum(datos$Kilos[filas]), "coma"),
                                .formatear(sum(datos$Kilos[filas]) / total, "porcentaje"))
      }
      racafeForms::racafeNoticeList(variant = "footnote", items = c(
        if (all(is.na(datos$Lat))) "Ningún municipio tiene coordenadas: consulte la tabla.",
        cobertura("En el mapa", !is.na(datos$Lat)),
        cobertura("Identificados sin coordenadas, fuera del mapa", sin_punto),
        cobertura("Sin procedencia identificada, fuera del mapa", sin_lugar),
        paste("El calor es una imagen suavizada: su intensidad compara las entradas de cada municipio con las del",
              "mayor del universo y no cambia con los filtros. Los círculos ubican la cabecera municipal."),
        "El acumulado y el Pareto siguen el orden de todos los municipios del universo, no el de cada departamento.",
        "Los filtros eligen los municipios visibles; cada departamento conserva su total completo.",
        .nota_conciliacion(periodo(), universo()$sucursal, total)))
    })

    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("Procedencia", universo()$sucursal),
      content = function(file) {
        datos <- shiny::req(detalle())
        columnas <- c(Departamento = "Departamento", Dane = "Código DANE", Municipio = "Municipio",
                      Kilos = "Entradas (kg)", Participacion = "Participación (%)", Acumulado = "Acumulado (%)",
                      Proveedores = "Proveedores", Pareto = "Pareto")
        hoja <- function(x) stats::setNames(x[intersect(names(columnas), names(x))],
                                            columnas[intersect(names(columnas), names(x))])
        .guardar_excel(list(Municipios = hoja(visibles()), Departamentos = hoja(departamentos_visibles()),
          Nota = .nota_excel(periodo(), universo()$sucursal, sum(datos$municipios$Kilos),
            paste("Departamento:", if (nzchar(.texto(input$departamento))) input$departamento else "Todos"),
            paste("Filtro Pareto:", input$pareto),
            "La participación, el acumulado, el Pareto y el total de cada departamento son los del universo completo.",
            "Los proveedores se cuentan una sola vez en cada nivel.")), file)
      })
  })
}
