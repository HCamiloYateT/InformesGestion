# Detalle de proveedores y de procedencia de las entradas ----
# Ambos salen de entradas_origen con los mismos kilos, orden y Pareto de los indicadores del Consolidado
.sin_procedencia <- "SIN PROCEDENCIA IDENTIFICADA"

# Datos ----
.detalle_proveedores <- function(periodo, sucursal) {
  datos <- .universo(entradas_origen, periodo, sucursal)
  puntaje <- as.data.frame(.universo(score_mensual, periodo, sucursal))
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
  .clasificar(resultado)
}

## Con una calidad elegida, el universo son solo sus entradas
.detalle_procedencia <- function(periodo, sucursal, calidad = "") {
  datos <- .universo(entradas_origen, periodo, sucursal)
  if (nzchar(calidad)) datos <- datos[datos$Pergamino == calidad, ]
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
  resultado <- .clasificar(resultado)
  ## Los proveedores de un departamento se cuentan una sola vez
  departamento <- resultado$Departamento[match(datos$Origen, resultado$Origen)]
  unicos <- tapply(datos$Proveedor, departamento, function(x) length(unique(x)))
  suma <- rowsum(cbind(Kilos = resultado$Kilos, Participacion = resultado$Participacion), resultado$Departamento)
  departamentos <- data.frame(Departamento = rownames(suma), suma, Proveedores = as.vector(unicos[rownames(suma)]))
  departamentos <- departamentos[order(departamentos$Departamento == .sin_procedencia, -departamentos$Kilos), ]
  list(municipios = resultado, departamentos = departamentos, proveedores = length(unique(datos$Proveedor)))
}

# Proveedores ----
.cajas_proveedores <- list(kilos = c("Entradas (kg)", "scale-balanced"), cantidad = c("Proveedores", "users"),
                           pareto = c("Proveedores Pareto", "ranking-star"), score = c("Score ponderado", "gauge-high"))

.proveedores_ui <- function(id) {
  ns <- shiny::NS(id)
  .detalle_ui(ns, .cajas_proveedores,
    shiny::tagList(.buscador(ns, "Buscar identificación o proveedor"), .selector_pareto(ns("pareto"))),
    .tabla_ui(ns("tabla"), larga = TRUE))
}

.proveedores_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    detalle <- shiny::reactive(.detalle_proveedores(periodo(), shiny::req(universo())$sucursal))
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)

    ## Los filtros no cambian la participación, el acumulado ni el Pareto del universo
    visibles <- shiny::reactive({
      datos <- .filtrar_pareto(shiny::req(detalle()), input$pareto)
      datos[.contiene(buscar(), datos$Origen, datos$Identificacion), ]
    })

    .cajas_server(names(.cajas_proveedores), shiny::reactive({
      datos <- detalle()
      if (is.null(datos)) return(NULL)
      list(kilos = .formatear(sum(datos$Kilos), "coma"), cantidad = .formatear(nrow(datos), "coma"),
           pareto = .formatear(sum(datos$Pareto == "Sí"), "coma"),
           score = .formatear(stats::weighted.mean(datos$Score, datos$Kilos), "coma"))
    }), shiny::reactive({
      datos <- detalle()
      kilos <- sum(datos$Kilos)
      list(kilos = .nota_anterior(kilos, .anterior(entradas, periodo(), universo()$sucursal, "Kilos"), periodo()),
           cantidad = paste("Promedio:", .formatear(kilos / nrow(datos), "coma"), "kg por proveedor"),
           pareto = .nota_pareto(datos),
           score = paste(.formatear(sum(datos$Estimado), "coma"), "proveedores con score estimado"))
    }))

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
      # Con cientos de filas, el color en la celda es más rápido que en el estilo de la tabla
      Pareto = .especificar("Pareto", align = "center", cell = function(valor, ...) {
        if (valor == "Sí") shiny::tags$b(style = "color:#1A7A5E;", valor) else valor
      }))

    racafeModulos::TablaVancouver("tabla", data = shiny::reactive(visibles()[names(especificaciones)]),
      col_specs = especificaciones, searchable = FALSE, descargable = FALSE, page_size = .sin_paginas,
      footer = shiny::reactive({
        datos <- shiny::req(detalle())
        filas <- visibles()
        sprintf("Se muestran %s de %s proveedores, con %s kg (%s del total).", .formatear(nrow(filas), "coma"),
                .formatear(nrow(datos), "coma"), .formatear(sum(filas$Kilos), "coma"),
                .formatear(sum(filas$Participacion), "porcentaje"))
      }))

    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("Proveedores", universo()$sucursal),
      content = function(file) {
        datos <- visibles()
        tabla <- stats::setNames(datos[c(names(especificaciones), "Estimado")],
                                 c(vapply(especificaciones, `[[`, "", "name"), "Score estimado"))
        tabla[["Score estimado"]] <- ifelse(datos$Estimado, "Sí", "No")
        .guardar_excel(list(Proveedores = tabla, Nota = .nota_excel(
          periodo(), universo()$sucursal, paste("Entradas (kg):", .formatear(sum(detalle()$Kilos), "coma")),
          paste("Filtro Pareto:", input$pareto), paste("Búsqueda:", .texto(buscar())),
          "La participación, el acumulado y el Pareto son los del total de proveedores.")), file)
      })
  })
}

# Procedencia ----
.cajas_procedencia <- list(kilos = c("Entradas (kg)", "scale-balanced"), municipios = c("Municipios", "location-dot"),
                           pareto = c("Municipios Pareto", "ranking-star"), departamentos = c("Departamentos", "map"))
.calidades <- c("Todas las calidades" = "", "Pergamino seco" = "PERGAMINO SECO", "Especiales" = "ESPECIALES")

.procedencia_ui <- function(id) {
  ns <- shiny::NS(id)
  .detalle_ui(ns, .cajas_procedencia,
    shiny::tagList(.botones(ns("calidad"), .calidades), .selector_pareto(ns("pareto"))),
    shiny::fluidRow(
      shiny::column(12, class = "col-lg-6 mb-3", leaflet::leafletOutput(ns("mapa"), height = "480px")),
      shiny::column(12, class = "col-lg-6", .boton_plegar(ns),
        .tabla_ui(ns("tabla"), larga = TRUE,
          footer = c("Seleccione un municipio para ubicarlo en el mapa.",
                     "Seleccione un departamento para mostrar u ocultar los suyos.")))))
}

## Texto de un municipio en el mapa
.ficha_municipio <- function(datos) {
  escapar <- htmltools::htmlEscape
  sprintf(paste0("<b>%s</b><br>%s<br>Entradas: %s kg<br>Participación: %s<br>Proveedores: %s<br>Pareto: %s"),
          escapar(datos$Municipio), escapar(datos$Departamento), .formatear(datos$Kilos, "coma"),
          .formatear(datos$Participacion, "porcentaje"), .formatear(datos$Proveedores, "coma"), datos$Pareto)
}

## Capas de calor, municipios y kilos. La intensidad se compara siempre con el mayor municipio del detalle
.capas_mapa <- function(mapa, datos, mayor) {
  mapa <- Reduce(leaflet::clearGroup, c("Calor", "Municipios", "Kilos", "Kilos de cerca"), mapa)
  datos <- datos[!is.na(datos$Lat) & datos$Kilos > 0, ]
  if (!nrow(datos)) return(mapa)
  mapa <- leaflet.extras::addHeatmap(mapa, lng = datos$Lng, lat = datos$Lat, intensity = datos$Kilos / mayor,
    max = 1, maxZoom = 0, minOpacity = 0.25, radius = 22, blur = 18, gradient = .colores_calor, group = "Calor")
  kilos <- .formatear(datos$Kilos, "coma")
  mapa <- leaflet::addCircleMarkers(mapa, lng = datos$Lng, lat = datos$Lat, layerId = datos$Origen,
    group = "Municipios", radius = 3 + 9 * sqrt(datos$Kilos / mayor), weight = 1, color = "#495057",
    fillOpacity = 0.15, label = paste0(datos$Municipio, ": ", kilos, " kg"))
  lejos <- .sin_traslape(datos)
  rotular <- function(mapa, filas, grupo) {
    if (!any(filas)) return(mapa)
    leaflet::addLabelOnlyMarkers(mapa, lng = datos$Lng[filas], lat = datos$Lat[filas], group = grupo,
      label = lapply(paste0("<b>", htmltools::htmlEscape(datos$Municipio), "</b><br>", kilos)[filas], shiny::HTML),
      labelOptions = leaflet::labelOptions(noHide = TRUE, direction = "bottom", textOnly = TRUE, style = list(
        "font-size" = "10px", "line-height" = "1.1", "text-align" = "center", "color" = "#212529",
        "text-shadow" = "0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff")))
  }
  rotular(rotular(mapa, lejos, "Kilos"), !lejos, "Kilos de cerca")
}

## De mayor a menor, los municipios cuyo rótulo no tapa el de otro ya puesto; los demás se ven al acercar el mapa
.sin_traslape <- function(datos) {
  ancho <- max(diff(range(datos$Lng)), 0.5) * 0.17
  alto <- max(diff(range(datos$Lat)), 0.5) * 0.07
  puestos <- integer()
  for (i in seq_len(nrow(datos))) {
    choca <- abs(datos$Lng[puestos] - datos$Lng[i]) < ancho & abs(datos$Lat[puestos] - datos$Lat[i]) < alto
    if (!any(choca)) puestos <- c(puestos, i)
  }
  seq_len(nrow(datos)) %in% puestos
}

## La trilladora de la columna elegida; en el total, todas
.sedes <- function(sucursal) {
  .ubicacion_trilladoras[sucursal == "TOTAL" | .ubicacion_trilladoras$Sucursal == sucursal, ]
}
.capa_trilladoras <- function(mapa, sucursal) {
  sedes <- .sedes(sucursal)
  leaflet::addAwesomeMarkers(mapa, lng = sedes$Lng, lat = sedes$Lat, group = "Trilladoras",
    label = paste("Trilladora", sedes$Sucursal),
    icon = leaflet::awesomeIcons(icon = "industry", library = "fa", iconColor = "#fff", markerColor = "red"))
}

.colores_calor <- c("#FDE0C5", "#F8A07E", "#EB4A40", "#A01A1F")

## Nombres de lugares del mapa base, que Esri publica en una capa aparte
.nombres_mapa <- paste0("https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Reference/",
                        "MapServer/tile/{z}/{y}/{x}")

## Encuadra los municipios con entradas y la trilladora del detalle
.encuadrar <- function(mapa, datos, sucursal) {
  sedes <- .sedes(sucursal)
  lng <- range(datos$Lng, sedes$Lng, na.rm = TRUE)
  lat <- range(datos$Lat, sedes$Lat, na.rm = TRUE)
  leaflet::fitBounds(mapa, lng[1], lat[1], lng[2], lat[2], options = list(padding = c(25, 25), maxZoom = 10))
}

.procedencia_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    abiertos <- shiny::reactiveVal(character())
    .plegar_server(abiertos, function() as.character(departamentos_visibles()$Departamento))
    seleccion <- shiny::reactiveVal("")
    calidad <- shiny::reactive(.texto(input$calidad))
    detalle <- shiny::reactive(.detalle_procedencia(periodo(), shiny::req(universo())$sucursal, calidad()))
    ## Municipios del filtro: los usan el mapa, la tabla y la descarga
    visibles <- shiny::reactive(.filtrar_pareto(shiny::req(detalle())$municipios, input$pareto))
    departamentos_visibles <- shiny::reactive({
      departamentos <- detalle()$departamentos
      departamentos[departamentos$Departamento %in% visibles()$Departamento, ]
    })
    ## Un municipio se elige en la tabla o en el mapa y se quita al volver a seleccionarlo
    elegir <- function(origen) seleccion(if (identical(origen, seleccion())) "" else origen)
    elegido <- shiny::reactive(visibles()[visibles()$Origen %in% seleccion(), ])

    ## Cada apertura y cada calidad empiezan con los departamentos contraídos y sin municipio elegido
    shiny::observeEvent(list(universo(), calidad()), {
      abiertos(character())
      seleccion("")
    })
    shiny::observeEvent(input$pareto, {
      .capas_mapa(leaflet::leafletProxy("mapa"), visibles(), max(detalle()$municipios$Kilos))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$mapa_marker_click, {
      if (identical(input$mapa_marker_click$group, "Municipios")) elegir(input$mapa_marker_click$id)
    })
    shiny::observeEvent(elegido(), {
      mapa <- leaflet::clearPopups(leaflet::clearGroup(leaflet::leafletProxy("mapa"), "Selección"))
      datos <- elegido()
      if (!nrow(datos)) return(.encuadrar(mapa, detalle()$municipios, universo()$sucursal))
      abiertos(union(abiertos(), datos$Departamento))
      if (is.na(datos$Lat)) return()
      mapa <- leaflet::addCircleMarkers(mapa, datos$Lng, datos$Lat, group = "Selección", radius = 14, weight = 3,
        color = "#DA291C", fill = FALSE, options = leaflet::pathOptions(interactive = FALSE))
      leaflet::addPopups(leaflet::setView(mapa, datos$Lng, datos$Lat, 8), datos$Lng, datos$Lat, .ficha_municipio(datos))
    })

    .cajas_server(names(.cajas_procedencia), shiny::reactive({
      datos <- detalle()
      if (is.null(datos)) return(NULL)
      valores <- list(kilos = sum(datos$municipios$Kilos), municipios = nrow(datos$municipios),
                      pareto = sum(datos$municipios$Pareto == "Sí"),
                      departamentos = sum(datos$departamentos$Departamento != .sin_procedencia))
      lapply(valores, .formatear, "coma")
    }), shiny::reactive({
      datos <- detalle()
      municipios <- datos$municipios
      kilos <- sum(municipios$Kilos)
      anterior <- .universo(entradas_origen[!nzchar(calidad()) | entradas_origen$Pergamino == calidad(), ],
                            list(desde = periodo()$desde_ant, hasta = periodo()$hasta_ant), universo()$sucursal)
      en_mapa <- sum(municipios$Kilos[!is.na(municipios$Lat)])
      list(kilos = .nota_anterior(kilos, sum(anterior$Kilos), periodo()),
           municipios = paste(.formatear(datos$proveedores, "coma"), "proveedores"),
           pareto = .nota_pareto(municipios),
           departamentos = paste(.porcentaje(.dividir(en_mapa, kilos)), "de los kilos está en el mapa"))
    }))

    ## Mapa: se dibuja en cada apertura y calidad; el filtro Pareto solo cambia sus capas
    output$mapa <- leaflet::renderLeaflet({
      datos <- shiny::req(detalle())$municipios
      mayor <- max(datos$Kilos)
      mapa <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 4, maxZoom = 12))
      mapa <- leaflet::addProviderTiles(mapa, "Esri.WorldGrayCanvas")
      mapa <- leaflet::addTiles(mapa, .nombres_mapa)
      mapa <- leaflet::addLayersControl(.encuadrar(mapa, datos, universo()$sucursal),
                                        overlayGroups = c("Calor", "Municipios", "Kilos", "Trilladoras"),
                                        options = leaflet::layersControlOptions(collapsed = TRUE))
      mapa <- .capa_trilladoras(mapa, universo()$sucursal)
      mapa <- leaflet::groupOptions(mapa, "Kilos de cerca", zoomLevels = 8:12)
      if (mayor > 0) {
        mapa <- leaflet::addLegend(mapa, "bottomleft", title = "Entradas (kg)", opacity = 1,
          pal = leaflet::colorNumeric(.colores_calor, c(0, mayor)), values = c(0, mayor), bins = 4)
      }
      .capas_mapa(mapa, shiny::isolate(visibles()), mayor)
    })

    ## Tabla: departamentos con sus municipios al expandirlos
    filas <- shiny::reactive({
      datos <- shiny::req(detalle())
      departamentos <- departamentos_visibles()
      municipios <- visibles()
      expandidos <- abiertos()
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
      total <- data.frame(Tipo = "Total", Id = "", Lugar = "TOTAL", Kilos = sum(todos$Kilos),
                          Proveedores = datos$proveedores, Participacion = sum(todos$Participacion),
                          Acumulado = NA_real_, Pareto = "")
      do.call(rbind, c(bloques, list(total)))
    })
    estilo <- function(valor, indice, columna) {
      fila <- filas()[indice, ]
      if (fila$Tipo != "Municipio") return(list(fontWeight = "bold"))
      if (fila$Id %in% seleccion()) return(list(background = "#FBE3E1", fontWeight = "bold"))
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
      descargable = FALSE, page_size = .sin_paginas, subtitulo = shiny::reactive({
        datos <- elegido()
        if (nrow(datos)) sprintf("Seleccionado: %s, %s. %s kg.", datos$Municipio, datos$Departamento,
                                 .formatear(datos$Kilos, "coma"))
      }))
    shiny::observeEvent(tabla$seleccion(), {
      fila <- tabla$seleccion()$fila
      tabla$limpiar()
      if (fila$Tipo == "Municipio") elegir(fila$Id)
      if (fila$Tipo == "Departamento") abiertos(.alternar(abiertos(), fila$Id))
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
          Nota = .nota_excel(periodo(), universo()$sucursal,
            paste("Entradas (kg):", .formatear(sum(datos$municipios$Kilos), "coma")),
            paste("Calidad:", names(.calidades)[match(calidad(), .calidades)]),
            paste("Filtro Pareto:", input$pareto),
            paste("La participación, el acumulado, el Pareto y el total de cada departamento son los de todos los",
                  "municipios."),
            "Los proveedores se cuentan una sola vez en cada nivel.")), file)
      })
  })
}
