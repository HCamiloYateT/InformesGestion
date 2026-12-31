# Detalle de preparaciones superiores: del nombre comercial al lote despachado ----
.niveles_superiores <- c("MCNom", "MrcNom", "Preparacion", "Lote")

# Datos ----
## Sacos por nombre comercial, marca, preparación con su defecto y lote. Sin marca en Admin no cuentan como superiores
.detalle_superiores <- function(periodo, sucursal) {
  datos <- as.data.frame(.universo(despachos_superiores, periodo, sucursal))
  if (!nrow(datos)) return(NULL)
  columnas <- c("MCNom", "MrcNom", "NomPre", "DefNom")
  sin_dato <- c("SIN NOMBRE COMERCIAL", "SIN MARCA", "SIN PREPARACIÓN", "SIN DEFECTO")
  datos[columnas] <- Map(function(x, vacio) ifelse(is.na(x) | !nzchar(trimws(x)), vacio, trimws(x)),
                         datos[columnas], sin_dato)
  datos$Lote <- as.character(datos$LotCod)
  # Dos trilladoras pueden tener el mismo código de lote
  if (sucursal == "TOTAL") datos$Lote <- paste(datos$Lote, "\u2013", datos$Sucursal)
  datos$Tipo <- ifelse(is.na(datos$Superior), "Sin marcar", ifelse(datos$Superior == 1, "Superior", "Estándar"))
  datos <- stats::aggregate(list(Sacos = datos$Total), datos[c(columnas, "Lote", "Tipo")], sum)
  datos <- datos[datos$Sacos != 0, ]
  datos$Preparacion <- paste0(datos$NomPre, " \u2013 ", datos$DefNom)
  datos[order(-datos$Sacos), ]
}

## Ruta de cada lote hasta un nivel; identifica lo que está expandido
.ruta_superiores <- function(datos, nivel) do.call(paste, c(datos[.niveles_superiores[seq_len(nivel)]], sep = "|"))

## Filas visibles: cada nivel aparece al expandir el anterior, de mayor a menor
.arbol_superiores <- function(datos, abiertos, total, nivel = 1L) {
  ruta <- .ruta_superiores(datos, nivel)
  sacos <- tapply(datos$Sacos, ruta, sum)
  filas <- lapply(names(sacos)[order(-sacos)], function(id) {
    x <- datos[ruta == id, ]
    abierto <- id %in% abiertos
    nombre <- x[[.niveles_superiores[nivel]]][1]
    es_lote <- nivel == length(.niveles_superiores)
    fila <- data.frame(Id = id, Nivel = nivel,
      Concepto = if (es_lote) paste("Lote", nombre) else paste(if (abierto) "\u25be" else "\u25b8", nombre),
      Tipo = if (length(unique(x$Tipo)) == 1) x$Tipo[1] else "Varios", Sacos = sum(x$Sacos),
      Superiores = .dividir(sum(x$Sacos[x$Tipo == "Superior"]), sum(x$Sacos)),
      Participacion = .dividir(sum(x$Sacos), total))
    if (abierto && !es_lote) rbind(fila, .arbol_superiores(x, abiertos, total, nivel + 1L)) else fila
  })
  do.call(rbind, filas)
}

# UI ----
.cajas_superiores <- list(total = c("Despachos sin consumos (sacos)", "truck"),
                          superiores = c("Preparaciones superiores (sacos)", "award"),
                          parte = c("% de superiores", "gauge-high"),
                          sin_marca = c("Sin marcar (sacos)", "circle-question"))

.superiores_ui <- function(id) {
  ns <- shiny::NS(id)
  .detalle_ui(ns, .cajas_superiores,
    shiny::tagList(.buscador(ns, "Buscar nombre, marca o lote"),
                   .botones(ns("tipo"), c("Todas", "Superior", "Estándar", "Sin marcar"))),
    racafeForms::racafeTabs(id = "pestana", ns = ns, engine = "bs4dash",
      shiny::tabPanel("Lotes", value = "lotes", .boton_plegar(ns), .tabla_ui(ns("tabla"), larga = TRUE)),
      shiny::tabPanel("Mes a mes", value = "meses", .meses_ui(ns("meses")),
        .nota("Porcentaje de superiores sobre los despachos sin consumos.",
              "La búsqueda y el tipo no lo cambian."))))
}

## El porcentaje de una sucursal con su meta, para seguirlo mes a mes. Espera a que se abra el detalle
.indicador_superiores <- function(sucursal) {
  # Sin esto, el reactivo que la llama no dependería de la sucursal elegida
  force(sucursal)
  list(formato = "porcentaje", unidad = "% de superiores", bueno = 1,
       valor = function(p) .filas_sucursal(.tablas_consolidado$superiores, p, shiny::req(sucursal))[[1]]$valor,
       comparar = list(nombre = "Meta", valor = .metas_porcentuales$superiores, cumplimiento = FALSE))
}

# Server ----
.superiores_server <- function(id, universo, periodo) {
  shiny::moduleServer(id, function(input, output, session) {
    detalle <- shiny::reactive(.detalle_superiores(periodo(), shiny::req(universo())$sucursal))
    buscar <- shiny::debounce(shiny::reactive(input$buscar), 300)
    abiertos <- shiny::reactiveVal(character())
    ## Los filtros no cambian la participación, que es sobre todos los despachos del detalle
    visibles <- shiny::reactive({
      datos <- shiny::req(detalle())
      encontrado <- .contiene(buscar(), datos$MCNom, datos$MrcNom, datos$Preparacion, datos$Lote)
      datos[encontrado & (.texto(input$tipo) %in% c("", "Todas") | datos$Tipo %in% input$tipo), ]
    })
    sacos <- shiny::reactive({
      tipo <- function(x) sum(detalle()$Sacos[detalle()$Tipo == x])
      list(total = sum(detalle()$Sacos), superiores = tipo("Superior"), sin_marca = tipo("Sin marcar"))
    })
    meta <- shiny::reactive(.metas_porcentuales$superiores(periodo()))
    parte <- shiny::reactive(.dividir(sacos()$superiores, sacos()$total))

    .cajas_server(names(.cajas_superiores), shiny::reactive({
      if (is.null(detalle())) return(NULL)
      c(lapply(sacos(), .formatear, "coma"),
        list(parte = .resaltar(.porcentaje(parte()), .color_meta(parte(), meta()))))
    }), shiny::reactive({
      anterior <- function(columna) .anterior(despachos_superiores, periodo(), universo()$sucursal, columna)
      list(total = .nota_anterior(sacos()$total, anterior("Total"), periodo()),
           superiores = .nota_anterior(sacos()$superiores, anterior("Superiores"), periodo()),
           parte = paste0("Meta: ", if (is.na(meta())) "sin registro" else .porcentaje(meta()), ". ",
                          periodo()$anho_ant, ": ", .porcentaje(.dividir(anterior("Superiores"), anterior("Total")))),
           sin_marca = "No cuentan como superiores")
    }))

    ## Empieza en los nombres comerciales; una búsqueda con pocos lotes los muestra de una vez
    shiny::observeEvent(list(universo(), periodo(), buscar(), input$tipo), {
      datos <- visibles()
      directo <- nzchar(.texto(buscar())) && nrow(datos) <= 100
      abiertos(if (directo) unique(unlist(lapply(1:3, .ruta_superiores, datos = datos))) else character())
    })
    .plegar_server(abiertos, function() unique(unlist(lapply(1:3, .ruta_superiores, datos = visibles()))))
    filas <- shiny::reactive({
      datos <- visibles()
      if (!nrow(datos)) return(data.frame(Id = character(), Nivel = integer(), Concepto = character()))
      total <- data.frame(Id = "TOTAL", Nivel = 0L, Concepto = "TOTAL", Tipo = "", Sacos = sacos()$total,
                          Superiores = parte(), Participacion = 1)
      rbind(.arbol_superiores(datos, abiertos(), sacos()$total), total)
    })

    color_tipo <- c(Superior = "#1A7A5E", "Sin marcar" = "#C0392B")
    especificaciones <- list(
      Concepto = .especificar("Nombre comercial / Marca / Preparación / Lote", align = "left"),
      Tipo = .especificar("Tipo", align = "left", cell = function(valor, ...) {
        if (valor %in% names(color_tipo)) shiny::tags$b(style = paste0("color:", color_tipo[[valor]]), valor) else valor
      }),
      Sacos = .especificar("Sacos", "kilos", align = "right"),
      Superiores = .especificar("% de superiores", "porcentaje", align = "right"),
      Participacion = .especificar("Participación (%)", "porcentaje", align = "right"))
    tabla <- racafeModulos::TablaVancouver("tabla", data = filas, columnas = names(especificaciones),
      col_specs = especificaciones, modo_seleccion = "fila", sortable = FALSE, searchable = FALSE,
      descargable = FALSE, page_size = .sin_paginas,
      ## Cada nivel va más adentro; los nombres comerciales y el total, en negrilla
      tabla_fn = function(datos, ...) {
        nivel <- filas()$Nivel
        x <- gt::cols_width(.tabla_base(datos, ...), Concepto ~ gt::pct(56), gt::everything() ~ gt::pct(11))
        x <- gt::tab_style(x, gt::cell_text(weight = "bold"), gt::cells_body(rows = which(nivel < 2)))
        for (i in intersect(2:4, nivel)) {
          x <- gt::tab_style(x, sprintf("padding-left:%dpx;", 22 * (i - 1)),
                             gt::cells_body(columns = "Concepto", rows = which(nivel == i)))
        }
        x
      },
      footer = shiny::reactive({
        datos <- visibles()
        c("Seleccione una fila para abrir el siguiente nivel.",
          sprintf("Se muestran %s de %s lotes, con %s sacos (%s).",
                  .formatear(nrow(datos), "coma"), .formatear(nrow(detalle()), "coma"),
                  .formatear(sum(datos$Sacos), "coma"), .porcentaje(.dividir(sum(datos$Sacos), sacos()$total))))
      }))
    shiny::observeEvent(tabla$seleccion(), {
      fila <- tabla$seleccion()$fila
      tabla$limpiar()
      if (fila$Nivel %in% 1:3) abiertos(.alternar(abiertos(), fila$Id))
    })

    ## Mes a mes ----
    mensual <- shiny::reactive(.indicador_superiores(universo()$sucursal))
    .meses_server("meses", mensual, periodo)

    output$excel <- shiny::downloadHandler(
      filename = function() .nombre_archivo("PreparacionesSuperiores", universo()$sucursal),
      content = function(file) {
        columnas <- c(MCNom = "Nombre comercial", MrcNom = "Marca", NomPre = "Preparación", DefNom = "Defecto",
                      Lote = "Lote", Tipo = "Tipo", Sacos = "Sacos")
        hoja <- stats::setNames(visibles()[names(columnas)], columnas)
        hoja[["Participación (%)"]] <- .dividir(hoja$Sacos, sacos()$total)
        .guardar_excel(list(Lotes = hoja, "Mes a mes" = .hoja_meses(mensual(), periodo()),
                            Nota = .nota_excel(periodo(), universo()$sucursal,
          paste("Despachos sin consumos (sacos):", .formatear(sacos()$total, "coma")),
          paste("Preparaciones superiores:", .porcentaje(parte())), paste("Filtro:", input$tipo),
          paste("Búsqueda:", .texto(buscar())), "La participación es sobre todos los despachos sin consumos.")), file)
      })
  })
}
