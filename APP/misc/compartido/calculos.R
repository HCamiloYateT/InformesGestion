# Periodo de análisis y el mismo periodo del año anterior ----
.definir_periodo <- function(mes, acumulado) {
  desde <- if (acumulado) racafeCore::PrimerDia(mes, uni = "year") else mes
  anterior <- function(x) as.Date(format(x, sprintf("%d-%%m-%%d", as.integer(format(x, "%Y")) - 1L)))
  nombre <- function(x) paste(meses_es[as.integer(format(x, "%m"))], "de", format(x, "%Y"))
  titulo <- function(x) sub("^(.)", "\\U\\1", paste0(if (acumulado && desde < mes) "enero a ", nombre(x)), perl = TRUE)
  list(mes = mes, acumulado = acumulado, desde = desde, hasta = mes,
       desde_ant = anterior(desde), hasta_ant = anterior(mes),
       titulo = titulo(mes), titulo_ant = titulo(anterior(mes)), anho_ant = format(anterior(mes), "%Y"))
}

.en_periodo <- function(datos, desde, hasta) datos[datos$Fecha >= desde & datos$Fecha <= hasta, ]

# Texto de un control, vacío si aún no tiene valor ----
.texto <- function(x) if (length(x)) x[[1]] else ""

# Formato numérico corporativo; sin dato se muestra una raya ----
.formatear <- function(x, formato) ifelse(is.finite(x), racafeShiny::ObtenerFormato(formato)(x), "—")

## Cociente que solo aplica sobre una base positiva
.dividir <- function(x, base) {
  base[!is.finite(base) | base <= 0] <- NA
  x / base
}
.porcentaje <- function(x) ifelse(is.finite(x), .formatear(x, "porcentaje"), "No aplica")
.con_signo <- function(x, formato = "miles") paste0(ifelse(is.finite(x) & x > 0, "+", ""), .formatear(x, formato))

# Textos de los detalles ----
.resaltar <- function(texto, color) shiny::span(style = paste0("color:", color, ";"), texto)
.contexto <- function(...) {
  datos <- c(...)
  shiny::div(class = "text-muted", paste(c(paste0(names(datos), ": ", datos), "Miles de COP"), collapse = " | "))
}

# Color por cumplimiento: verde si cumple la meta, rojo si no y ámbar entre la meta y el límite ----
.color_meta <- function(x, meta, menor = FALSE, limite = meta) {
  signo <- if (menor) -1 else 1
  color <- ifelse(signo * x >= signo * meta, "#1A7A5E", ifelse(signo * x >= signo * limite, "#F39C12", "#C0392B"))
  ifelse(is.na(color), "#212529", color)
}
