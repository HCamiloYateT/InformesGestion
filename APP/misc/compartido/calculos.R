# Meses del año del último cierre, del más reciente al más antiguo: el año anterior se usa para comparar ----
.meses_analisis <- function(cierre) {
  meses <- as.integer(format(cierre, "%m")):1
  stats::setNames(format(cierre, paste0("%Y-", sprintf("%02d", meses), "-01")),
                  paste(tools::toTitleCase(meses_es[meses]), format(cierre, "%Y")))
}

# Periodo de análisis y el mismo periodo del año anterior ----
.definir_periodo <- function(mes, acumulado) {
  desde <- if (acumulado) racafeCore::PrimerDia(mes, uni = "year") else mes
  anterior <- function(x) as.Date(format(x, sprintf("%d-%%m-%%d", as.integer(format(x, "%Y")) - 1L)))
  nombre <- function(x) paste(meses_es[as.integer(format(x, "%m"))], "de", format(x, "%Y"))
  list(mes = mes, acumulado = acumulado, desde = desde, hasta = mes,
       desde_ant = anterior(desde), hasta_ant = anterior(mes),
       titulo = sub("^(.)", "\\U\\1", paste0(if (acumulado && desde < mes) "enero a ", nombre(mes)), perl = TRUE),
       anho_ant = format(anterior(mes), "%Y"))
}

.en_periodo <- function(datos, desde, hasta) datos[datos$Fecha >= desde & datos$Fecha <= hasta, ]

# Formato numérico corporativo; sin dato se muestra una raya ----
.formatear <- function(x, formato) ifelse(is.finite(x), racafeShiny::ObtenerFormato(formato)(x), "—")

# Color por cumplimiento: verde si cumple la meta, rojo si no y ámbar entre la meta y el límite ----
.color_meta <- function(x, meta, menor = FALSE, limite = meta) {
  signo <- if (menor) -1 else 1
  color <- ifelse(signo * x >= signo * meta, "#1A7A5E", ifelse(signo * x >= signo * limite, "#F39C12", "#C0392B"))
  ifelse(is.na(color), "#212529", color)
}
