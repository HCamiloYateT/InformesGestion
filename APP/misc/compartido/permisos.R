# Identidad de la sesión ----
.identidad <- function(usuario, grupos) {
  limpiar <- function(x) {
    x <- trimws(as.character(x))
    unique(x[!is.na(x) & nzchar(x)])
  }

  usuario <- limpiar(usuario)
  grupos <- limpiar(grupos)
  list(usuario = if (length(usuario)) usuario[[1]] else "hcyate",
       grupos = if (length(grupos)) grupos else "Analítica")
}

# Acceso acumulado en el orden del menú ----
.secciones_permitidas <- function(grupos) {
  grupos <- tolower(grupos)
  if (any(grupos %in% tolower(.grupos_globales))) return(.secciones)

  sucursales <- .secciones[names(.secciones) != "consolidado"]
  sucursales[tolower(paste("Trilladora", sucursales)) %in% grupos]
}

# TRUE si la sesión es de un administrador; admite el usuario con o sin correo corporativo ----
es_admin <- function(usuario, grupos) {
  usuario <- sub("@racafe[.]com$", "", tolower(usuario))
  usuario %in% tolower(.usuarios_admin) || any(tolower(grupos) %in% tolower(.grupos_admin))
}
