source("APP/misc/parametros.R")
source("APP/misc/functions.R")

.acceso <- function(grupos) .secciones_permitidas(.identidad(NULL, grupos)$grupos)

stopifnot(identical(.identidad(NULL, NULL), list(usuario = "hcyate", grupos = "Analítica")),
          identical(.acceso(character()), .secciones),
          identical(.acceso(c(NA, " ")), .secciones),
          !length(.acceso("Otro")), !length(.acceso("Trilladora Consolidado")),
          identical(.acceso(c("Trilladora Popayán", "Trilladora Medellín")), .secciones[c("medellin", "popayan")]),
          identical(.acceso(c("Otro", " TRILLADORA BACHUÉ ")), .secciones["bachue"]))

for (grupo in .grupos_globales) stopifnot(identical(.acceso(c("Trilladora Huila", grupo)), .secciones))
for (id in names(.secciones)[-1]) {
  stopifnot(identical(.acceso(paste("Trilladora", .secciones[[id]])), .secciones[id]))
}
