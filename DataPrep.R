tictoc::tic("Informes de gestión de trilladoras")
print(paste0("*********** ", Sys.time(), " ***********"))
setwd("/home/compartido/APP/2_InformacionFinanciera/InformesGestionTrilladoras")
# El proceso programado arranca sin UTF-8 y daña tildes y eñes
invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
Sys.setenv(TZ = "America/Bogota")
options(dplyr.summarise.inform = FALSE, scipen = 999)

# Librerías ----
racafeCore::Loadpkg(c("racafeCore", "racafeBD", "tidyverse", "lubridate", "tictoc"))

# Fechas ----
# El informe compara el año del último mes cerrado con el año anterior
fecha_ej  <- PrimerDia(Sys.Date()) - months(1)
fecha_ini <- PrimerDia(fecha_ej - years(1), uni = "year")

# Auxiliares ----
## Sucursales ----
sucs <- tribble(
  ~SucCod, ~Sucursal,
  15,      "BACHUÉ",
  20,      "MEDELLÍN",
  26,      "POPAYÁN",
  30,      "ARMENIA",
  32,      "ARENALES",
  35,      "PEREIRA",
  50,      "BUCARAMANGA",
  55,      "HUILA"
)

## Puntos de compra: uno por fila, con su centro de costos ----
puntos_compra <- tribble(
  ~CtbCecCos, ~PuntoCompra,
  917,        "MANZANAREZ",
  918,        "LA PLATA",
  919,        "BOLIVAR",
  920,        "UNION-NARIÑO",
  921,        "GIGANTE",
  922,        "HONDA"
)

# Un código repetido duplicaría los valores al cruzar
stopifnot(!anyDuplicated(sucs$SucCod), !anyDuplicated(puntos_compra$CtbCecCos))

tictoc::toc()
