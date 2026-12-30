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

## Calidades de pergamino ----
calidades <- ConsultaSistema("cafesys", "SELECT TipCaf, CalCod, CalNom AS Producto FROM CALTRN") %>%
  mutate(Producto = recode(LimpiarNombres(Producto), "MOLIDOS" = "PASILLA MOLIDO", "SOLUBLE" = "PASILLA SOLUBLE"))

## Clasificación de los lotes ----
### Marcas, nombres comerciales con su preparación, defectos y productos del PyG ----
marcas <- ConsultaSistema("syscafe", "SELECT MrcCod, MrcNom FROM NMARCAS")

# El texto del nombre comercial está en NNOMCOM o, si esa tabla no lo tiene, en NMARCOM
esquema <- tryCatch(names(ConsultaSistema("syscafe", "SELECT * FROM NNOMCOM WHERE 1 = 0")),
                    error = function(e) character())
tabla_nombres <- if (all(c("MCCod", "MCNom") %in% esquema)) "NNOMCOM" else "NMARCOM"
nombres <- ConsultaSistema("syscafe", paste("SELECT DISTINCT MCCod, MCNom FROM", tabla_nombres)) %>%
  group_by(MCCod) %>%
  summarise(MCNom = paste(MCNom, collapse = " / "))

preparaciones <- ConsultaSistema("syscafe", "SELECT m.MCCod, m.CodPre, p.NomPre
                                             FROM NMARCOM m LEFT JOIN NPREPARA p ON m.CodPre = p.CodPre")
defectos <- ConsultaSistema("syscafe", "SELECT DefCod, DefNom FROM NDEFECTO")
productos <- CargarDatos("ANPYGCLPRO") %>%
  transmute(LinProCod = as.numeric(LinProCod), ProductoPyG)

### Lotes con producción o despachos en el periodo; la orden puede ser anterior ----
lotes <- ConsultaSistema("cafesys", sprintf(
  "SELECT DISTINCT l.SucCod, l.CLotCod AS LotCod, l.CLotLinNeg AS LinNegCod, l.CLotLinPro AS LinProCod,
          l.MCCod, l.MrcCod, l.DefCod
   FROM LOTORD l
   WHERE l.CiaCod = 10
     AND EXISTS (SELECT 1 FROM EXCMVI e
                 WHERE e.CiaCod = 10 AND e.ExcCod = l.CLotCod AND e.ExcSuc = l.SucCod
                   AND e.MTipCod IN (2, 3) AND e.SucCod IN (%s) AND e.ExcFch >= '%s')",
  paste(sucs$SucCod, collapse = ", "), format(fecha_ini, "%Y%m%d"))) %>%
  # Cada cruce se detiene si el catálogo repite un código
  left_join(marcas, by = "MrcCod", relationship = "many-to-one") %>%
  left_join(nombres, by = "MCCod", relationship = "many-to-one") %>%
  left_join(preparaciones, by = "MCCod", relationship = "many-to-one") %>%
  left_join(defectos, by = "DefCod", relationship = "many-to-one") %>%
  left_join(productos, by = "LinProCod", relationship = "many-to-one")

if (!nrow(lotes)) stop("LOTORD sin lotes con movimiento desde ", fecha_ini, call. = FALSE)
if (anyDuplicated(lotes[c("SucCod", "LotCod")])) stop("LOTORD repite lotes en una sucursal", call. = FALSE)

## Personas ----
personas <- ConsultaSistema("syscafe", "SELECT PerCod, PerRazSoc FROM NPERSONA") %>%
  mutate(PerRazSoc = LimpiarNombres(PerRazSoc))

message(sprintf("Auxiliares: %d calidades, %d lotes (%d sin producto del PyG) y %d personas",
                nrow(calidades), nrow(lotes), sum(is.na(lotes$ProductoPyG)), nrow(personas)))
rm(marcas, esquema, tabla_nombres, nombres, preparaciones, defectos, productos)

tictoc::toc()
