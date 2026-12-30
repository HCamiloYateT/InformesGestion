tictoc::tic("Informes de gestión de trilladoras")
print(paste0("*********** ", Sys.time(), " ***********"))
setwd("/home/compartido/APP/2_InformacionFinanciera/InformesGestionTrilladoras")
# El proceso programado arranca sin UTF-8 y daña tildes y eñes
invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
Sys.setenv(TZ = "America/Bogota")
options(dplyr.summarise.inform = FALSE, scipen = 999)

# Librerías ----
racafeCore::Loadpkg(c("racafeCore", "racafeBD", "tidyverse", "lubridate", "readxl", "tictoc"))

# Fechas ----
# El informe compara el año del último mes cerrado con el año anterior
fecha_ej  <- PrimerDia(Sys.Date()) - months(1)
fecha_ini <- PrimerDia(fecha_ej - years(1), uni = "year")

# Funciones ----
## Tablas mensuales que digitan los usuarios en Analítica, limitadas al periodo del informe ----
.leer_analitica <- function(tabla) {
  datos <- CargarDatos(tabla) %>%
    mutate(Fecha = PrimerDia(as.Date(Fecha)), Sucursal = LimpiarNombres(Sucursal)) %>%
    filter(between(Fecha, fecha_ini, fecha_ej))
  extra <- setdiff(datos$Sucursal, sucs$Sucursal)
  if (length(extra)) warning(tabla, " con sucursales desconocidas: ", toString(extra), call. = FALSE)
  datos
}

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

## Productos de Arenales por línea ----
lineas_arenales <- tribble(
  ~LinProCod, ~Producto,
  40010,      "CONSUMO",
  40050,      "PASILLA MOLIDO",
  40100,      "PASILLA SOLUBLE",
  40150,      "CONSUMO MEZCLA",
  40200,      "RIPIO",
  40250,      "ROBUSTA"
)

# Un código repetido duplicaría los valores al cruzar
stopifnot(!anyDuplicated(sucs$SucCod), !anyDuplicated(puntos_compra$CtbCecCos),
          !anyDuplicated(lineas_arenales$LinProCod))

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

# Movimientos de lotes ----
## Producción (2) y despachos (3) por lote y mes, en una sola lectura ----
movimientos <- ConsultaSistema("cafesys", sprintf(
  "SELECT MTipCod, SucCod, ExcSuc, ExcCod AS LotCod, ExcPNac, YEAR(ExcFch) AS Anho, MONTH(ExcFch) AS Mes,
          SUM(ExcSacD) AS SacosFisicos, SUM(ExcKls) AS Kilos
   FROM EXCMVI
   WHERE CiaCod = 10 AND MTipCod IN (2, 3) AND SucCod IN (%s) AND ExcFch >= '%s' AND ExcFch < '%s'
   GROUP BY MTipCod, SucCod, ExcSuc, ExcCod, ExcPNac, YEAR(ExcFch), MONTH(ExcFch)",
  paste(sucs$SucCod, collapse = ", "), format(fecha_ini, "%Y%m%d"), format(fecha_ej + months(1), "%Y%m%d"))) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  left_join(lotes, by = c("ExcSuc" = "SucCod", "LotCod"), relationship = "many-to-one") %>%
  mutate(Fecha = make_date(Anho, Mes),
         # Los productos nacionales van en sacos de 62,5 kg y se llevan a sacos de 70 kg
         Sacos = ifelse(ExcPNac %in% "S", SacosFisicos * 62.5 / 70, SacosFisicos),
         Item = case_when(LinNegCod == 21000 ~ "A LA MEDIDA",
                          ExcPNac == "S" ~ "CONSUMOS Y PASILLAS SACOS DE 70KG",
                          is.na(ProductoPyG) ~ "SIN PRODUCTO",
                          TRUE ~ LimpiarNombres(ProductoPyG)))

if (!nrow(movimientos)) stop("EXCMVI sin movimientos en el periodo", call. = FALSE)

## Trillas para terceros: suman en producción y en despachos ----
trillas_terceros <- bind_rows(.leer_analitica("ANTRILLTEREXC"), .leer_analitica("ANTRILLTERCOP")) %>%
  transmute(Sucursal, Fecha, Item = "TRILLAS PARA TERCEROS", Valor)

## Producción de las trilladoras, con los traslados como excelsos ----
produccion <- movimientos %>%
  filter(MTipCod == 2, Sucursal != "ARENALES") %>%
  select(Sucursal, Fecha, Item, Valor = Sacos) %>%
  bind_rows(.leer_analitica("ANTRASLADOS") %>% transmute(Sucursal, Fecha, Item = "EXCELSOS", Valor),
            trillas_terceros) %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Despachos de las trilladoras ----
desp_trilladoras <- movimientos %>% filter(MTipCod == 3, Sucursal != "ARENALES")

despachos <- desp_trilladoras %>%
  select(Sucursal, Fecha, Item, Valor = Sacos) %>%
  bind_rows(trillas_terceros) %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Despachos de Arenales, en sacos de 62,5 kg ----
despachos_arenales <- movimientos %>%
  filter(MTipCod == 3, Sucursal == "ARENALES") %>%
  left_join(lineas_arenales, by = "LinProCod", relationship = "many-to-one") %>%
  group_by(Sucursal, Fecha, Item = coalesce(Producto, "SIN PRODUCTO")) %>%
  summarise(Valor = sum(Kilos, na.rm = TRUE) / 62.5, .groups = "drop")

## Preparaciones superiores ----
# Marcación inicial por preparación y defecto, hasta que el administrador la mantenga en Admin
desp_superiores <- desp_trilladoras %>%
  filter(LimpiarNombres(ProductoPyG) != "CONSUMOS Y PASILLAS SACOS DE 70KG") %>%
  left_join(read_excel("MaestroSuperiores.xlsx") %>% select(CodPre, DefCod, Superior),
            by = c("CodPre", "DefCod"), relationship = "many-to-one")

### Combinaciones despachadas para marcar en Admin; las que no tienen marca van primero ----
superiores <- desp_superiores %>%
  group_by(MrcCod, MrcNom, MCCod, MCNom, CodPre, NomPre, DefCod, DefNom, Superior) %>%
  summarise(Sacos = sum(SacosFisicos, na.rm = TRUE), UltimoMes = max(Fecha), .groups = "drop") %>%
  arrange(!is.na(Superior), desc(Sacos))

### Participación mensual sobre los despachos, en sacos físicos ----
despachos_superiores <- desp_superiores %>%
  group_by(Sucursal, Fecha) %>%
  summarise(Superiores = sum(SacosFisicos[Superior %in% 1], na.rm = TRUE),
            SinMarca = sum(SacosFisicos[is.na(Superior)], na.rm = TRUE),
            Total = sum(SacosFisicos, na.rm = TRUE), .groups = "drop")

message(sprintf("Movimientos: %.0f sacos producidos, %.0f despachados, %.0f sin producto y %d preparaciones sin marca",
                sum(produccion$Valor), sum(despachos$Valor),
                sum(despachos$Valor[despachos$Item == "SIN PRODUCTO"]), sum(is.na(superiores$Superior))))
rm(movimientos, trillas_terceros, desp_trilladoras, desp_superiores)

tictoc::toc()
