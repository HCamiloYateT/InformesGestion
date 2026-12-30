tictoc::tic("Informes de gestión de trilladoras")
print(paste0("*********** ", Sys.time(), " ***********"))
setwd("/home/compartido/APP/2_InformacionFinanciera/InformesGestionTrilladoras")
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
## Tablas mensuales de Analítica dentro del periodo
.leer_analitica <- function(tabla) {
  datos <- CargarDatos(tabla) %>%
    mutate(Fecha = PrimerDia(as.Date(Fecha)), Sucursal = LimpiarNombres(Sucursal)) %>%
    filter(between(Fecha, fecha_ini, fecha_ej))
  extra <- setdiff(datos$Sucursal, c(sucs$Sucursal, "TOTAL"))
  if (length(extra)) warning(tabla, ": se omiten sucursales desconocidas: ", toString(extra), call. = FALSE)
  filter(datos, Sucursal %in% sucs$Sucursal)
}

## Rechazos y reclamos por producto, sin la fila TOTAL digitada
.leer_por_producto <- function(tabla) {
  .leer_analitica(tabla) %>%
    filter(Sucursal != "ARENALES") %>%
    group_by(Sucursal, Fecha, Item = LimpiarNombres(Producto)) %>%
    summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop") %>%
    filter(Item != "TOTAL")
}

## Mes y acumulado del año de cada mes, para lo que no se puede sumar en la app
.por_periodo <- function(datos) {
  acumulado <- lapply(seq(fecha_ini, fecha_ej, by = "month"), function(mes) {
    datos %>% filter(year(Fecha) == year(mes), Fecha <= mes) %>% mutate(Fecha = mes)
  })
  bind_rows(MES = datos, ACUMULADO = bind_rows(acumulado), .id = "Periodo")
}

## Pareto: cuántos orígenes hay y cuántos concentran cerca del 80 % de los kilos
.pareto <- function(datos, tipo) {
  datos %>%
    group_by(Periodo, Sucursal, Fecha, Origen) %>%
    summarise(Kilos = sum(Kilos, na.rm = TRUE), .groups = "drop_last") %>%
    arrange(desc(Kilos), .by_group = TRUE) %>%
    summarise(Tipo = tipo, Cantidad = n(), Pareto = sum(cumsum(Kilos) / sum(Kilos) < 0.81), .groups = "drop")
}

# Auxiliares ----
## Sucursales
sucs <- tribble(~SucCod, ~Sucursal,
                15,      "BACHUÉ",
                20,      "MEDELLÍN",
                26,      "POPAYÁN",
                30,      "ARMENIA",
                32,      "ARENALES",
                35,      "PEREIRA",
                50,      "BUCARAMANGA",
                55,      "HUILA")


## Puntos de compra
puntos_compra <- tribble(~CtbCecCos, ~PuntoCompra,
                         917,        "MANZANAREZ",
                         918,        "LA PLATA",
                         919,        "BOLIVAR",
                         920,        "UNION-NARIÑO",
                         921,        "GIGANTE",
                         922,        "HONDA")

## Productos de Arenales por línea
lineas_arenales <- tribble(~LinProCod, ~Producto,
                           40010,      "CONSUMO",
                           40050,      "PASILLA MOLIDO",
                           40100,      "PASILLA SOLUBLE",
                           40150,      "CONSUMO MEZCLA",
                           40200,      "RIPIO",
                           40250,      "ROBUSTA")

## Productos trasladados a Arenales
traslados_arenales <- tribble(~KPnaProfCo, ~Producto,
                              3,           "CONSUMO",
                              4,           "PASILLA SOLUBLE",
                              5,           "RIPIO",
                              6,           "CONSUMO MEZCLA",
                              8,           "CONSUMO",
                              9,           "PASILLA SOLUBLE",
                              10,          "PASILLA MOLIDO")

# Validación de unicidad
stopifnot(!anyDuplicated(sucs$SucCod), !anyDuplicated(puntos_compra$CtbCecCos),
          !anyDuplicated(lineas_arenales$LinProCod), !anyDuplicated(traslados_arenales$KPnaProfCo))

## Calidades de pergamino
calidades <- ConsultaSistema("cafesys", "SELECT TipCaf, CalCod, CalNom AS Producto FROM CALTRN") %>%
  mutate(Producto = recode(LimpiarNombres(Producto), "MOLIDOS" = "PASILLA MOLIDO", "SOLUBLE" = "PASILLA SOLUBLE"))

## Marcas
marcas <- ConsultaSistema("syscafe", "SELECT MrcCod, MrcNom FROM NMARCAS")

## Nombre Comercial
nom_comercial <- ConsultaSistema("syscafe", "SELECT DISTINCT MCCod, MCNom FROM NMARCOM") %>%
  group_by(MCCod) %>%
  summarise(MCNom = paste(MCNom, collapse = " / "))

## Preparaciones
preparaciones <- ConsultaSistema("syscafe", "SELECT m.MCCod, m.CodPre, p.NomPre
                                             FROM NMARCOM m LEFT JOIN NPREPARA p ON m.CodPre = p.CodPre")
## Defectos
defectos <- ConsultaSistema("syscafe", "SELECT DefCod, DefNom FROM NDEFECTO")

## Productos
productos <- CargarDatos("ANPYGCLPRO") %>%
  transmute(LinProCod = as.numeric(LinProCod), ProductoPyG)

## Lotes
lotes <- ConsultaSistema("cafesys", 
                         sprintf("SELECT DISTINCT l.SucCod, l.CLotCod AS LotCod, l.CLotLinNeg AS LinNegCod, l.CLotLinPro AS LinProCod,
                                                  l.MCCod, l.MrcCod, l.DefCod
                                  FROM LOTORD l
                                  WHERE l.CiaCod = 10 AND 
                                        EXISTS (SELECT 1 
                                                FROM EXCMVI e 
                                                WHERE e.CiaCod = 10 AND 
                                                      e.ExcCod = l.CLotCod AND 
                                                      e.ExcSuc = l.SucCod AND 
                                                      e.MTipCod IN (2, 3) AND 
                                                      e.SucCod IN (%s) AND 
                                                      e.ExcFch >= '%s')",
                                 paste(sucs$SucCod, collapse = ", "), 
                                 format(fecha_ini, "%Y%m%d")
                                 )
                         ) %>%
  left_join(marcas, by = "MrcCod", relationship = "many-to-one") %>%
  left_join(nom_comercial, by = "MCCod", relationship = "many-to-one") %>%
  left_join(preparaciones, by = "MCCod", relationship = "many-to-one") %>%
  left_join(defectos, by = "DefCod", relationship = "many-to-one") %>%
  left_join(productos, by = "LinProCod", relationship = "many-to-one")

if (!nrow(lotes)) stop("LOTORD sin lotes con movimiento desde ", fecha_ini, call. = FALSE)
if (anyDuplicated(lotes[c("SucCod", "LotCod")])) stop("LOTORD repite lotes en una sucursal", call. = FALSE)

## Personas
personas <- ConsultaSistema("syscafe", "SELECT PerCod, PerRazSoc FROM NPERSONA")

message(sprintf("Auxiliares: %d calidades, %d lotes (%d sin producto del PyG) y %d personas",
                nrow(calidades), nrow(lotes), sum(is.na(lotes$ProductoPyG)), nrow(personas)))
rm(marcas, nom_comercial, preparaciones, defectos, productos)

# Operación ----
## Resumen diario de compras y entradas
res_diario <- ConsultaSistema("cafesys",
                              sprintf("SELECT TMoDes, SucCod, TipCaf, CalCod,
                                              YEAR(ResFch) AS Anho, MONTH(ResFch) AS Mes,
                                              SUM(TotAjt) AS KilosCompra, SUM(TotKls + AjtKls) AS KilosEntrada
                                       FROM RESDIA
                                       WHERE CiaCod = 10 AND
                                             TMoDes IN ('COMPRAS', 'ENTRADAS') AND
                                             SucCod IN (%s) AND
                                             ResFch >= '%s' AND
                                             ResFch < '%s'
                                       GROUP BY TMoDes, SucCod, TipCaf, CalCod, YEAR(ResFch), MONTH(ResFch)",
                                      paste(sucs$SucCod, collapse = ", "),
                                      format(fecha_ini, "%Y%m%d"),
                                      format(fecha_ej + months(1), "%Y%m%d")
                                      )
                              ) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  left_join(calidades, by = c("TipCaf", "CalCod"), relationship = "many-to-one") %>%
  mutate(Fecha = make_date(Anho, Mes), Calidad = coalesce(Producto, "SIN CALIDAD"))

if (!all(c("COMPRAS", "ENTRADAS") %in% res_diario$TMoDes)) stop("RESDIA sin compras o sin entradas", call. = FALSE)

## Compras de pergamino por calidad
compras <- res_diario %>%
  filter(TMoDes == "COMPRAS", Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha, Calidad) %>%
  summarise(Kilos = sum(KilosCompra, na.rm = TRUE), .groups = "drop")

## Presupuesto de compras
ppto_compras <- .leer_analitica("ANPPTOCOMPRAS") %>%
  group_by(Sucursal, Fecha) %>%
  summarise(Presupuesto = sum(Valor, na.rm = TRUE), .groups = "drop")

## Entradas de pergamino por calidad
entradas <- res_diario %>%
  filter(TMoDes == "ENTRADAS", Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha, Calidad) %>%
  summarise(Kilos = sum(KilosEntrada, na.rm = TRUE), .groups = "drop")

## Municipios
municipios <- CargarDatos("ANDIVIPOLA") %>%
  transmute(CodMun = as.numeric(CodMpio), Departamento = NomDep, Municipio = Mun, lat, lng)

## Scores de proveedores
scores <- read_excel("Scores.xlsx") %>% transmute(Proveedor = LimpiarNombres(PerRazSoc), Score)

## Entradas por proveedor o asociado y municipio
entradas_origen <- ConsultaSistema("cafesys",
                                   sprintf("SELECT SucCod, PrvNit, AsoCed, RegCiuC AS CodMun, TipCaf, CalCod,
                                                   YEAR(RegFchEnt) AS Anho, MONTH(RegFchEnt) AS Mes,
                                                   SUM(RegKlsBru - RegTarEmp - RegTarBru) AS Kilos
                                            FROM REGTRN
                                            WHERE CiaCod = 10 AND
                                                  SucCod <> 32 AND
                                                  SucCod IN (%s) AND
                                                  RegFchEnt >= '%s' AND
                                                  RegFchEnt < '%s'
                                            GROUP BY SucCod, PrvNit, AsoCed, RegCiuC, TipCaf, CalCod,
                                                     YEAR(RegFchEnt), MONTH(RegFchEnt)",
                                           paste(sucs$SucCod, collapse = ", "),
                                           format(fecha_ini, "%Y%m%d"),
                                           format(fecha_ej + months(1), "%Y%m%d")
                                           )
                                   ) %>%
  mutate(PerCod = ifelse(coalesce(AsoCed, 0) == 0, PrvNit, AsoCed)) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  left_join(calidades, by = c("TipCaf", "CalCod"), relationship = "many-to-one") %>%
  left_join(personas, by = "PerCod", relationship = "many-to-one") %>%
  group_by(Sucursal, Fecha = make_date(Anho, Mes), Calidad = coalesce(Producto, "SIN CALIDAD"),
           Proveedor = coalesce(PerRazSoc, paste("SIN NOMBRE", PerCod)), CodMun) %>%
  summarise(Kilos = sum(Kilos, na.rm = TRUE), .groups = "drop") %>%
  left_join(municipios, by = "CodMun", relationship = "many-to-one") %>%
  left_join(scores, by = "Proveedor", relationship = "many-to-one")

if (!nrow(entradas_origen)) stop("REGTRN sin entradas en el periodo", call. = FALSE)

## Paretos del mes y del acumulado, por sucursal y total de trilladoras
origen_periodos <- entradas_origen %>%
  bind_rows(mutate(entradas_origen, Sucursal = "TOTAL")) %>%
  group_by(Sucursal, Fecha, Proveedor, CodMun) %>%
  summarise(Kilos = sum(Kilos), .groups = "drop") %>%
  .por_periodo()

paretos <- bind_rows(.pareto(mutate(origen_periodos, Origen = Proveedor), "PROVEEDORES"),
                     .pareto(mutate(origen_periodos, Origen = as.character(CodMun)), "MUNICIPIOS"))

## Score de cumplimiento ponderado por kilos
# Sin score se estima con el percentil 40 de la sucursal en el mes o, si no hay, con el 20 de todas.
# En el acumulado cuenta el mayor score mensual de cada proveedor en la sucursal
score_periodos <- entradas_origen %>%
  group_by(Sucursal, Fecha, Proveedor) %>%
  summarise(Kilos = sum(Kilos), Score = first(Score), .groups = "drop") %>%
  group_by(Sucursal, Fecha) %>%
  mutate(Score = coalesce(Score, quantile(Score, 0.4, na.rm = TRUE, names = FALSE))) %>%
  ungroup() %>%
  mutate(Score = coalesce(Score, quantile(Score, 0.2, na.rm = TRUE, names = FALSE))) %>%
  .por_periodo() %>%
  group_by(Periodo, Sucursal, Fecha, Proveedor) %>%
  summarise(Kilos = sum(Kilos), Score = max(Score), .groups = "drop")

score_proveedores <- score_periodos %>%
  bind_rows(mutate(score_periodos, Sucursal = "TOTAL")) %>%
  group_by(Periodo, Sucursal, Fecha) %>%
  summarise(Score = weighted.mean(Score, Kilos), .groups = "drop")

## Entradas de los puntos de compra
# La Plata es el almacén 1 para el café Monserrate de Bachué. En Popayán son las entradas desde el Huila
entradas_puntos <- ConsultaSistema("cafesys",
                                   sprintf("SELECT RAlmCod, TipCaf, CalCod,
                                                   YEAR(RAlmTiqFch) AS Anho, MONTH(RAlmTiqFch) AS Mes,
                                                   SUM(RAlmKlsBru - RAlmKlsEmp) AS Kilos
                                            FROM REGALM
                                            WHERE CiaCod = 10 AND
                                                  RAlmTiqFch >= '%s' AND
                                                  RAlmTiqFch < '%s'
                                            GROUP BY RAlmCod, TipCaf, CalCod, YEAR(RAlmTiqFch), MONTH(RAlmTiqFch)",
                                           format(fecha_ini, "%Y%m%d"),
                                           format(fecha_ej + months(1), "%Y%m%d")
                                           )
                                   ) %>%
  left_join(calidades, by = c("TipCaf", "CalCod"), relationship = "many-to-one") %>%
  mutate(Fecha = make_date(Anho, Mes),
         PuntoCompra = case_when(RAlmCod == 1 & grepl("MONSERRATE", Producto) ~ "LA PLATA",
                                 RAlmCod == 2 ~ "BOLIVAR",
                                 RAlmCod == 3 ~ "MANZANAREZ",
                                 RAlmCod == 4 ~ "UNION-NARIÑO"),
         Sucursal = case_when(PuntoCompra == "LA PLATA" ~ "BACHUÉ",
                              PuntoCompra == "BOLIVAR" ~ "MEDELLÍN",
                              PuntoCompra == "MANZANAREZ" ~ "PEREIRA",
                              PuntoCompra == "UNION-NARIÑO" ~ "POPAYÁN")) %>%
  filter(!is.na(PuntoCompra)) %>%
  bind_rows(entradas_origen %>%
              filter(Sucursal == "POPAYÁN", between(CodMun, 41000, 41999)) %>%
              mutate(PuntoCompra = "LA PLATA"),
            entradas_origen %>%
              filter(Sucursal == "HUILA", CodMun == 41306) %>%
              mutate(PuntoCompra = "GIGANTE"),
            res_diario %>%
              filter(TMoDes == "ENTRADAS", Sucursal == "PEREIRA", CalCod == 125) %>%
              mutate(PuntoCompra = "MANZANAREZ", Kilos = KilosEntrada)) %>%
  group_by(Sucursal, Fecha, PuntoCompra) %>%
  summarise(Kilos = sum(Kilos, na.rm = TRUE), .groups = "drop")

## Traslados recibidos en Arenales
tras_arenales <- ConsultaSistema("syscafe",
                                 sprintf("SELECT KPnaProfCo, YEAR(KPnaFch) AS Anho, MONTH(KPnaFch) AS Mes,
                                                 SUM(KPnaSac) AS Valor
                                          FROM PNAKDX1
                                          WHERE SucCod = 32 AND
                                                MTipCod = 82 AND
                                                KPnaFch >= '%s' AND
                                                KPnaFch < '%s'
                                          GROUP BY KPnaProfCo, YEAR(KPnaFch), MONTH(KPnaFch)",
                                         format(fecha_ini, "%Y%m%d"),
                                         format(fecha_ej + months(1), "%Y%m%d")
                                         )
                                 ) %>%
  left_join(traslados_arenales, by = "KPnaProfCo", relationship = "many-to-one") %>%
  transmute(Fecha = make_date(Anho, Mes), Tipo = "TRASLADADAS", Item = coalesce(Producto, "SIN PRODUCTO"), Valor)

## Entradas de Arenales en sacos de 62,5 kg
entradas_arenales <- res_diario %>%
  filter(TMoDes == "ENTRADAS", Sucursal == "ARENALES") %>%
  transmute(Fecha, Tipo = "PROPIAS", Item = Calidad, Valor = KilosEntrada / 62.5) %>%
  bind_rows(tras_arenales) %>%
  group_by(Sucursal = "ARENALES", Fecha, Tipo, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Movimientos de lotes: producción (2) y despachos (3)
movimientos <- ConsultaSistema("cafesys",
                               sprintf("SELECT MTipCod, SucCod, ExcSuc, ExcCod AS LotCod, ExcPNac,
                                               YEAR(ExcFch) AS Anho, MONTH(ExcFch) AS Mes,
                                               SUM(ExcSacD) AS SacosFisicos, SUM(ExcKls) AS Kilos
                                        FROM EXCMVI
                                        WHERE CiaCod = 10 AND
                                              MTipCod IN (2, 3) AND
                                              SucCod IN (%s) AND
                                              ExcFch >= '%s' AND
                                              ExcFch < '%s'
                                        GROUP BY MTipCod, SucCod, ExcSuc, ExcCod, ExcPNac, YEAR(ExcFch), MONTH(ExcFch)",
                                       paste(sucs$SucCod, collapse = ", "),
                                       format(fecha_ini, "%Y%m%d"),
                                       format(fecha_ej + months(1), "%Y%m%d")
                                       )
                               ) %>%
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

## Trillas para terceros
trillas_terceros <- bind_rows("EXCELSOS" = .leer_analitica("ANTRILLTEREXC"),
                              "CONSUMOS Y PASILLAS SACOS DE 70KG" = .leer_analitica("ANTRILLTERCOP"),
                              .id = "Producto") %>%
  transmute(Sucursal, Fecha, Item = "TRILLAS PARA TERCEROS", Producto, Valor)

## Traslados entre trilladoras
traslados <- .leer_analitica("ANTRASLADOS") %>% transmute(Sucursal, Fecha, Item = "EXCELSOS", Valor)

## Producción por producto
produccion <- movimientos %>%
  filter(MTipCod == 2, Sucursal != "ARENALES") %>%
  select(Sucursal, Fecha, Item, Valor = Sacos) %>%
  bind_rows(traslados, trillas_terceros) %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Despachos por producto
desp_trilladoras <- movimientos %>% filter(MTipCod == 3, Sucursal != "ARENALES")

despachos <- desp_trilladoras %>%
  select(Sucursal, Fecha, Item, Valor = Sacos) %>%
  bind_rows(trillas_terceros) %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Despachos de Arenales en sacos de 62,5 kg
despachos_arenales <- movimientos %>%
  filter(MTipCod == 3, Sucursal == "ARENALES") %>%
  left_join(lineas_arenales, by = "LinProCod", relationship = "many-to-one") %>%
  group_by(Sucursal, Fecha, Item = coalesce(Producto, "SIN PRODUCTO")) %>%
  summarise(Valor = sum(Kilos, na.rm = TRUE) / 62.5, .groups = "drop")

## Despachos con la marca de preparación superior
maestro_superiores <- read_excel("MaestroSuperiores.xlsx") %>% select(CodPre, DefCod, Superior)

desp_superiores <- desp_trilladoras %>%
  filter(LimpiarNombres(ProductoPyG) != "CONSUMOS Y PASILLAS SACOS DE 70KG") %>%
  left_join(maestro_superiores, by = c("CodPre", "DefCod"), relationship = "many-to-one")

## Preparaciones para marcar en Admin, primero las que no tienen marca
superiores <- desp_superiores %>%
  group_by(MrcCod, MrcNom, MCCod, MCNom, CodPre, NomPre, DefCod, DefNom, Superior) %>%
  summarise(Sacos = sum(SacosFisicos, na.rm = TRUE), UltimoMes = max(Fecha), .groups = "drop") %>%
  arrange(!is.na(Superior), desc(Sacos))

## Participación de superiores en los despachos
despachos_superiores <- desp_superiores %>%
  group_by(Sucursal, Fecha) %>%
  summarise(Superiores = sum(SacosFisicos[Superior %in% 1], na.rm = TRUE),
            SinMarca = sum(SacosFisicos[is.na(Superior)], na.rm = TRUE),
            Total = sum(SacosFisicos, na.rm = TRUE), .groups = "drop")

## Oportunidad logística del mes y del acumulado, digitada por logística
oportunidad_logistica <- bind_rows(MES = .leer_analitica("ANOPLOGMENSUAL"),
                                   ACUMULADO = .leer_analitica("ANOPLOGACUM"), .id = "Periodo") %>%
  select(Periodo, Sucursal, Fecha, Valor)

## Metas del año: despachos en sacos por mes y proporción de preparaciones superiores
metas_despachos <- CargarDatos("ANMETASDESPACHOS") %>%
  filter(Item == "DESPACHOS") %>%
  transmute(Anho = as.numeric(Fecha), Sucursal = LimpiarNombres(Sucursal), MetaMes = Valor / 12) %>%
  filter(Anho >= year(fecha_ini), Sucursal %in% sucs$Sucursal)

meta_superiores <- CargarDatos("ANMETASUPREMOS") %>%
  filter(Item == "PORCENTAJE DE SUPREMOS", Sucursal == "TOTAL") %>%
  slice_max(as.numeric(Fecha), n = 1) %>%
  pull(Valor)

if (length(meta_superiores) != 1) stop("ANMETASUPREMOS sin una meta única vigente", call. = FALSE)
if (anyDuplicated(metas_despachos[c("Anho", "Sucursal")])) stop("ANMETASDESPACHOS repite metas", call. = FALSE)

## Rechazos por producto
rechazos <- .leer_por_producto("ANRECHAZOSTRL")

## Reclamos por producto
reclamos <- .leer_por_producto("ANRECLAMOSTRL")

message(sprintf("Compras: %.0f kg. Entradas: %.0f kg en RESDIA y %.0f kg en REGTRN (%.0f%% con score)",
                sum(compras$Kilos), sum(entradas$Kilos), sum(entradas_origen$Kilos),
                100 * sum(entradas_origen$Kilos[!is.na(entradas_origen$Score)]) / sum(entradas_origen$Kilos)))
message(sprintf("Sacos: %.0f producidos, %.0f despachados y %.0f despachados sin producto",
                sum(produccion$Valor), sum(despachos$Valor), sum(despachos$Valor[despachos$Item == "SIN PRODUCTO"])))
message(sprintf("Rechazos: %.0f. Reclamos: %.0f. Preparaciones sin marca: %d",
                sum(rechazos$Valor), sum(reclamos$Valor), sum(is.na(superiores$Superior))))
rm(res_diario, municipios, scores, origen_periodos, score_periodos, tras_arenales, movimientos,
   traslados, desp_trilladoras, maestro_superiores, desp_superiores)

# Contabilidad ----
## Cuentas del ERP
cuentas <- ConsultaSistema("syscafe", "SELECT c.SucCod, c.CtaCod, c.CtaNom, c.CtaIndPyG, t.TGrpActDes AS Tipo,
                                              g.DesTipGto AS Grupo, s.SgpNom AS Subgrupo
                                       FROM NCUENTAS c
                                       LEFT JOIN TipoGast g ON c.CtaGrpCod = g.CodTipGto
                                       LEFT JOIN TipGrpAc t ON g.TGrpActId = t.TGrpActId
                                       LEFT JOIN NSubgrup s ON c.CtaSgpCod = s.SgpCod
                                       WHERE c.CiaCod = 10 AND
                                             c.CtaCod >= '4' AND
                                             c.CtaCod < '80'") %>%
  mutate(CtaCod = as.numeric(CtaCod),
         across(c(CtaNom, Tipo, Grupo, Subgrupo), ~ na_if(LimpiarNombres(.x), "")))

## Movimientos contables de las sucursales y de los productos de Arenales
contabilidad <- ConsultaSistema("syscafe",
                                sprintf("SELECT SucCod, CtbCecCos, CtbCtaBat AS CtaCod, CtbCpbPro, PerCod,
                                                CtbCpbAno AS Anho, CtbCpbMes AS Mes, SUM(CtbValBat) AS Valor
                                         FROM CTBCPBM1
                                         WHERE CiaCod = 10 AND
                                               CtbCtaBat >= '4' AND
                                               CtbCtaBat < '80' AND
                                               (SucCod IN (%s) OR CtbCpbPro BETWEEN 40000 AND 50000) AND
                                               CtbCpbMes BETWEEN 1 AND 12 AND
                                               CtbCpbAno * 100 + CtbCpbMes BETWEEN %s AND %s
                                         GROUP BY SucCod, CtbCecCos, CtbCtaBat, CtbCpbPro, PerCod,
                                                  CtbCpbAno, CtbCpbMes",
                                        paste(sucs$SucCod, collapse = ", "),
                                        format(fecha_ini, "%Y%m"),
                                        format(fecha_ej, "%Y%m")
                                        )
                                ) %>%
  mutate(CtaCod = as.numeric(CtaCod), Fecha = make_date(Anho, Mes)) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  left_join(cuentas, by = c("SucCod", "CtaCod"), relationship = "many-to-one")

if (!nrow(contabilidad)) stop("CTBCPBM1 sin movimientos en el periodo", call. = FALSE)

## Cuentas de Arenales sin clasificar, solo para informar en Admin
cuentas_sin_clasificar <- contabilidad %>%
  filter(between(CtbCpbPro, 40000, 50000)) %>%
  mutate(Motivo = case_when(is.na(CtaNom) & is.na(CtaIndPyG) ~ "No existe en NCUENTAS",
                            !CtaIndPyG %in% "S" ~ "No está marcada para el PyG",
                            is.na(Grupo) & is.na(Subgrupo) ~ "Sin grupo ni subgrupo",
                            is.na(Grupo) ~ "Sin grupo",
                            is.na(Subgrupo) ~ "Sin subgrupo")) %>%
  filter(!is.na(Motivo)) %>%
  group_by(SucCod, CtaCod, CtaNom, Grupo, Subgrupo, Motivo, Fecha) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Contabilidad de las trilladoras: sin el tercero 99 ni las cuentas que el informe excluye
cont_trilladoras <- contabilidad %>%
  filter(Sucursal != "ARENALES", CtaIndPyG == "S", !PerCod %in% 99,
         !CtaCod %in% c(73013515050, 73013520050, 73013526050, 73013530050, 73013535050, 73013550050, 73013555050))

message(sprintf("Contabilidad: %d registros. Arenales: %d cuentas sin clasificar", nrow(contabilidad),
                n_distinct(cuentas_sin_clasificar$SucCod, cuentas_sin_clasificar$CtaCod)))
rm(cuentas)

# Ingresos y costos de trilladoras ----
## Costo estándar por saco, producto y año
costo_estandar <- CargarDatos("ANCOSTOEST") %>%
  transmute(Anho = as.numeric(Fecha), Sucursal = LimpiarNombres(Sucursal), Producto = LimpiarNombres(Producto),
            CostoEstandar = Valor)

## Ingresos: sacos despachados por su costo estándar. Las trillas para terceros usan el de su producto
ingresos <- despachos %>%
  filter(Item != "TRILLAS PARA TERCEROS") %>%
  mutate(Producto = Item) %>%
  bind_rows(trillas_terceros) %>%
  mutate(Anho = year(Fecha)) %>%
  left_join(costo_estandar, by = c("Anho", "Sucursal", "Producto"), relationship = "many-to-one")

sin_costo <- ingresos %>% filter(is.na(CostoEstandar), coalesce(Valor, 0) != 0) %>% distinct(Anho, Sucursal, Producto)
if (nrow(sin_costo)) warning("Despachos sin costo estándar, no suman ingresos: ",
                             paste(sin_costo$Anho, sin_costo$Sucursal, sin_costo$Producto, collapse = "; "),
                             call. = FALSE)

ingresos <- ingresos %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor * CostoEstandar, na.rm = TRUE), .groups = "drop")

## Presupuesto mensual de costos fijos. La tabla guarda el valor del año en miles
ppto_fijos <- CargarDatos("ANPYGPTCOS") %>%
  mutate(Anho = as.numeric(Fecha), across(c(Sucursal, Tipo, Grupo, Subgrupo), LimpiarNombres)) %>%
  filter(Tipo == "FIJOS", Sucursal %in% setdiff(sucs$Sucursal, "ARENALES")) %>%
  group_by(Anho, Sucursal, Grupo, Subgrupo) %>%
  summarise(Presupuesto = sum(ValPtoCostos, na.rm = TRUE) * 1000 / 12, .groups = "drop") %>%
  inner_join(tibble(Fecha = seq(fecha_ini, fecha_ej, by = "month"), Anho = year(Fecha)), by = "Anho",
             relationship = "many-to-many") %>%
  select(-Anho)

if (!nrow(ppto_fijos)) stop("ANPYGPTCOS sin presupuesto de costos fijos en el periodo", call. = FALSE)

## Costos fijos por grupo y subgrupo, sin puntos de compra
costos_fijos <- cont_trilladoras %>%
  filter(Tipo == "FIJO", !CtbCecCos %in% puntos_compra$CtbCecCos, !grepl("TRILLA", CtaNom)) %>%
  group_by(Sucursal, Fecha, Grupo, Subgrupo) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop") %>%
  full_join(ppto_fijos, by = c("Sucursal", "Fecha", "Grupo", "Subgrupo"), relationship = "one-to-one") %>%
  filter(!Grupo %in% c("VIGILANCIA", "PREDIAL Y ALUMBRADO"),
         !Subgrupo %in% c("PUNTO DE COMPRA", "PUNTOS DE COMPRA", "IMPUESTOS ASUMIDOS")) %>%
  mutate(Valor = coalesce(Valor, 0),
         # Los beneficios por mera liberalidad no se presupuestan: se toma lo ejecutado
         Presupuesto = ifelse(Subgrupo %in% "BENEFICIOS MERA LIBERALIDAD", Valor, coalesce(Presupuesto, 0)))

## Energía y movilizadores digitados en Analítica. Hasta 2025 el valor de la energía está en miles
energia <- bind_rows("ENERGÍA KW" = .leer_analitica("ANKWENERGIA"),
                     "ENERGÍA ELÉCTRICA" = .leer_analitica("ANVALENERGIA") %>%
                       mutate(Valor = ifelse(year(Fecha) < 2026, Valor * 1000, Valor)),
                     "MOVILIZADORES" = .leer_analitica("ANMOVILIZADORES"), .id = "Item")

## Costos variables, sin las movilizaciones de los puntos de compra
costos_variables <- cont_trilladoras %>%
  filter(Tipo == "VARIABLE", Grupo == "MOVILIZACIÓN", !CtbCecCos %in% puntos_compra$CtbCecCos,
         !grepl("TRASLADO CASA", CtaNom)) %>%
  mutate(Item = "MOVILIZACIONES") %>%
  bind_rows(energia) %>%
  filter(Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

message(sprintf("Millones: %.1f ingresos, %.1f fijos (presupuesto %.1f), %.1f energía y %.1f movilizaciones",
                sum(ingresos$Valor) / 1e6, sum(costos_fijos$Valor) / 1e6, sum(costos_fijos$Presupuesto) / 1e6,
                sum(costos_variables$Valor[costos_variables$Item == "ENERGÍA ELÉCTRICA"]) / 1e6,
                sum(costos_variables$Valor[costos_variables$Item == "MOVILIZACIONES"]) / 1e6))
rm(trillas_terceros, sin_costo, ppto_fijos, energia)

# Puntos de compra ----
## Costos de cada punto por grupo y subgrupo
costos_puntos <- cont_trilladoras %>%
  inner_join(puntos_compra, by = "CtbCecCos", relationship = "many-to-one") %>%
  filter(!is.na(Tipo), !grepl("TRASLADO", CtaNom), !Grupo %in% c("VIGILANCIA", "PREDIAL Y ALUMBRADO"),
         !CtaNom %in% c("SERVICIO DE ESCOLTA", "FLETES PERGAMINO", "FLETES CAFE PERGAMINO")) %>%
  group_by(Sucursal, Fecha, PuntoCompra, Grupo, Subgrupo) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Ingresos de cada punto: sus sacos de 70 kg con la mezcla de producción y el costo estándar de la trilladora
mezcla <- produccion %>%
  group_by(Sucursal, Fecha) %>%
  mutate(Parte = Valor / sum(Valor), Anho = year(Fecha)) %>%
  ungroup() %>%
  inner_join(costo_estandar, by = c("Anho", "Sucursal", "Item" = "Producto"), relationship = "many-to-one") %>%
  filter(is.finite(Parte)) %>%
  group_by(Sucursal, Fecha) %>%
  summarise(ConCosto = sum(Parte), CostoSaco = sum(Parte * CostoEstandar, na.rm = TRUE), .groups = "drop")

ingresos_puntos <- entradas_puntos %>%
  left_join(mezcla, by = c("Sucursal", "Fecha"), relationship = "many-to-one") %>%
  transmute(Sucursal, Fecha, PuntoCompra, Kilos,
            Sacos = Kilos / 70 * coalesce(ConCosto, 0), Ingresos = Kilos / 70 * coalesce(CostoSaco, 0))

# Cortes y utilidad ----
## Valor fijado a mano en la app anterior para los cortes de Medellín, por validar
ajustes_cortes <- tribble(~Sucursal,  ~Fecha,                ~Ajuste,
                          "MEDELLÍN", as.Date("2025-01-01"), 71075.85,
                          "MEDELLÍN", as.Date("2025-02-01"), 110711.93)

## Cortes de trilla con sus kilos, la merma y el valor obtenido por saco
cortes_erp <- ConsultaSistema("syscafe",
                              sprintf("SELECT SucCod, CorNum, CalCod, CorBrrdo, CorFch,
                                              SUM(CVlrObt) AS ValorSaco, SUM(CTotKlsO) AS Kilos,
                                              MAX(CASE WHEN CorReg = 1 THEN CorPrmUso ELSE 0 END) AS KilosSaco,
                                              SUM(CASE WHEN CorRegNom = 'MERMA' THEN CTotKlsO ELSE 0 END) AS Merma
                                       FROM CORTRLL
                                       WHERE CiaCod = 10 AND
                                             CorEst <> 3 AND
                                             CorProvis = 0 AND
                                             CorAjs = 0 AND
                                             SucCod <> 32 AND
                                             SucCod IN (%s) AND
                                             CorFch >= '%s' AND
                                             CorFch < '%s'
                                       GROUP BY SucCod, CorNum, CalCod, CorBrrdo, CorFch",
                                      paste(sucs$SucCod, collapse = ", "),
                                      format(fecha_ini, "%Y%m%d"),
                                      format(fecha_ej + months(1), "%Y%m%d")
                                      )
                              ) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  mutate(CorFch = as.Date(CorFch))

if (!nrow(cortes_erp)) stop("CORTRLL sin cortes en el periodo", call. = FALSE)

sin_kilos <- cortes_erp %>% filter(coalesce(KilosSaco, 0) <= 0, ValorSaco != 0)
if (nrow(sin_kilos)) warning("Cortes sin kilos por saco, no suman: ", toString(unique(sin_kilos$CorNum)), call. = FALSE)

## Resultado de los cortes, en el mes en que empezó cada uno
cortes <- cortes_erp %>%
  filter(KilosSaco > 0) %>%
  group_by(SucCod, CorNum, CalCod, CorBrrdo) %>%
  mutate(Fecha = PrimerDia(min(CorFch)), Sacos = round(Kilos / KilosSaco, 2)) %>%
  group_by(Sucursal, Fecha) %>%
  summarise(Calculado = sum(round(ValorSaco * Sacos, 2), na.rm = TRUE), Sacos = sum(Sacos), .groups = "drop") %>%
  full_join(ajustes_cortes, by = c("Sucursal", "Fecha"), relationship = "one-to-one") %>%
  mutate(Valor = coalesce(Ajuste, Calculado))

## Otros ingresos, digitados en miles
otros_ingresos <- .leer_analitica("ANOTROSINGRESOS") %>%
  distinct() %>%
  filter(Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE) * 1000, .groups = "drop")

## Otros costos: rechazos al costo estándar, merma al costo del cisco y los digitados en miles
costo_cisco <- CargarDatos("ANMETASCOSTOS") %>%
  filter(Item == "COSTO CISCO") %>%
  transmute(Anho = as.numeric(Fecha), Sucursal = LimpiarNombres(Sucursal), CostoCisco = Valor)

otros_costos <- bind_rows("COSTOS DE RECHAZOS" = rechazos %>%
                            filter(Valor != 0) %>%
                            mutate(Anho = year(Fecha)) %>%
                            left_join(costo_estandar, by = c("Anho", "Sucursal", "Item" = "Producto"),
                                      relationship = "many-to-one") %>%
                            transmute(Sucursal, Fecha, Valor = Valor * CostoEstandar),
                          "COSTO DE CISCO" = cortes_erp %>%
                            filter(Merma != 0) %>%
                            mutate(Fecha = PrimerDia(CorFch), Anho = year(Fecha)) %>%
                            left_join(costo_cisco, by = c("Anho", "Sucursal"), relationship = "many-to-one") %>%
                            transmute(Sucursal, Fecha, Valor = Merma * CostoCisco),
                          "OTROS COSTOS" = .leer_analitica("ANOTROSCOSTOS") %>%
                            filter(Sucursal != "ARENALES") %>%
                            transmute(Sucursal, Fecha, Valor = coalesce(Valor, 0) * 1000), .id = "Item")

sin_costo <- otros_costos %>% filter(is.na(Valor)) %>% distinct(Item, Anho = year(Fecha), Sucursal)
if (nrow(sin_costo)) warning("Otros costos sin costo unitario, no suman: ",
                             paste(sin_costo$Item, sin_costo$Anho, sin_costo$Sucursal, collapse = "; "), call. = FALSE)

otros_costos <- otros_costos %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Utilidad operacional, antes del corte y neta
utilidad <- bind_rows(Ingresos = ingresos,
                      CostosFijos = costos_fijos,
                      CostosVariables = filter(costos_variables, Item %in% c("ENERGÍA ELÉCTRICA", "MOVILIZACIONES")),
                      OtrosIngresos = otros_ingresos,
                      OtrosCostos = otros_costos,
                      PuntosCompra = costos_puntos,
                      Cortes = cortes, .id = "Concepto") %>%
  mutate(Concepto = factor(Concepto, c("Ingresos", "CostosFijos", "CostosVariables", "OtrosIngresos", "OtrosCostos",
                                       "PuntosCompra", "Cortes"))) %>%
  group_by(Sucursal, Fecha, Concepto) %>%
  summarise(Valor = sum(Valor), .groups = "drop") %>%
  pivot_wider(names_from = Concepto, values_from = Valor, values_fill = 0, names_expand = TRUE) %>%
  mutate(UtOperacional = Ingresos - CostosFijos - CostosVariables,
         UtAntesCorte = UtOperacional + OtrosIngresos - OtrosCostos - PuntosCompra,
         UtNeta = UtAntesCorte + Cortes)

message("Utilidad en millones:\n",
        paste(capture.output(utilidad %>%
                               group_by(Anho = year(Fecha)) %>%
                               summarise(across(Ingresos:UtNeta, ~ round(sum(.x) / 1e6, 2))) %>%
                               as.data.frame() %>%
                               print(row.names = FALSE, width = 200)), collapse = "\n"))
message("Cortes con ajuste manual: ",
        with(filter(cortes, !is.na(Ajuste)),
             paste0(Sucursal, " ", format(Fecha, "%Y-%m"), " calculado ", round(Calculado), " y ajustado ",
                    round(Ajuste), collapse = "; ")))
rm(mezcla, cortes_erp, sin_kilos, sin_costo, costo_cisco)

tictoc::toc()
