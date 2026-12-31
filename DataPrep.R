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

## Totales por año en millones, para revisar en el registro
.resumen_anual <- function(datos) {
  resumen <- datos %>%
    group_by(Anho = year(Fecha)) %>%
    summarise(across(where(is.numeric), ~ round(sum(.x) / 1e6, 2)))
  paste(capture.output(print(as.data.frame(resumen), row.names = FALSE, width = 200)), collapse = "\n")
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

## Rubro del PyG de Arenales para cada grupo de cuentas del ERP
rubros_arenales <- tribble(~Grupo,                          ~Categoria,             ~Rubro,
                           "INGRESOS OPERACIONALES",        "INGRESOS",             "INGRESOS",
                           "INGRESOS NO OPERACIONALES",     "OTROS INGRESOS",       "OTROS INGRESOS",
                           "COSTO DE VENTAS",               "COSTOS",               "COSTOS",
                           "TRASLADOS A COSTO DE VENTAS",   "COSTOS",               "COSTOS",
                           "MANO DE OBRA DIRECTA",          "COSTOS OPERACIONALES", "COSTO DE PERSONAL",
                           "EMPAQUE",                       "COSTOS OPERACIONALES", "EMPAQUES",
                           "FLETES",                        "COSTOS OPERACIONALES", "FLETES DE VENTA",
                           "ICA",                           "COSTOS OPERACIONALES", "ICA",
                           "ENERGÍA",                       "COSTOS OPERACIONALES", "ENERGÍA ELÉCTRICA",
                           "MOVILIZACIÓN",                  "COSTOS OPERACIONALES", "MOVILIZACIONES",
                           "SEGUROS SUCURSALES",            "COSTOS OPERACIONALES", "SEGUROS",
                           "SEGURO DE EXISTENCIA",          "COSTOS OPERACIONALES", "SEGUROS",
                           "SEGUROS CAFÉ TRANSPORTADO",     "COSTOS OPERACIONALES", "SEGUROS",
                           "MANTENIMIENTO SUCURSALES",      "COSTOS OPERACIONALES", "MANTENIMIENTO Y REPARACIONES",
                           "FUNCIONAMIENTO",                "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "SERVICIOS PÚBLICOS",            "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "VIGILANCIA",                    "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "PREDIAL Y ALUMBRADO",           "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "COSTOS LEGALES SUCURSALES",     "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "COSTOS DE VIAJE SUCURSALES",    "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "CONTRIBUCIÓN CAFETERA",         "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "GASTOS DE PUERTO",              "COSTOS OPERACIONALES", "FUNCIONAMIENTO",
                           "FINANCIEROS",                   "OTROS GASTOS",         "FINANCIEROS",
                           "CUATRO POR MIL",                "OTROS GASTOS",         "CUATRO POR MIL",
                           "DEPRECIACIÓN Y AMORTIZACIÓN",   "OTROS GASTOS",         "DEPRECIACIÓN",
                           "GASTOS DE PERSONAL",            "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "GASTOS DE VIAJE",               "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "GASTOS LEGALES",                "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "HONORARIOS",                    "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "ARRENDAMIENTOS",                "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "CONTRIBUCIONES Y AFILIACIONES", "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "SEGUROS OFICINA PRINCIPAL",     "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "MANTENIMIENTO OFI PRINCIPAL",   "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "SERVICIOS",                     "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "IMPUESTOS",                     "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "DIVERSOS",                      "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "CORPORATIVO",                   "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "COMISIONES",                    "OTROS GASTOS",         "OFICINA PRINCIPAL",
                           "RACAFÉ AG",                     "OTROS GASTOS",         "OFICINA PRINCIPAL")

# Validación de unicidad
stopifnot(!anyDuplicated(sucs$SucCod), !anyDuplicated(puntos_compra$CtbCecCos),
          !anyDuplicated(lineas_arenales$LinProCod), !anyDuplicated(traslados_arenales$KPnaProfCo),
          !anyDuplicated(rubros_arenales$Grupo))

## Calidades de pergamino
calidades <- ConsultaSistema("cafesys", "SELECT TipCaf, CalCod, CalNom AS Producto FROM CALTRN") %>%
  mutate(Producto = recode(LimpiarNombres(Producto), "MOLIDOS" = "PASILLA MOLIDO", "SOLUBLE" = "PASILLA SOLUBLE"),
         Seco = (TipCaf %in% 1 & CalCod %in% 1) | grepl("SECO.*CUNDINAMARCA", Producto),
         Pergamino = ifelse(Seco, "PERGAMINO SECO", "ESPECIALES"))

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

message("Pergamino seco: ", paste(sort(unique(calidades$Producto[calidades$Seco])), collapse = ", "))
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
  mutate(Fecha = make_date(Anho, Mes), Calidad = coalesce(Producto, "SIN CALIDAD"),
         Pergamino = coalesce(Pergamino, "ESPECIALES"))

if (!all(c("COMPRAS", "ENTRADAS") %in% res_diario$TMoDes)) stop("RESDIA sin compras o sin entradas", call. = FALSE)

## Compras de pergamino por calidad
compras <- res_diario %>%
  filter(TMoDes == "COMPRAS", Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha, Pergamino, Calidad) %>%
  summarise(Kilos = sum(KilosCompra, na.rm = TRUE), .groups = "drop")

## Presupuesto de compras
ppto_compras <- .leer_analitica("ANPPTOCOMPRAS") %>%
  group_by(Sucursal, Fecha) %>%
  summarise(Presupuesto = sum(Valor, na.rm = TRUE), .groups = "drop")

## Entradas de pergamino por calidad
entradas <- res_diario %>%
  filter(TMoDes == "ENTRADAS", Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha, Pergamino, Calidad) %>%
  summarise(Kilos = sum(KilosEntrada, na.rm = TRUE), .groups = "drop")

## Municipios
municipios <- CargarDatos("ANDIVIPOLA") %>%
  transmute(CodMun = as.numeric(CodMpio), Departamento = NomDep, Municipio = Mun, lat, lng)

## Scores de proveedores
scores <- read_excel("Scores.xlsx") %>% transmute(Proveedor = LimpiarNombres(PerRazSoc), Score)

## Entradas por proveedor o asociado y municipio
# RESDIA no guarda el origen: los tiquetes activos solo dicen cómo se reparten sus kilos
tiquetes <- ConsultaSistema("cafesys",
                                   sprintf("SELECT SucCod, PrvNit, AsoCed, RegCiuC AS CodMun, TipCaf, CalCod,
                                                   YEAR(RegFchEnt) AS Anho, MONTH(RegFchEnt) AS Mes,
                                                   SUM(RegKlsBru - RegTarEmp - RegTarBru - COALESCE(RegKlsRec, 0) +
                                                       COALESCE(RegAjtKls, 0)) AS Kilos
                                            FROM REGTRN
                                            WHERE CiaCod = 10 AND
                                                  CEsCod = 'AC' AND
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
           Pergamino = coalesce(Pergamino, "ESPECIALES"),
           Identificacion = sprintf("%.0f", PerCod),
           Proveedor = coalesce(PerRazSoc, paste("SIN NOMBRE", PerCod)), CodMun) %>%
  summarise(Kilos = sum(Kilos, na.rm = TRUE), .groups = "drop") %>%
  filter(Kilos > 0)

if (!nrow(tiquetes)) stop("REGTRN sin entradas en el periodo", call. = FALSE)

# Reparto por sucursal, mes y calidad. Los kilos de RESDIA sin ningún tiquete quedan como SIN TIQUETE
entradas_origen <- res_diario %>%
  filter(TMoDes == "ENTRADAS", Sucursal != "ARENALES") %>%
  group_by(Sucursal, Fecha, Calidad, Pergamino) %>%
  summarise(Resumen = sum(KilosEntrada, na.rm = TRUE), .groups = "drop") %>%
  filter(Resumen != 0) %>%
  left_join(tiquetes, by = c("Sucursal", "Fecha", "Calidad", "Pergamino"), relationship = "one-to-many") %>%
  group_by(Sucursal, Fecha, Calidad, Pergamino) %>%
  mutate(Kilos = Resumen * coalesce(Kilos / sum(Kilos), 1)) %>%
  ungroup() %>%
  mutate(across(c(Identificacion, Proveedor), ~ coalesce(.x, "SIN TIQUETE"))) %>%
  select(-Resumen) %>%
  left_join(municipios, by = "CodMun", relationship = "many-to-one") %>%
  left_join(scores, by = "Proveedor", relationship = "many-to-one")

if (abs(sum(entradas_origen$Kilos) - sum(entradas$Kilos)) > 1) {
  stop("Las entradas por origen no suman lo mismo que RESDIA", call. = FALSE)
}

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
score_mensual <- entradas_origen %>%
  group_by(Sucursal, Fecha, Proveedor) %>%
  summarise(Kilos = sum(Kilos), Score = first(Score), .groups = "drop") %>%
  mutate(Estimado = is.na(Score)) %>%
  group_by(Sucursal, Fecha) %>%
  mutate(Score = coalesce(Score, quantile(Score, 0.4, na.rm = TRUE, names = FALSE))) %>%
  ungroup() %>%
  mutate(Score = coalesce(Score, quantile(Score, 0.2, na.rm = TRUE, names = FALSE)))

score_periodos <- score_mensual %>%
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

## Participación de superiores en los despachos, por lote
despachos_superiores <- desp_superiores %>%
  group_by(Sucursal, Fecha, LotCod, MrcNom, MCNom, NomPre, DefNom, Superior) %>%
  summarise(Superiores = sum(SacosFisicos[Superior %in% 1], na.rm = TRUE),
            SinMarca = sum(SacosFisicos[is.na(Superior)], na.rm = TRUE),
            Total = sum(SacosFisicos, na.rm = TRUE), .groups = "drop")

## Oportunidad logística del mes y del acumulado, digitada por logística
oportunidad_logistica <- bind_rows(MES = .leer_analitica("ANOPLOGMENSUAL"),
                                   ACUMULADO = .leer_analitica("ANOPLOGACUM"), .id = "Periodo") %>%
  select(Periodo, Sucursal, Fecha, Valor)

## Metas de cada año: despachos en sacos por mes y proporción de preparaciones superiores, con la vigente aparte
metas_despachos <- CargarDatos("ANMETASDESPACHOS") %>%
  filter(Item == "DESPACHOS") %>%
  transmute(Anho = as.numeric(Fecha), Sucursal = LimpiarNombres(Sucursal), MetaMes = Valor / 12) %>%
  filter(Anho >= year(fecha_ini), Sucursal %in% sucs$Sucursal)

metas_superiores <- CargarDatos("ANMETASUPREMOS") %>%
  filter(Item == "PORCENTAJE DE SUPREMOS", Sucursal == "TOTAL") %>%
  transmute(Anho = as.numeric(Fecha), Meta = Valor)

meta_superiores <- metas_superiores %>%
  slice_max(Anho, n = 1) %>%
  pull(Meta)

if (length(meta_superiores) != 1) stop("ANMETASUPREMOS sin una meta única vigente", call. = FALSE)
if (anyDuplicated(metas_superiores$Anho)) stop("ANMETASUPREMOS repite metas", call. = FALSE)
if (anyDuplicated(metas_despachos[c("Anho", "Sucursal")])) stop("ANMETASDESPACHOS repite metas", call. = FALSE)

## Rechazos por producto
rechazos <- .leer_por_producto("ANRECHAZOSTRL")

## Reclamos por producto
reclamos <- .leer_por_producto("ANRECLAMOSTRL")

message(sprintf("Compras: %.0f kg. Entradas: %.0f kg (%.0f%% con score y %.0f kg sin tiquete). Tiquetes: %.0f kg",
                sum(compras$Kilos), sum(entradas$Kilos),
                100 * sum(entradas_origen$Kilos[!is.na(entradas_origen$Score)]) / sum(entradas_origen$Kilos),
                sum(entradas_origen$Kilos[entradas_origen$Proveedor == "SIN TIQUETE"]), sum(tiquetes$Kilos)))
message(sprintf("Sacos: %.0f producidos, %.0f despachados y %.0f despachados sin producto",
                sum(produccion$Valor), sum(despachos$Valor), sum(despachos$Valor[despachos$Item == "SIN PRODUCTO"])))
message(sprintf("Rechazos: %.0f. Reclamos: %.0f. Preparaciones sin marca: %d",
                sum(rechazos$Valor), sum(reclamos$Valor), sum(is.na(superiores$Superior))))
rm(res_diario, tiquetes, municipios, scores, origen_periodos, score_periodos, tras_arenales, movimientos,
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
                            is.na(Grupo) & is.na(Subgrupo) ~ "Sin grupo ni subgrupo",
                            is.na(Grupo) ~ "Sin grupo",
                            is.na(Subgrupo) ~ "Sin subgrupo",
                            !Grupo %in% rubros_arenales$Grupo ~ "Grupo sin rubro en el informe")) %>%
  filter(!is.na(Motivo)) %>%
  group_by(SucCod, CtaCod, CtaNom, Grupo, Subgrupo, Motivo, Fecha) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Contabilidad de las trilladoras: sin el tercero 99 ni las cuentas que el informe excluye.
## EnInforme es el costo del informe en el que suma cada registro; lo demás queda como NO SE INCLUYE
cont_trilladoras <- contabilidad %>%
  filter(Sucursal != "ARENALES", CtaIndPyG == "S", !PerCod %in% 99,
         !CtaCod %in% c(73013515050, 73013520050, 73013526050, 73013530050, 73013535050, 73013550050, 73013555050)) %>%
  mutate(EnPunto = CtbCecCos %in% puntos_compra$CtbCecCos,
         SinRubro = Grupo %in% c("VIGILANCIA", "PREDIAL Y ALUMBRADO"),
         EnInforme = case_when(EnPunto & !is.na(Tipo) & !SinRubro & !grepl("TRASLADO", CtaNom) &
                                 !CtaNom %in% c("SERVICIO DE ESCOLTA", "FLETES PERGAMINO",
                                                "FLETES CAFE PERGAMINO") ~ "PUNTOS DE COMPRA",
                               EnPunto ~ "NO SE INCLUYE",
                               Tipo == "FIJO" & !SinRubro & !grepl("TRILLA", CtaNom) &
                                 !Subgrupo %in% c("PUNTO DE COMPRA", "PUNTOS DE COMPRA",
                                                  "IMPUESTOS ASUMIDOS") ~ "COSTOS FIJOS",
                               Tipo == "VARIABLE" & Grupo == "MOVILIZACIÓN" &
                                 !grepl("TRASLADO CASA", CtaNom) ~ "COSTOS VARIABLES",
                               TRUE ~ "NO SE INCLUYE")) %>%
  select(-EnPunto, -SinRubro)

message(sprintf("Contabilidad: %d registros. Arenales: %d cuentas sin clasificar", nrow(contabilidad),
                n_distinct(cuentas_sin_clasificar$SucCod, cuentas_sin_clasificar$CtaCod)))
rm(cuentas)

## Movimientos de costos fijos y variables del año de análisis, uno por línea de comprobante, para la descarga.
## Se unen a los registros anteriores para que tengan las mismas exclusiones y la misma clasificación
registros_costos <- cont_trilladoras %>%
  filter(Tipo %in% c("FIJO", "VARIABLE"), Fecha >= PrimerDia(fecha_ej, uni = "year"))

if (!nrow(registros_costos)) stop("CTBCPBM1 sin costos en el año de análisis", call. = FALSE)

movimientos_costos <- ConsultaSistema("syscafe",
                                      sprintf("SELECT SucCod, CtbCecCos, CtbCtaBat AS CtaCod, CtbCpbPro, PerCod,
                                                      CtbCpbNro, CtbCpbLin, CtbCpbAno AS Anho, CtbCpbMes AS Mes,
                                                      CtbValBat AS Valor
                                               FROM CTBCPBM1
                                               WHERE CiaCod = 10 AND
                                                     CtbCtaBat IN (%s) AND
                                                     SucCod IN (%s) AND
                                                     CtbCpbMes BETWEEN 1 AND 12 AND
                                                     CtbCpbAno * 100 + CtbCpbMes BETWEEN %s AND %s",
                                              paste(sprintf("'%.0f'", unique(registros_costos$CtaCod)),
                                                    collapse = ", "),
                                              paste(sucs$SucCod, collapse = ", "),
                                              format(PrimerDia(fecha_ej, uni = "year"), "%Y%m"),
                                              format(fecha_ej, "%Y%m")
                                              )
                                      ) %>%
  mutate(CtaCod = as.numeric(CtaCod), Fecha = make_date(Anho, Mes)) %>%
  inner_join(registros_costos %>%
               distinct(SucCod, CtbCecCos, CtaCod, CtbCpbPro, PerCod, Fecha, Sucursal, Tipo, Grupo, Subgrupo, CtaNom,
                        EnInforme),
             by = c("SucCod", "CtbCecCos", "CtaCod", "CtbCpbPro", "PerCod", "Fecha"),
             relationship = "many-to-one") %>%
  left_join(puntos_compra %>% select(CtbCecCos, PuntoCompra), by = "CtbCecCos", relationship = "many-to-one") %>%
  transmute(Sucursal, Fecha, Tipo, Grupo, Subgrupo, Cuenta = sprintf("%.0f", CtaCod), NombreCuenta = CtaNom,
            CentroCostos = CtbCecCos, PuntoCompra, Producto = CtbCpbPro, Comprobante = CtbCpbNro,
            Linea = CtbCpbLin, Valor, EnInforme) %>%
  arrange(Sucursal, Fecha, Tipo, Grupo, Subgrupo, Cuenta, Comprobante, Linea)

dif_costos <- sum(movimientos_costos$Valor, na.rm = TRUE) - sum(registros_costos$Valor, na.rm = TRUE)
if (abs(dif_costos) > 1) warning(sprintf("Los movimientos de costos difieren en %.0f pesos de la contabilidad",
                                         dif_costos), call. = FALSE)

message(sprintf("Movimientos de costos: %d, por %.1f millones", nrow(movimientos_costos),
                sum(movimientos_costos$Valor, na.rm = TRUE) / 1e6))
rm(registros_costos, dif_costos)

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
  filter(EnInforme == "COSTOS FIJOS") %>%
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
  filter(EnInforme == "COSTOS VARIABLES") %>%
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
  filter(EnInforme == "PUNTOS DE COMPRA") %>%
  group_by(Sucursal, Fecha, PuntoCompra, Grupo, Subgrupo) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

## Ingresos de cada punto: el pergamino recibido, en sacos de excelso, por el costo estándar del excelso
kilos_saco_excelso <- 96.89 # Kilos de pergamino que rinden un saco de excelso de 70 kg

ingresos_puntos <- entradas_puntos %>%
  mutate(Anho = year(Fecha)) %>%
  left_join(filter(costo_estandar, Producto == "EXCELSOS"), by = c("Anho", "Sucursal"),
            relationship = "many-to-one") %>%
  mutate(Sacos = Kilos / kilos_saco_excelso, Ingresos = Sacos * coalesce(CostoEstandar, 0))

sin_costo <- ingresos_puntos %>% filter(is.na(CostoEstandar)) %>% distinct(Anho, Sucursal)
if (nrow(sin_costo)) warning("Puntos de compra sin costo estándar del excelso, no suman ingresos: ",
                             paste(sin_costo$Anho, sin_costo$Sucursal, collapse = "; "), call. = FALSE)

ingresos_puntos <- select(ingresos_puntos, Sucursal, Fecha, PuntoCompra, Kilos, Sacos, Ingresos)
rm(sin_costo)

# Cortes y utilidad ----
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
  summarise(Valor = sum(round(ValorSaco * Sacos, 2), na.rm = TRUE), Sacos = sum(Sacos), .groups = "drop")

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

message("Utilidad de las trilladoras en millones:\n", .resumen_anual(utilidad))
rm(cortes_erp, sin_kilos, sin_costo, costo_cisco)

# Arenales ----
## Sacos de 62,5 kg facturados por producto
facturacion_arenales <- ConsultaSistema("syscafe",
                                        sprintf("SELECT p.LinProCod, YEAR(f.FcnFec) AS Anho, MONTH(f.FcnFec) AS Mes,
                                                        SUM(d.FcnSacLot) AS Sacos
                                                 FROM FCTFACN1 d
                                                 INNER JOIN FCTFACNA f ON d.FcnNum = f.FcnNum
                                                 LEFT JOIN EXPPEDI1 p ON d.PdcCod = p.PdcCod AND d.PdcLin = p.PdcLin
                                                 WHERE d.CiaCod = 10 AND
                                                       d.FcnSucCod = 32 AND
                                                       f.FcnEtd <> 'A' AND
                                                       f.FcnFec >= '%s' AND
                                                       f.FcnFec < '%s'
                                                 GROUP BY p.LinProCod, YEAR(f.FcnFec), MONTH(f.FcnFec)",
                                                format(fecha_ini, "%Y%m%d"),
                                                format(fecha_ej + months(1), "%Y%m%d")
                                                )
                                        ) %>%
  left_join(lineas_arenales, by = "LinProCod", relationship = "many-to-one") %>%
  group_by(Fecha = make_date(Anho, Mes), Producto = coalesce(Producto, "SIN PRODUCTO")) %>%
  summarise(Sacos = sum(Sacos, na.rm = TRUE), .groups = "drop")

if (!nrow(facturacion_arenales)) stop("FCTFACN1 sin facturas de Arenales en el periodo", call. = FALSE)

## Rechazos digitados en Analítica
rechazos_arenales <- CargarDatos("ANRECHAZOSARE") %>%
  transmute(Fecha = PrimerDia(as.Date(Fecha)), Producto = LimpiarNombres(Producto), Valor) %>%
  filter(between(Fecha, fecha_ini, fecha_ej))

## TRM del último día con dato de cada mes
trm <- ConsultaSistema("syscafe",
                       sprintf("SELECT MedFec AS Dia, MedTRM AS TRM
                                FROM EXPMECAF
                                WHERE MedTRM > 0 AND
                                      MedFec >= '%s' AND
                                      MedFec < '%s'",
                               format(fecha_ini, "%Y%m%d"),
                               format(fecha_ej + months(1), "%Y%m%d")
                               )
                       ) %>%
  mutate(Dia = as.Date(Dia)) %>%
  group_by(Fecha = PrimerDia(Dia)) %>%
  slice_max(Dia, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Fecha, TRM)

## PyG por rubro y producto, con los ingresos en positivo
pyg_arenales <- contabilidad %>%
  filter(between(CtbCpbPro, 40000, 50000)) %>%
  left_join(rubros_arenales, by = "Grupo", relationship = "many-to-one") %>%
  left_join(lineas_arenales, by = c("CtbCpbPro" = "LinProCod"), relationship = "many-to-one") %>%
  mutate(Rubro = case_when(CtaCod == 61351410010 & CtbCpbPro == 49999 & PerCod == 111 ~ "COMPRA DE EMPAQUE",
                           Subgrupo == "INGRESOS OPERACIONALES POR VENTA DE EMPAQUE" ~ "VENTA DE EMPAQUE",
                           grepl("FALTANTES DE CAFÉ|REINTEGRO DE COSTOS", Subgrupo) ~ "OTROS INGRESOS",
                           Subgrupo == "FLETES DE COMPRA" ~ "FLETES DE COMPRA",
                           TRUE ~ Rubro),
         Categoria = case_when(Rubro == "COMPRA DE EMPAQUE" ~ "OTROS GASTOS",
                               Rubro %in% c("VENTA DE EMPAQUE", "OTROS INGRESOS") ~ "OTROS INGRESOS",
                               TRUE ~ Categoria),
         # Los costos del producto 49999 son de consumo
         Producto = case_when(Categoria == "COSTOS" & CtbCpbPro == 49999 ~ "CONSUMO",
                              TRUE ~ coalesce(Producto, "SIN PRODUCTO")),
         Valor = ifelse(Categoria %in% c("INGRESOS", "OTROS INGRESOS"), -Valor, Valor)) %>%
  # Ajuste a los gastos financieros digitado en Analítica
  bind_rows(.leer_analitica("ANFINARENALES") %>%
              transmute(Fecha, Categoria = "OTROS GASTOS", Rubro = "FINANCIEROS", Producto = "AJUSTE",
                        Valor = -Valor)) %>%
  group_by(Fecha, Categoria, Rubro, Producto) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

sin_rubro <- pyg_arenales %>% filter(is.na(Categoria))
if (nrow(sin_rubro)) warning(sprintf("Arenales: %.1f millones sin rubro no suman en el PyG, ver cuentas_sin_clasificar",
                                     sum(sin_rubro$Valor) / 1e6), call. = FALSE)

pyg_arenales <- pyg_arenales %>% filter(!is.na(Categoria))

## Utilidad, con el 35 % de impuesto de renta en los meses con ganancia
utilidad_arenales <- pyg_arenales %>%
  mutate(Categoria = factor(Categoria,
                            c("INGRESOS", "COSTOS", "COSTOS OPERACIONALES", "OTROS INGRESOS", "OTROS GASTOS"),
                            c("Ingresos", "Costos", "CostosOperacionales", "OtrosIngresos", "OtrosGastos"))) %>%
  group_by(Fecha, Categoria) %>%
  summarise(Valor = sum(Valor), .groups = "drop") %>%
  pivot_wider(names_from = Categoria, values_from = Valor, values_fill = 0, names_expand = TRUE) %>%
  mutate(UtBruta = Ingresos - Costos,
         UtOperacional = UtBruta - CostosOperacionales,
         UtAntesImpuesto = UtOperacional + OtrosIngresos - OtrosGastos,
         Impuesto = 0.35 * pmax(UtAntesImpuesto, 0),
         UtNeta = UtAntesImpuesto - Impuesto)

## Inventario y rotación en días, desde el mes anterior al periodo para tener el saldo inicial
inventario_arenales <- ConsultaSistema("syscafe",
                                       sprintf("SELECT CtbSldAno AS Anho, CtbSldMes AS Mes, SUM(CtbSldV2s) AS SaldoFin
                                                FROM CTBSLDC4
                                                WHERE CiaCod = 10 AND
                                                      CONCAT(CtbSldCla, CtbSldGru, CtbSldMay,
                                                             CtbSldSb1, CtbSldSb2) = '14301532' AND
                                                      CtbSldMes BETWEEN 1 AND 12 AND
                                                      CtbSldAno * 100 + CtbSldMes BETWEEN %s AND %s
                                                GROUP BY CtbSldAno, CtbSldMes",
                                               format(fecha_ini - months(1), "%Y%m"),
                                               format(fecha_ej, "%Y%m")
                                               )
                                       ) %>%
  mutate(Fecha = make_date(Anho, Mes)) %>%
  arrange(Fecha) %>%
  mutate(SaldoIni = lag(SaldoFin)) %>%
  inner_join(select(utilidad_arenales, Fecha, Costos), by = "Fecha", relationship = "one-to-one") %>%
  transmute(Fecha, SaldoIni, SaldoFin, Rotacion = 365 / 12 * (SaldoIni + SaldoFin) / 2 / Costos)

## Posición de coproductos del último corte, digitada en Analítica
posicion_coproductos <- CargarDatos("ANPOSCOP") %>%
  mutate(Fecha = as.Date(Fecha)) %>%
  filter(Fecha == max(Fecha), SucursalGrupo == "TOTAL") %>%
  mutate(Tipo = case_when(Tipo == "PRODUCTO TERMINADO" ~ "INVENTARIO",
                          Tipo %in% c("TOTAL VENTAS AL CORTE", "MESES SIG.") ~ "VENTAS",
                          Tipo == "CONTRATOS PENDIENTES" ~ "CONTRATOS")) %>%
  filter(!is.na(Tipo)) %>%
  group_by(Fecha, Tipo, Sucursal, Producto) %>%
  # El valor por kilo se pondera antes de sumar los sacos
  summarise(ValorKilo = weighted.mean(ValorXKilo, Sacos), Sacos = sum(Sacos), .groups = "drop")

if (!nrow(posicion_coproductos)) stop("ANPOSCOP sin la posición de coproductos", call. = FALSE)

message(sprintf("Arenales: %.0f sacos facturados, TRM en %d meses e inventario en %d meses",
                sum(facturacion_arenales$Sacos), nrow(trm), nrow(inventario_arenales)))
message("Utilidad de Arenales en millones:\n", .resumen_anual(utilidad_arenales))
rm(sin_rubro)

# Talento humano ----
## Personal, horas extras y accidentes, digitados en Analítica
talento_humano <- bind_rows("PLANTA DE PERSONAL TOTAL" = .leer_analitica("ANPERSONAL"),
                            "HORAS EXTRAS" = .leer_analitica("ANNUMHOREXTRA"),
                            "HORAS EXTRAS - CANTIDAD EMPLEADOS" = .leer_analitica("ANEMPHOREXTRA"),
                            "COSTO $ HORAS EXTRAS" = .leer_analitica("ANVALHOREXTRA"),
                            "NÚMERO DE ACCIDENTES" = .leer_analitica("ANNUMACCIDENTES"),
                            "CANTIDAD EN DÍAS DE AUSENCIA - ACCIDENTES" = .leer_analitica("ANDIASACCIDENTES"),
                            .id = "Item") %>%
  group_by(Sucursal, Fecha, Item) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

message("Talento humano, total por año:\n",
        paste(capture.output(talento_humano %>%
                               group_by(Item, Anho = year(Fecha)) %>%
                               summarise(Valor = sum(Valor), .groups = "drop") %>%
                               pivot_wider(names_from = Anho, values_from = Valor) %>%
                               as.data.frame() %>%
                               print(row.names = FALSE, width = 200)), collapse = "\n"))

# Metas de energía y movilización ----
## Última meta por saco de cada sucursal y del total
metas_sacos <- bind_rows(CargarDatos("ANMETASKW"), CargarDatos("ANMETASCOSTOS")) %>%
  filter(Item %in% c("KW POR SACO", "COSTO DE MOVILIZACIÓN POR SACO")) %>%
  group_by(Item) %>%
  filter(as.numeric(Fecha) == max(as.numeric(Fecha))) %>%
  ungroup() %>%
  transmute(Anho = as.numeric(Fecha), Sucursal = LimpiarNombres(Sucursal), Item, Meta = Valor)

if (n_distinct(metas_sacos$Item) != 2) stop("ANMETASKW o ANMETASCOSTOS sin metas por saco", call. = FALSE)
if (anyDuplicated(metas_sacos[c("Sucursal", "Item")])) stop("Las metas por saco están repetidas", call. = FALSE)

# Existencias y ofertas ----
## Pergamino en sacos de 70 kg y café sin negociar (DspFac 4), en el último día procesado
# Los códigos de pergamino seco son los de las calidades
pergamino_seco <- calidades %>%
  filter(Seco) %>%
  transmute(Condicion = sprintf("(DspTipCaf = %d AND DspCalCod = %d)", as.integer(TipCaf), as.integer(CalCod))) %>%
  pull(Condicion) %>%
  paste(collapse = " OR ")

existencias <- ConsultaSistema("syscafe",
                               sprintf("SELECT SucCod, MAX(DspFchPro) AS Dia,
                                               SUM(CASE WHEN DspFac <> 4 AND (%s)
                                                        THEN DspEntKls ELSE 0 END) AS KilosSeco,
                                               SUM(CASE WHEN DspFac <> 4 AND NOT (%s)
                                                        THEN DspEntKls ELSE 0 END) AS KilosEspecial,
                                               SUM(CASE WHEN DspFac = 4 THEN DspCsnAK ELSE 0 END) AS CsnConAnticipo,
                                               SUM(CASE WHEN DspFac = 4 THEN DspCsnKls ELSE 0 END) AS CsnTotal,
                                               SUM(CASE WHEN DspFac = 4 THEN DspCsnAV ELSE 0 END) AS CsnSaldoAnticipos
                                        FROM DSPMAT
                                        WHERE CiaCod = 10 AND
                                              SucCod IN (%s) AND
                                              DspFchPro >= (SELECT CAST(MAX(DspFchPro) AS DATE)
                                                            FROM DSPMAT
                                                            WHERE CiaCod = 10)
                                        GROUP BY SucCod",
                                       pergamino_seco, pergamino_seco,
                                       paste(sucs$SucCod, collapse = ", ")
                                       )
                               ) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  transmute(Sucursal, Fecha = as.Date(Dia), PergaminoSeco = KilosSeco / 70, PergaminoEspecial = KilosEspecial / 70,
            CsnConAnticipo, CsnSinAnticipo = CsnTotal - CsnConAnticipo, CsnTotal, CsnSaldoAnticipos)

## Ofertas pendientes en kilos, en el último día procesado
ofertas <- ConsultaSistema("syscafe",
                           sprintf("SELECT SucCod, MAX(OPenFchPro) AS Dia,
                                           SUM(OPenOSldK + OPenOSldA) AS Kilos,
                                           SUM(CASE WHEN DATEDIFF(DAY, OPenAFch, OPenFchPro) > 30
                                                    THEN OPenOSldK + OPenOSldA ELSE 0 END) AS KilosMas30Dias,
                                           SUM(OPenAAntV) AS SaldoAnticipos
                                    FROM OFEPEN
                                    WHERE CiaCod = 10 AND
                                          SucCod IN (%s) AND
                                          OPenFchPro >= (SELECT CAST(MAX(OPenFchPro) AS DATE)
                                                         FROM OFEPEN
                                                         WHERE CiaCod = 10)
                                    GROUP BY SucCod",
                                   paste(sucs$SucCod, collapse = ", ")
                                   )
                           ) %>%
  left_join(sucs, by = "SucCod", relationship = "many-to-one") %>%
  transmute(Sucursal, Fecha = as.Date(Dia), Kilos, KilosMas30Dias, SaldoAnticipos)

if (!nrow(existencias) || !nrow(ofertas)) stop("DSPMAT u OFEPEN sin datos", call. = FALSE)

if (min(max(existencias$Fecha), max(ofertas$Fecha)) < Sys.Date() - 3) {
  warning("Existencias u ofertas con más de tres días de atraso", call. = FALSE)
}

message(sprintf("Existencias al %s: %.0f sacos de pergamino y %.0f kg sin negociar. Ofertas al %s: %.0f kg",
                max(existencias$Fecha), sum(existencias$PergaminoSeco + existencias$PergaminoEspecial),
                sum(existencias$CsnTotal), max(ofertas$Fecha), sum(ofertas$Kilos)))

# Publicación ----
## Datos que usa la app. Se escriben en un temporal y se renombran para no dejar un archivo a medias
ruta_datos <- "APP/data/data.RData"
dir.create(dirname(ruta_datos), showWarnings = FALSE)
ruta_temporal <- tempfile("datos_", tmpdir = dirname(ruta_datos))
save(fecha_ini, fecha_ej, compras, ppto_compras, entradas, entradas_origen, paretos, score_proveedores, score_mensual,
     produccion, despachos, rechazos, reclamos, superiores, despachos_superiores, oportunidad_logistica,
     metas_despachos, meta_superiores, metas_superiores, ingresos, costos_fijos, costos_variables, movimientos_costos,
     entradas_puntos, costos_puntos, ingresos_puntos, kilos_saco_excelso, cortes, otros_ingresos, otros_costos, utilidad,
     entradas_arenales, despachos_arenales,
     facturacion_arenales, rechazos_arenales, pyg_arenales, utilidad_arenales, inventario_arenales, trm,
     posicion_coproductos,
     cuentas_sin_clasificar, talento_humano, metas_sacos, existencias, ofertas, file = ruta_temporal)
Sys.chmod(ruta_temporal, "0664")
if (!file.rename(ruta_temporal, ruta_datos)) stop("No se pudo guardar ", ruta_datos, call. = FALSE)

message(sprintf("Datos guardados en %s (%.1f MB)", ruta_datos, file.size(ruta_datos) / 1e6))

tictoc::toc()
