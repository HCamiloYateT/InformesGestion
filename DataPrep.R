# Configuraciones iniciales ----
ruta_insumos <- "DataPrep/insumos"

## Ventana del informe: año del último mes cerrado y año anterior completo ----
fecha_ej <- seq(racafeCore::PrimerDia(as.Date(format(Sys.time(), tz = "America/Bogota"))), by = "-1 month",
                length.out = 2)[2]
anho_ej <- as.integer(format(fecha_ej, "%Y"))
fecha_ini <- as.Date(sprintf("%d-01-01", anho_ej - 1L))
fecha_fin <- seq(fecha_ej, by = "1 month", length.out = 2)[2]

# Librerías ----
library(racafeBD)
library(racafeCore)
library(dplyr)
library(readxl)

# Funciones ----
## Validación antes de cruzar maestros ----
.catalogo <- function(datos, nombre, clave, campos = character()) {
  columnas <- c(clave, campos)
  faltan <- setdiff(columnas, names(datos))
  if (length(faltan)) stop(nombre, " sin columnas requeridas: ", paste(faltan, collapse = ", "))
  if (!nrow(datos)) stop(nombre, " sin registros")
  datos <- as.data.frame(datos)[columnas]
  for (campo in clave) {
    if (is.character(datos[[campo]])) datos[[campo]] <- trimws(datos[[campo]])
    if (anyNA(datos[[campo]]) || any(datos[[campo]] == "")) stop(nombre, " con clave vacía en ", campo)
  }
  if (anyDuplicated(datos[clave])) stop(nombre, " con clave duplicada: ", paste(clave, collapse = ", "))
  datos
}

## Fuentes auxiliares locales ----
.leer_auxiliar <- function(ruta, nombre) {
  archivo <- file.path(ruta, nombre)
  if (file.exists(archivo)) readxl::read_excel(archivo)
}

# Catálogos y homologaciones ----
## Sucursales y puntos de compra ----
sucursales <- data.frame(
  SucCod = c(15, 20, 26, 30, 32, 35, 50, 55),
  Sucursal = c("BACHUÉ", "MEDELLÍN", "POPAYÁN", "ARMENIA", "ARENALES", "PEREIRA", "BUCARAMANGA", "HUILA")
)
sucursales$TipoSede <- ifelse(sucursales$SucCod == 32, "CENTRO DE MEZCLAS", "TRILLADORA")

puntos_compra <- data.frame(CtbCecCos = 917:922,
                      PuntoCompra = c("MANZANAREZ", "LA PLATA", "BOLIVAR", "UNION-NARIÑO", "GIGANTE", "HONDA"))

## Productos de Arenales ----
lineas_arenales <- data.frame(LinProCod = c(40010, 40100, 40200, 40150, 40050, 40250),
                      Producto = c("CONSUMO", "PASILLA SOLUBLE", "RIPIO", "CONSUMO MEZCLA", "PASILLA MOLIDO",
                                   "ROBUSTA"))
traslados_arenales <- data.frame(KPnaProfCo = c(3, 8, 4, 9, 5, 6, 10),
                                Producto = lineas_arenales$Producto[c(1, 1, 2, 2, 3, 4, 5)])

homologacion <- c(MOLIDOS = "PASILLA MOLIDO", SOLUBLE = "PASILLA SOLUBLE")

# Extracción ----
## Cafesys ----
sedes <- racafeBD::ConsultaSistema("cafesys", paste("SELECT DISTINCT SucCod FROM NSUCURSA WHERE CiaCod = 10",
                                                    "AND SucCod IN (15, 20, 26, 30, 32, 35, 50, 55)"))
calidades <- racafeBD::ConsultaSistema("cafesys", "SELECT TipCaf, CalCod, CalNom AS Producto FROM CALTRN")

# Producción (2) y despachos (3) del periodo, resumidos por lote y mes en una sola lectura
.filtro_movimientos <- paste("e.CiaCod = 10 AND e.MTipCod IN (2, 3) AND e.SucCod IN (15, 20, 26, 30, 32, 35, 50, 55)",
                             "AND e.ExcFch >=", format(fecha_ini, "'%Y%m%d'"),
                             "AND e.ExcFch <", format(fecha_fin, "'%Y%m%d'"))
movimientos <- racafeBD::ConsultaSistema("cafesys", paste(
  "SELECT e.MTipCod, e.SucCod, e.ExcSuc, e.ExcCod AS LotCod, e.ExcPNac, YEAR(e.ExcFch) AS Anho,",
  "MONTH(e.ExcFch) AS Mes, SUM(e.ExcSacD) AS SacosFisicos, SUM(e.ExcKls) AS Kilos FROM EXCMVI e WHERE",
  .filtro_movimientos, "GROUP BY e.MTipCod, e.SucCod, e.ExcSuc, e.ExcCod, e.ExcPNac, YEAR(e.ExcFch), MONTH(e.ExcFch)"))

# Solo las órdenes con movimiento: una orden puede ser anterior a la ventana
lotes <- racafeBD::ConsultaSistema("cafesys", paste(
  "SELECT DISTINCT l.SucCod, l.CLotCod AS LotCod, l.CLotLinNeg AS LinNegCod, l.CLotLinPro AS LinProCod,",
  "l.MCCod, l.MrcCod, l.DefCod FROM LOTORD l WHERE l.CiaCod = 10 AND EXISTS (SELECT 1 FROM EXCMVI e",
  "WHERE e.ExcCod = l.CLotCod AND e.ExcSuc = l.SucCod AND", paste0(.filtro_movimientos, ")")))

## ContabRacafe ----
marcas <- racafeBD::ConsultaSistema("syscafe", "SELECT MrcCod, MrcNom FROM NMARCAS")
nombres <- racafeBD::ConsultaSistema("syscafe", "SELECT MCCod, CodPre FROM NMARCOM")
# El texto del nombre comercial está en NNOMCOM o, si no existe allí, en NMARCOM
esquema <- racafeBD::ConsultaSistema("syscafe", paste("SELECT COLUMN_NAME AS Columna FROM INFORMATION_SCHEMA.COLUMNS",
                                                      "WHERE TABLE_NAME = 'NNOMCOM'"))$Columna
nombres_texto <- racafeBD::ConsultaSistema("syscafe", paste(
  "SELECT MCCod, MCNom FROM", if (all(c("MCCod", "MCNom") %in% esquema)) "NNOMCOM" else "NMARCOM"))
preparaciones <- racafeBD::ConsultaSistema("syscafe", "SELECT CodPre, NomPre FROM NPREPARA")
defectos <- racafeBD::ConsultaSistema("syscafe", "SELECT DefCod, DefNom FROM NDEFECTO")
personas <- racafeBD::ConsultaSistema("syscafe", "SELECT PerCod, PerRazSoc FROM NPERSONA")
cuentas <- racafeBD::ConsultaSistema("syscafe", paste(
  "SELECT c.SucCod, c.CtaCod, c.CtaNom, c.CtaIndPyG, t.TGrpActDes AS Tipo, g.DesTipGto AS Grupo,",
  "s.SgpNom AS Subgrupo FROM NCUENTAS c LEFT JOIN TipoGast g ON c.CtaGrpCod = g.CodTipGto",
  "LEFT JOIN TipGrpAc t ON g.TGrpActId = t.TGrpActId LEFT JOIN NSubgrup s ON c.CtaSgpCod = s.SgpCod",
  "WHERE c.CiaCod = 10 AND c.CtaCod >= '4' AND c.CtaCod < '80'"))

# Una lectura contable para trilladoras y Arenales. PerCod solo distingue los terceros con regla propia (99 y 111)
contabilidad <- racafeBD::ConsultaSistema("syscafe", paste(
  "SELECT b.SucCod, b.CtbCpbAno AS Anho, b.CtbCpbMes AS Mes, b.CtbCecCos, b.CtbCtaBat AS CtaCod, b.CtbCpbPro,",
  "CASE WHEN b.PerCod IN (99, 111) THEN b.PerCod ELSE 0 END AS PerCod, SUM(b.CtbValBat) AS Valor",
  "FROM CTBCPBM1 b WHERE b.CiaCod = 10 AND b.CtbCtaBat >= '4' AND b.CtbCtaBat < '80'",
  "AND b.CtbCpbMes BETWEEN 1 AND 12 AND b.CtbCpbAno * 100 + b.CtbCpbMes BETWEEN",
  format(fecha_ini, "%Y%m"), "AND", format(fecha_ej, "%Y%m"),
  "AND (b.SucCod IN (15, 20, 26, 30, 32, 35, 50, 55) OR b.CtbCpbPro BETWEEN 40000 AND 50000)",
  "GROUP BY b.SucCod, b.CtbCpbAno, b.CtbCpbMes, b.CtbCecCos, b.CtbCtaBat, b.CtbCpbPro,",
  "CASE WHEN b.PerCod IN (99, 111) THEN b.PerCod ELSE 0 END"))

## Analítica ----
productos <- racafeBD::CargarDatos("ANPYGCLPRO")
dane <- racafeBD::CargarDatos("ANDIVIPOLA")

## Archivos auxiliares ----
superiores <- .leer_auxiliar(ruta_insumos, "MaestroSuperiores.xlsx")
scores <- .leer_auxiliar(ruta_insumos, "Scores.xlsx")

# Consolidación ----
## Sucursales y calidades ----
sedes <- .catalogo(sedes, "NSUCURSA", "SucCod")
if (!setequal(sedes$SucCod, sucursales$SucCod)) stop("NSUCURSA no coincide con las ocho sedes del informe")
calidades <- .catalogo(calidades, "CALTRN", c("TipCaf", "CalCod"), "Producto")

## Clasificación de lotes ----
productos <- .catalogo(productos, "ANPYGCLPRO", "LinProCod", "ProductoPyG")
productos$LinProCod <- as.numeric(as.character(productos$LinProCod))
productos <- .catalogo(productos, "ANPYGCLPRO", "LinProCod", "ProductoPyG")
lotes <- .catalogo(lotes, "LOTORD", c("SucCod", "LotCod"), c("LinNegCod", "LinProCod", "MCCod", "MrcCod", "DefCod"))
marcas <- .catalogo(marcas, "NMARCAS", "MrcCod", "MrcNom")
nombres <- .catalogo(nombres, "NMARCOM", "MCCod", "CodPre")
# Un código con varios textos los muestra todos, porque solo sirve de etiqueta
nombres_texto <- nombres_texto %>%
  group_by(MCCod) %>%
  summarise(MCNom = paste(unique(MCNom), collapse = " / "))
nombres$MCNom <- nombres_texto$MCNom[match(nombres$MCCod, nombres_texto$MCCod)]
preparaciones <- .catalogo(preparaciones, "NPREPARA", "CodPre", "NomPre")
defectos <- .catalogo(defectos, "NDEFECTO", "DefCod", "DefNom")
lotes$MrcNom <- marcas$MrcNom[match(lotes$MrcCod, marcas$MrcCod)]
lotes$MCNom <- nombres$MCNom[match(lotes$MCCod, nombres$MCCod)]
lotes$CodPre <- nombres$CodPre[match(lotes$MCCod, nombres$MCCod)]
lotes$NomPre <- preparaciones$NomPre[match(lotes$CodPre, preparaciones$CodPre)]
lotes$DefNom <- defectos$DefNom[match(lotes$DefCod, defectos$DefCod)]
lotes$ProductoPyG <- productos$ProductoPyG[match(lotes$LinProCod, productos$LinProCod)]
pendientes <- character()
if (is.null(superiores)) {
  pendientes <- c(pendientes, "MaestroSuperiores.xlsx")
  lotes$Superior <- NA_integer_
} else {
  claves <- c("DefCod", "CodPre")
  superiores <- .catalogo(superiores, "MaestroSuperiores", claves, "Superior")
  lotes <- merge(lotes, superiores, by = claves, all.x = TRUE, sort = FALSE)
  rm(claves)
}

## Personas y municipios ----
personas <- .catalogo(personas, "NPERSONA", "PerCod", "PerRazSoc")
personas$PerRazSoc <- racafeCore::LimpiarNombres(personas$PerRazSoc)
dane <- .catalogo(dane, "ANDIVIPOLA", "CodMpio", c("NomDep", "Mun", "lat", "lng"))
names(dane)[1] <- "CodMun"
if (is.null(scores)) {
  pendientes <- c(pendientes, "Scores.xlsx")
  personas$Score <- NA_real_
} else {
  scores <- .catalogo(scores, "Scores", "PerRazSoc", "Score")
  scores$PerRazSoc <- racafeCore::LimpiarNombres(scores$PerRazSoc)
  scores <- .catalogo(scores, "Scores", "PerRazSoc", "Score")
  personas$Score <- scores$Score[match(personas$PerRazSoc, scores$PerRazSoc)]
}

## Movimientos de lotes ----
if (!nrow(movimientos)) stop("EXCMVI sin movimientos entre ", fecha_ini, " y ", fecha_fin)
movimientos <- movimientos %>%
  mutate(Fecha = as.Date(sprintf("%d-%02d-01", as.integer(Anho), as.integer(Mes))),
         Movimiento = ifelse(MTipCod == 2, "PRODUCCIÓN", "DESPACHOS"),
         # El consumo nacional se empaca en sacos de 62,5 kg y el informe usa sacos de 70 kg
         Sacos = ifelse(ExcPNac == "S", SacosFisicos * 62.5 / 70, SacosFisicos)) %>%
  left_join(lotes, by = c("ExcSuc" = "SucCod", "LotCod")) %>%
  left_join(sucursales, by = "SucCod") %>%
  mutate(Producto = case_when(LinNegCod == 21000 ~ "A LA MEDIDA",
                              ExcPNac == "S" ~ "CONSUMOS Y PASILLAS SACOS DE 70KG",
                              TRUE ~ ProductoPyG)) %>%
  select(-MTipCod, -Anho, -Mes)

## Preparaciones superiores: combinaciones despachadas por las trilladoras ----
# Sin defecto, el lote se identifica solo por marca, nombre y preparación
preparaciones_superiores <- movimientos %>%
  filter(Movimiento == "DESPACHOS", TipoSede == "TRILLADORA",
         ProductoPyG != "CONSUMOS Y PASILLAS SACOS DE 70KG") %>%
  group_by(MrcCod, MrcNom, MCCod, MCNom, CodPre, NomPre, DefCod, DefNom, Superior) %>%
  summarise(Sacos = sum(SacosFisicos, na.rm = TRUE), UltimoMes = max(Fecha), .groups = "drop") %>%
  arrange(!is.na(Superior), desc(Sacos))

## Cuentas del ERP: el PyG usa las marcadas en NCUENTAS, también en Arenales ----
campos <- c("CtaNom", "Tipo", "Grupo", "Subgrupo")
cuentas <- .catalogo(cuentas, "NCUENTAS", c("SucCod", "CtaCod"), c(campos, "CtaIndPyG"))
for (campo in campos) cuentas[[campo]] <- na_if(racafeCore::LimpiarNombres(cuentas[[campo]]), "")

## Contabilidad mensual clasificada ----
if (!nrow(contabilidad)) stop("CTBCPBM1 sin movimientos entre ", fecha_ini, " y ", fecha_ej)
contabilidad <- contabilidad %>%
  mutate(CtaCod = trimws(CtaCod),
         Fecha = as.Date(sprintf("%d-%02d-01", as.integer(Anho), as.integer(Mes))),
         # El PyG de Arenales se define por producto, sin importar la sucursal del comprobante
         EsArenales = coalesce(CtbCpbPro >= 40000 & CtbCpbPro <= 50000, FALSE)) %>%
  left_join(cuentas, by = c("SucCod", "CtaCod")) %>%
  left_join(sucursales, by = "SucCod") %>%
  select(-Anho, -Mes)

## Cuentas de Arenales sin grupo o subgrupo: solo se informan, se corrigen en el ERP ----
cuentas_sin_clasificar <- contabilidad %>%
  mutate(Motivo = case_when(is.na(CtaIndPyG) & is.na(CtaNom) ~ "No existe en NCUENTAS",
                            !CtaIndPyG %in% "S" ~ "No está marcada para el PyG",
                            is.na(Grupo) & is.na(Subgrupo) ~ "Sin grupo ni subgrupo",
                            is.na(Grupo) ~ "Sin grupo",
                            is.na(Subgrupo) ~ "Sin subgrupo")) %>%
  filter(EsArenales, !is.na(Motivo)) %>%
  group_by(SucCod, CtaCod, CtaNom, Motivo, Fecha) %>%
  summarise(Valor = sum(Valor, na.rm = TRUE), .groups = "drop")

# Limpieza ----
calidades$Producto <- toupper(racafeCore::LimpiarNombres(calidades$Producto))
for (nombre in names(homologacion)) {
  calidades$Producto[calidades$Producto == nombre] <- homologacion[[nombre]]
}

if (length(pendientes)) warning("Maestros incompletos. Faltan: ", paste(pendientes, collapse = ", "))

# Resultado ----
maestros <- list(
  sucursales = sucursales, calidades = calidades, productos = productos, lotes = lotes,
  marcas = marcas, nombres = nombres, preparaciones = preparaciones, defectos = defectos, personas = personas,
  dane = dane, cuentas = cuentas, puntos_compra = puntos_compra, lineas_arenales = lineas_arenales,
  traslados_arenales = traslados_arenales, pendientes = pendientes
)

# Insumos de las subsecciones de Admin
admin <- list(preparaciones_superiores = preparaciones_superiores, cuentas_sin_clasificar = cuentas_sin_clasificar)

message(sprintf("Periodo %s a %s: %d movimientos, %d lotes, %d registros contables, %d cuentas sin clasificar",
                format(fecha_ini, "%Y-%m"), format(fecha_ej, "%Y-%m"), nrow(movimientos), nrow(lotes),
                nrow(contabilidad), n_distinct(cuentas_sin_clasificar$SucCod, cuentas_sin_clasificar$CtaCod)))

rm(sedes, superiores, scores, nombres_texto, esquema, campos, campo, nombre)
