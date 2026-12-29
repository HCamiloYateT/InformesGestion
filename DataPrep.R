# Configuraciones iniciales ----
ruta_insumos <- "DataPrep/insumos"

# Librerías ----
library(racafeBD)
library(racafeCore)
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
.leer_auxiliar <- function(ruta, nombres) {
  archivos <- file.path(ruta, nombres)
  disponibles <- archivos[file.exists(archivos)]
  if (!length(disponibles)) return(NULL)
  if (length(disponibles) > 1) stop("Hay dos versiones de cuentas de Arenales en ", ruta)
  if (length(nombres) == 1) return(readxl::read_excel(disponibles))
  readxl::read_excel(disponibles, sheet = "V2", skip = 1, col_names = c("CtaCod", "CategoriaPyG", "GrupoPyG"))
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
lotes <- racafeBD::ConsultaSistema("cafesys", paste(
  "SELECT DISTINCT SucCod, CLotCod AS LotCod, CLotLinNeg AS LinNegCod,",
  "CLotLinPro AS LinProCod, MCCod, MrcCod, DefCod FROM LOTORD WHERE CiaCod = 10"))

## ContabRacafe ----
marcas <- racafeBD::ConsultaSistema("syscafe", "SELECT MCCod, CodPre FROM NMARCOM")
preparaciones <- racafeBD::ConsultaSistema("syscafe", "SELECT CodPre, NomPre FROM NPREPARA")
defectos <- racafeBD::ConsultaSistema("syscafe", "SELECT DefCod, DefNom FROM NDEFECTO")
personas <- racafeBD::ConsultaSistema("syscafe", "SELECT PerCod, PerRazSoc FROM NPERSONA")
cuentas <- racafeBD::ConsultaSistema("syscafe", paste(
  "SELECT c.SucCod, c.CtaCod, c.CtaNom, t.TGrpActDes AS Tipo, g.DesTipGto AS Grupo, s.SgpNom AS Subgrupo",
  "FROM NCUENTAS c LEFT JOIN TipoGast g ON c.CtaGrpCod = g.CodTipGto",
  "LEFT JOIN TipGrpAc t ON g.TGrpActId = t.TGrpActId LEFT JOIN NSubgrup s ON c.CtaSgpCod = s.SgpCod",
  "WHERE c.CiaCod = 10 AND c.CtaIndPyG = 'S'"))
cuentas_arenales <- racafeBD::ConsultaSistema("syscafe", paste("SELECT DISTINCT SucCod, CtaCod, CtaNom FROM NCUENTAS",
                                                            "WHERE CiaCod = 10 AND CtaEst = 'A'"))

## Analítica ----
productos <- racafeBD::CargarDatos("ANPYGCLPRO")
dane <- racafeBD::CargarDatos("ANDIVIPOLA")

## Archivos auxiliares ----
superiores <- .leer_auxiliar(ruta_insumos, "MaestroSuperiores.xlsx")
scores <- .leer_auxiliar(ruta_insumos, "Scores.xlsx")
grupos <- .leer_auxiliar(ruta_insumos, c("CuentasArenales.xlsx", "CuentasArenales2.xlsx"))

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
marcas <- .catalogo(marcas, "NMARCOM", "MCCod", "CodPre")
preparaciones <- .catalogo(preparaciones, "NPREPARA", "CodPre", "NomPre")
defectos <- .catalogo(defectos, "NDEFECTO", "DefCod", "DefNom")
lotes$CodPre <- marcas$CodPre[match(lotes$MCCod, marcas$MCCod)]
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

## Cuentas de trilladoras y del centro de mezclas ----
clave <- c("SucCod", "CtaCod")
campos <- c("CtaNom", "Tipo", "Grupo", "Subgrupo")
cuentas <- .catalogo(cuentas, "NCUENTAS PyG", clave, campos)
for (campo in campos) cuentas[[campo]] <- toupper(racafeCore::LimpiarNombres(cuentas[[campo]]))
cuentas_arenales <- .catalogo(cuentas_arenales, "NCUENTAS activas", clave, "CtaNom")
cuentas_arenales$CtaNom <- toupper(racafeCore::LimpiarNombres(cuentas_arenales$CtaNom))
if (is.null(grupos)) {
  pendientes <- c(pendientes, "CuentasArenales.xlsx")
  cuentas_arenales$CategoriaPyG <- cuentas_arenales$GrupoPyG <- NA_character_
} else {
  grupos <- .catalogo(grupos, "CuentasArenales", "CtaCod", c("CategoriaPyG", "GrupoPyG"))
  indice <- match(cuentas_arenales$CtaCod, grupos$CtaCod)
  cuentas_arenales$CategoriaPyG <- toupper(racafeCore::LimpiarNombres(grupos$CategoriaPyG[indice]))
  cuentas_arenales$GrupoPyG <- toupper(racafeCore::LimpiarNombres(grupos$GrupoPyG[indice]))
  rm(indice)
}

# Limpieza ----
calidades$Producto <- toupper(racafeCore::LimpiarNombres(calidades$Producto))
for (nombre in names(homologacion)) {
  calidades$Producto[calidades$Producto == nombre] <- homologacion[[nombre]]
}

if (length(pendientes)) warning("Maestros incompletos. Faltan: ", paste(pendientes, collapse = ", "))

maestros <- list(
  sucursales = sucursales, calidades = calidades, productos = productos, lotes = lotes,
  marcas = marcas, preparaciones = preparaciones, defectos = defectos, personas = personas,
  dane = dane, cuentas = cuentas, cuentas_arenales = cuentas_arenales, puntos_compra = puntos_compra,
  lineas_arenales = lineas_arenales, traslados_arenales = traslados_arenales, pendientes = pendientes
)

rm(sedes, superiores, scores, grupos, clave, campos, campo, nombre)
