# Catálogos del informe ----
.sedes <- data.frame(
  SucCod = c(15, 20, 26, 30, 32, 35, 50, 55),
  Sucursal = c("BACHUÉ", "MEDELLÍN", "POPAYÁN", "ARMENIA", "ARENALES", "PEREIRA", "BUCARAMANGA", "HUILA")
)
.sedes$TipoSede <- ifelse(.sedes$SucCod == 32, "CENTRO DE MEZCLAS", "TRILLADORA")

.puntos <- data.frame(CtbCecCos = 917:922,
                      PuntoCompra = c("MANZANAREZ", "LA PLATA", "BOLIVAR", "UNION-NARIÑO", "GIGANTE", "HONDA"))
.lineas <- data.frame(LinProCod = c(40010, 40100, 40200, 40150, 40050, 40250),
                      Producto = c("CONSUMO", "PASILLA SOLUBLE", "RIPIO", "CONSUMO MEZCLA", "PASILLA MOLIDO",
                                   "ROBUSTA"))
.traslados <- data.frame(KPnaProfCo = c(3, 8, 4, 9, 5, 6, 10), Producto = .lineas$Producto[c(1, 1, 2, 2, 3, 4, 5)])

# Validación antes de cruzar maestros ----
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

# Fuentes auxiliares locales ----
.leer_auxiliar <- function(ruta, nombres) {
  archivos <- file.path(ruta, nombres)
  disponibles <- archivos[file.exists(archivos)]
  if (!length(disponibles)) return(NULL)
  if (length(disponibles) > 1) stop("Hay dos versiones de cuentas de Arenales en ", ruta)
  if (length(nombres) == 1) return(readxl::read_excel(disponibles))
  readxl::read_excel(disponibles, sheet = "V2", skip = 1, col_names = c("CtaCod", "CategoriaPyG", "GrupoPyG"))
}

# Extracción de maestros ----
CargarMaestros <- function(ruta = "DataPrep/insumos", consultar = racafeBD::ConsultaSistema,
                           cargar = racafeBD::CargarDatos, leer = .leer_auxiliar,
                           limpiar = racafeCore::LimpiarNombres) {
  # El alias cafesys corresponde a Cafesys y syscafe a ContabRacafe.
  sedes <- consultar("cafesys", paste("SELECT DISTINCT SucCod FROM NSUCURSA WHERE CiaCod = 10",
                                      "AND SucCod IN (15, 20, 26, 30, 32, 35, 50, 55)"))
  sedes <- .catalogo(sedes, "NSUCURSA", "SucCod")
  if (!setequal(sedes$SucCod, .sedes$SucCod)) stop("NSUCURSA no coincide con las ocho sedes del informe")

  calidades <- consultar("cafesys", "SELECT TipCaf, CalCod, CalNom AS Producto FROM CALTRN")
  calidades <- .catalogo(calidades, "CALTRN", c("TipCaf", "CalCod"), "Producto")
  calidades$Producto <- toupper(limpiar(calidades$Producto))
  calidades$Producto[calidades$Producto == "MOLIDOS"] <- "PASILLA MOLIDO"
  calidades$Producto[calidades$Producto == "SOLUBLE"] <- "PASILLA SOLUBLE"

  # Preparaciones, defectos y clasificación por línea ----
  productos <- cargar("ANPYGCLPRO")
  productos <- .catalogo(productos, "ANPYGCLPRO", "LinProCod", "ProductoPyG")
  productos$LinProCod <- as.numeric(as.character(productos$LinProCod))
  productos <- .catalogo(productos, "ANPYGCLPRO", "LinProCod", "ProductoPyG")
  lotes <- consultar("cafesys", paste("SELECT DISTINCT SucCod, CLotCod AS LotCod, CLotLinNeg AS LinNegCod,",
                                    "CLotLinPro AS LinProCod, MCCod, MrcCod, DefCod FROM LOTORD WHERE CiaCod = 10"))
  lotes <- .catalogo(lotes, "LOTORD", c("SucCod", "LotCod"), c("LinNegCod", "LinProCod", "MCCod", "MrcCod", "DefCod"))
  marcas <- consultar("syscafe", "SELECT MCCod, CodPre FROM NMARCOM")
  preparaciones <- consultar("syscafe", "SELECT CodPre, NomPre FROM NPREPARA")
  defectos <- consultar("syscafe", "SELECT DefCod, DefNom FROM NDEFECTO")
  marcas <- .catalogo(marcas, "NMARCOM", "MCCod", "CodPre")
  preparaciones <- .catalogo(preparaciones, "NPREPARA", "CodPre", "NomPre")
  defectos <- .catalogo(defectos, "NDEFECTO", "DefCod", "DefNom")
  lotes$CodPre <- marcas$CodPre[match(lotes$MCCod, marcas$MCCod)]
  lotes$NomPre <- preparaciones$NomPre[match(lotes$CodPre, preparaciones$CodPre)]
  lotes$DefNom <- defectos$DefNom[match(lotes$DefCod, defectos$DefCod)]
  lotes$ProductoPyG <- productos$ProductoPyG[match(lotes$LinProCod, productos$LinProCod)]

  # Personas y geografía ----
  personas <- consultar("syscafe", "SELECT PerCod, PerRazSoc FROM NPERSONA")
  personas <- .catalogo(personas, "NPERSONA", "PerCod", "PerRazSoc")
  personas$PerRazSoc <- limpiar(personas$PerRazSoc)
  dane <- .catalogo(cargar("ANDIVIPOLA"), "ANDIVIPOLA", "CodMpio", c("NomDep", "Mun", "lat", "lng"))
  names(dane)[1] <- "CodMun"

  # Cuentas y centros de costo ----
  cuentas <- consultar("syscafe", paste(
    "SELECT c.SucCod, c.CtaCod, c.CtaNom, t.TGrpActDes AS Tipo, g.DesTipGto AS Grupo, s.SgpNom AS Subgrupo",
    "FROM NCUENTAS c LEFT JOIN TipoGast g ON c.CtaGrpCod = g.CodTipGto",
    "LEFT JOIN TipGrpAc t ON g.TGrpActId = t.TGrpActId LEFT JOIN NSubgrup s ON c.CtaSgpCod = s.SgpCod",
    "WHERE c.CiaCod = 10 AND c.CtaIndPyG = 'S'"))
  clave <- c("SucCod", "CtaCod")
  campos <- c("CtaNom", "Tipo", "Grupo", "Subgrupo")
  cuentas <- .catalogo(cuentas, "NCUENTAS PyG", clave, campos)
  for (campo in campos) cuentas[[campo]] <- toupper(limpiar(cuentas[[campo]]))
  activas <- consultar("syscafe", paste("SELECT DISTINCT SucCod, CtaCod, CtaNom FROM NCUENTAS",
                                      "WHERE CiaCod = 10 AND CtaEst = 'A'"))
  activas <- .catalogo(activas, "NCUENTAS activas", clave, "CtaNom")
  activas$CtaNom <- toupper(limpiar(activas$CtaNom))

  # Complementos que se entregan fuera del repositorio ----
  superiores <- leer(ruta, "MaestroSuperiores.xlsx")
  scores <- leer(ruta, "Scores.xlsx")
  grupos <- leer(ruta, c("CuentasArenales.xlsx", "CuentasArenales2.xlsx"))
  pendientes <- character()
  if (is.null(superiores)) {
    pendientes <- c(pendientes, "MaestroSuperiores.xlsx")
    lotes$Superior <- NA_integer_
  } else {
    claves <- c("DefCod", "CodPre")
    superiores <- .catalogo(superiores, "MaestroSuperiores", claves, "Superior")
    lotes <- merge(lotes, superiores, by = claves, all.x = TRUE, sort = FALSE)
  }
  if (is.null(scores)) {
    pendientes <- c(pendientes, "Scores.xlsx")
    personas$Score <- NA_real_
  } else {
    scores <- .catalogo(scores, "Scores", "PerRazSoc", "Score")
    scores$PerRazSoc <- limpiar(scores$PerRazSoc)
    scores <- .catalogo(scores, "Scores", "PerRazSoc", "Score")
    personas$Score <- scores$Score[match(personas$PerRazSoc, scores$PerRazSoc)]
  }
  if (is.null(grupos)) {
    pendientes <- c(pendientes, "CuentasArenales.xlsx")
    activas$CategoriaPyG <- activas$GrupoPyG <- NA_character_
  } else {
    grupos <- .catalogo(grupos, "CuentasArenales", "CtaCod", c("CategoriaPyG", "GrupoPyG"))
    indice <- match(activas$CtaCod, grupos$CtaCod)
    activas$CategoriaPyG <- toupper(limpiar(grupos$CategoriaPyG[indice]))
    activas$GrupoPyG <- toupper(limpiar(grupos$GrupoPyG[indice]))
  }
  if (length(pendientes)) warning("Maestros incompletos. Faltan: ", paste(pendientes, collapse = ", "))

  list(sucursales = .sedes, calidades = calidades, productos = productos, lotes = lotes, marcas = marcas,
       preparaciones = preparaciones, defectos = defectos, personas = personas, dane = dane, cuentas = cuentas,
       cuentas_arenales = activas, puntos_compra = .puntos, lineas_arenales = .lineas, traslados_arenales = .traslados,
       pendientes = pendientes)
}
