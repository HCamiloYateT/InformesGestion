# Pruebas sin conexiones ni datos de producción ----
source("DataPrep/maestros.R", encoding = "UTF-8")

.consultar <- function(bd, query) {
  tabla <- sub(".*FROM ([^ ]+).*", "\\1", query)
  sistema <- tabla %in% c("NSUCURSA", "CALTRN", "LOTORD")
  stopifnot(bd == if (sistema) "cafesys" else "syscafe")
  switch(tabla,
    NSUCURSA = data.frame(SucCod = c(55, 50, 35, 32, 30, 26, 20, 15)),
    CALTRN = data.frame(TipCaf = 1:2, CalCod = 5, Producto = c("Molidos", "Soluble")),
    LOTORD = data.frame(SucCod = c(15, 32), LotCod = 4, LinNegCod = 2, LinProCod = c(40010, 999),
                        MCCod = 10, MrcCod = 1, DefCod = c(4, 5)),
    NMARCOM = data.frame(MCCod = 10, CodPre = 6),
    NPREPARA = data.frame(CodPre = 6, NomPre = "Prueba"),
    NDEFECTO = data.frame(DefCod = 4, DefNom = "Prueba"),
    NPERSONA = data.frame(PerCod = 1:2, PerRazSoc = c(" Prueba ", "Sin score")),
    NCUENTAS = data.frame(SucCod = 32, CtaCod = "41351410025", CtaNom = "Cuenta", Tipo = "Tipo",
                          Grupo = "Grupo", Subgrupo = "Subgrupo"),
    stop("Consulta inesperada"))
}

.cargar <- function(tabla) {
  switch(tabla,
    ANPYGCLPRO = data.frame(LinProCod = "40010", ProductoPyG = "CONSUMO"),
    ANDIVIPOLA = data.frame(CodMpio = "05001", NomDep = "Antioquia", Mun = "Medellín", lat = 6, lng = -75),
    stop("Tabla inesperada"))
}

.leer <- function(ruta, nombres) {
  switch(nombres[1],
    MaestroSuperiores.xlsx = data.frame(DefCod = 4, CodPre = 6, Superior = 1),
    Scores.xlsx = data.frame(PerRazSoc = "Prueba", Score = 90),
    CuentasArenales.xlsx = data.frame(CtaCod = 41351410025, CategoriaPyG = "Ingresos", GrupoPyG = "Ingresos"))
}

m <- CargarMaestros(consultar = .consultar, cargar = .cargar, leer = .leer, limpiar = trimws)
stopifnot(!length(m$pendientes), nrow(m$sucursales) == 8, sum(m$sucursales$TipoSede == "TRILLADORA") == 7,
          m$sucursales$Sucursal[m$sucursales$SucCod == 32] == "ARENALES", nrow(m$puntos_compra) == 6,
          identical(m$calidades$Producto, c("PASILLA MOLIDO", "PASILLA SOLUBLE")),
          nrow(m$lotes) == 2, m$lotes$Superior[m$lotes$SucCod == 15] == 1,
          is.na(m$lotes$Superior[m$lotes$SucCod == 32]), is.na(m$lotes$ProductoPyG[m$lotes$SucCod == 32]),
          m$dane$CodMun == "05001", identical(m$personas$Score, c(90, NA_real_)),
          m$cuentas_arenales$CategoriaPyG == "INGRESOS")

parcial <- suppressWarnings(CargarMaestros(tempdir(), .consultar, .cargar, function(...) NULL, trimws))
stopifnot(length(parcial$pendientes) == 3, all(is.na(parcial$lotes$Superior)), all(is.na(parcial$personas$Score)))

.debe_fallar <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
stopifnot(.debe_fallar(.catalogo(data.frame(id = c(1, 1)), "Duplicado", "id")),
          .debe_fallar(.catalogo(data.frame(id = " "), "Vacío", "id")),
          .debe_fallar(.catalogo(data.frame(id = 1), "Esquema", "id", "otro")),
          .debe_fallar(CargarMaestros(consultar = function(...) data.frame(SucCod = 15))))
