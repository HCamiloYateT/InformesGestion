# Informes de gestión de trilladoras

Instale las [dependencias de PlantillaBs4Dash](https://github.com/HCamiloYateT/PlantillaBs4Dash#instalación)
y ejecute `shiny::runApp("APP")` desde la raíz. El arranque requiere acceso a Compartido.

Cada sesión usa `session$user` y `session$groups`. Analítica, Control Interno, Mesa de Negocios,
Talento Humano y Calidad ven el consolidado y las ocho sucursales. Cada grupo Trilladora
agrega su sucursal. Los grupos desconocidos no conceden permisos.

La sección Admin solo aparece para los administradores: el grupo Analítica y los usuarios de
`.usuarios_admin`, en `APP/misc/config/parametros.R`.

Sin usuario se usa hcyate. Sin grupos se usa Analítica, con acceso completo.
El despliegue presupone que Posit Connect exige pertenencia a un grupo y comunica los grupos a Shiny.
La aplicación solo construye vistas autorizadas y aún no consulta datos.

## Estructura

- `DataPrep.R`: preparación de maestros, movimientos de lotes y contabilidad.
- `APP/misc/config`: título, sucursales y grupos con acceso global.
- `APP/misc/compartido`: identidad y permisos de la sesión.
- `APP/misc/modules`: vistas de los informes y de Admin.
- `APP/misc/ui`: encabezado, menú, cuerpo, panel derecho y pie.

## Preparación de datos

Ejecute `source("DataPrep.R", encoding = "UTF-8")` desde la raíz o recorra sus secciones en orden en RStudio.
Requiere racafeBD, racafeCore, dplyr, readxl y las conexiones corporativas a Cafesys, ContabRacafe y Analítica.

Lee desde enero del año anterior hasta el último mes cerrado y deja en memoria:

- `maestros`: catálogos, lotes con movimiento, personas y cuentas del ERP.
- `movimientos`: producción y despachos por lote y mes.
- `contabilidad`: valores mensuales por cuenta, con el grupo y subgrupo de NCUENTAS.
- `admin`: combinaciones de preparaciones superiores y cuentas de Arenales sin clasificar.

Defina `ruta_insumos` al inicio del script. La carpeta predeterminada es `DataPrep/insumos`, con
MaestroSuperiores.xlsx y Scores.xlsx. Si falta alguno, consulte `maestros$pendientes`.
Los campos sin clasificación y los proveedores sin score quedan en NA.
