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

- `DataPrep.R`: preparación de datos, por partes.
- `APP/misc/config`: título, sucursales y grupos con acceso global.
- `APP/misc/compartido`: identidad y permisos de la sesión.
- `APP/misc/modules`: vistas de los informes y de Admin.
- `APP/misc/ui`: encabezado, menú, cuerpo, panel derecho y pie.

## Preparación de datos

`DataPrep.R` se construye por partes. Hoy define el periodo (desde enero del año anterior al último mes cerrado),
las sucursales, los puntos de compra, las calidades, los lotes con movimiento y las personas.
Requiere racafeCore, racafeBD, tidyverse, lubridate, tictoc y las conexiones a Cafesys, ContabRacafe y Analítica.

Para agregar un punto de compra, incluya una fila con su centro de costos en `puntos_compra`.
