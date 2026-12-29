# Informes de gestión de trilladoras

Instale las [dependencias de PlantillaBs4Dash](https://github.com/HCamiloYateT/PlantillaBs4Dash#instalación)
y ejecute `shiny::runApp("APP")` desde la raíz. El arranque requiere acceso a Compartido.

Cada sesión usa `session$user` y `session$groups`. Analítica, Control Interno, Mesa de Negocios,
Talento Humano y Calidad ven el consolidado y las ocho sucursales. Cada grupo Trilladora
agrega su sucursal. Los grupos desconocidos no conceden permisos.

Sin usuario se usa hcyate. Sin grupos se usa Analítica, con acceso completo.
El despliegue presupone que Posit Connect exige pertenencia a un grupo y comunica los grupos a Shiny.
La aplicación solo construye vistas autorizadas y aún no consulta datos.

Ejecute `Rscript tests/accesos.R` desde la raíz para comprobar las asignaciones.
