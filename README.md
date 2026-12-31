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
La aplicación solo construye vistas autorizadas y lee `APP/data/data.RData`, que genera `DataPrep.R`; Git lo excluye.
Muestran datos el Consolidado, Arenales y las trilladoras. El mes se elige en el encabezado; en el
Consolidado se cambia entre acumulado o mensual y entre sucursal o total.

Las trilladoras (`trilladora.R`) conservan la disposición de la versión anterior. Cada caja trae el mes y el acumulado,
los dos con el año anterior y su variación. Proveedores, procedencia, superiores, oportunidad, la utilidad de los puntos
de compra y el último cierre van en tablas. Las que acompañan a las cajas operativas llevan la variación
junto al valor del año; al elegir un valor del año anterior, el detalle abre en ese año.
Los valores salen de las tablas del Consolidado (`.tablas_consolidado`), así que siempre coinciden con su columna. El
server de cada vista se crea la primera vez que se abre y sus detalles solo leen su sucursal. La sección de puntos de
compra solo aparece en las trilladoras que los tienen. Las existencias, el café sin negociar y las ofertas son del último
cierre (`.cierres`), con la fecha de su información, y no cambian con el mes.

Arenales (`arenales.R`) usa las mismas cajas y detalles, pero se compara con el mes anterior (`contra_mes`). Trae el PyG
hasta la utilidad neta, el valor por kilo facturado de cada concepto debajo de su caja, con su presupuesto, la rotación
de inventarios y la posición de coproductos del último corte.

## Detalles

Los valores de proveedores, procedencia, preparaciones superiores, costos fijos, puntos de compra y utilidad neta abren
el detalle de su columna, en el periodo de la vista; en las trilladoras el periodo se cambia dentro del detalle. En las trilladoras tienen detalle todas las cajas, salvo la utilidad
operacional y la de antes del corte. Todos usan `.detalle_ui()` (`detalles.R`): cajas con nota, filtros a la izquierda,
descarga a la derecha y contenido. Las tablas con desplegables empiezan contraídas y tienen un botón para expandir o
contraer todo. Los archivos quedan en pesos.

- **Kilos por origen:** siempre son los de `RESDIA`, que no guarda proveedor ni municipio. `DataPrep.R` los reparte por
  sucursal, mes y calidad según los tiquetes activos de `REGTRN`; lo que no tenga tiquete queda como `SIN TIQUETE`.
- **Pareto:** el umbral está en `.pareto()` de `DataPrep.R` y en `.umbral_pareto`, porque los filtros lo recalculan.
- **Procedencia:** `Pergamino` separa el pergamino seco (tipo 1, calidad 1, y el seco de Cundinamarca) de los especiales. Las coordenadas de los
  municipios son las de `ANDIVIPOLA`; las de las trilladoras, `.ubicacion_trilladoras` en `parametros.R`. Los rótulos que
  taparían a otro aparecen al acercar el mapa.
- **Preparaciones superiores:** se abre por nombre comercial, marca, preparación con su defecto y lote.
  Lo que no está marcado en `MaestroSuperiores.xlsx` no cuenta como superior.
- **Costos fijos:** en una trilladora, cada rubro abre en sus subgrupos y hay un mes a mes contra el presupuesto. La proyección repite el mes de análisis en los que faltan del año. Pasa a rojo por encima del 101%.
- **Puntos de compra:** el mismo detalle de costos fijos (`.costos_server()`), sin presupuesto y con la comparación entre puntos.
- **Demás indicadores de una trilladora:** un solo módulo (`indicadores.R`) con composición y mes a mes, mensual o acumulado. Lo que cambia
  en cada uno se define en `.indicadores_trilladora()`.
- **Utilidad de un punto de compra:** `puntos_compra.R`. El punto no factura: su pergamino se lleva a sacos de
  excelso (`kilos_saco_excelso`, 96.89 kg por saco) y se valora con el costo estándar del excelso de la trilladora.
- **Utilidad neta:** todo sale de `.resultado_pyg()`, que toma los valores de `utilidad` y resta los costos una vez.
- Los porcentajes solo aplican sobre una base positiva (`.dividir()`); si no, se muestra "No aplica".

La ayuda de cada sección está en `.fuentes` (`consolidado.R`): dice qué significa el dato y de dónde sale, sin nombres de
tablas. Las secciones que no están ahí no llevan ayuda.

El dinero va en miles de $COP; solo el costo de movilización por saco va en pesos. Las metas de superiores, KW y
movilización salen de los datos; las de rechazos y oportunidad
logística son `.meta_rechazos` y `.meta_oportunidad` (`consolidado.R`). Reclamos no tiene meta.
Una meta igual para todas las trilladoras va en la nota de la tabla; si cambia entre ellas, en una fila.
En cada trilladora, una meta igual en los cuatro periodos va en el encabezado de su tabla; si cambia o falta en alguno,
en una fila (`.metas_trilladora`). Las constantes solo aplican al año vigente: el anterior queda sin calificar.

## Descarga en Excel

El botón del encabezado descarga la vista abierta en su plantilla de `APP/data`: `PlantillaAcumulado.xlsx` para el
consolidado, `PlantillaArenales.xlsx` y `PlantillaTrilladoras.xlsx`. Cada valor se ubica por el título de la sección y
el rótulo de la fila, sin importar la posición: se pueden mover, agregar o quitar filas y columnas y cambiar el
formato. Las fórmulas de la plantilla se respetan.

- Si cambia el texto de un título o de un rótulo, cámbielo también en `.destinos` (`APP/misc/modules/descarga.R`).
- Si un concepto con valor no tiene fila en la plantilla, la app lo avisa al descargar.
- En las plantillas mensuales, los doce meses van seguidos justo antes de la columna `ACUM.` de cada año.
- Los valores van en pesos, como en la app anterior.

## Estructura

- `DataPrep.R`: preparación de datos, por partes.
- `APP/misc/config`: título, sucursales y grupos con acceso global.
- `APP/misc/compartido`: identidad y permisos de la sesión.
- `APP/misc/modules`: vistas de los informes y de Admin.
- `APP/misc/ui`: encabezado, menú, cuerpo, panel derecho y pie.

## Preparación de datos

`DataPrep.R` se construye por partes. Lee desde enero del año anterior al último mes cerrado y hoy cubre la
operación, los resultados de las trilladoras y de Arenales, talento humano y existencias:

- `compras`, `ppto_compras` y `entradas`: kilos de pergamino, por tipo (`Pergamino`) y calidad salvo el presupuesto.
- `entradas_origen` y `paretos`: kilos por proveedor y municipio, y concentración del mes y del acumulado.
- `score_proveedores`: score de cumplimiento ponderado del mes y del acumulado, por sucursal y total.
- `score_mensual`: score de cada proveedor por sucursal y mes; `Estimado` marca los que no tienen score propio.
- `produccion`, `despachos`, `rechazos` y `reclamos`: por producto.
- `superiores` y `despachos_superiores`: combinaciones para marcar y sacos despachados por lote.
- `oportunidad_logistica`, `metas_despachos`, `meta_superiores` (vigente) y `metas_superiores` (por año): digitadas en otras apps, solo se leen.
- `ingresos`, `costos_fijos` (con presupuesto) y `costos_variables`: de las trilladoras, en pesos.
- `movimientos_costos`: líneas de comprobante de costos fijos y variables del año, para la hoja Costos de la descarga.
  `EnInforme` dice en qué costo del informe suma cada una. La energía del informe se digita: no sale de aquí.
- `entradas_puntos`, `costos_puntos`, `ingresos_puntos` y `kilos_saco_excelso`: de los puntos de compra.
- `cortes`, `otros_ingresos`, `otros_costos` y `utilidad`: hasta la utilidad neta de las trilladoras.
- `pyg_arenales`, `utilidad_arenales`, `facturacion_arenales`, `rechazos_arenales`, `inventario_arenales` y `trm`:
  de Arenales. Cada grupo de cuentas del ERP pasa a un rubro del PyG en `rubros_arenales`.
- `posicion_coproductos`: inventario, ventas por entregar y contratos pendientes de coproductos, en el último corte.
- `talento_humano`: personal, horas extras y accidentes, por sucursal y mes.
- `metas_sacos`: última meta de energía y movilización por saco, de otra app.
- `existencias` y `ofertas`: pergamino, café sin negociar y ofertas pendientes del último día procesado.
- `contabilidad` y `cuentas_sin_clasificar`: base contable y cuentas de Arenales por corregir en el ERP.
- `entradas_arenales` y `despachos_arenales`: sacos de 62,5 kg.

Al final guarda en `APP/data/data.RData` todo lo anterior menos `contabilidad`.

Los totales y las comparaciones se calculan en la app, salvo los paretos y el score, que no se pueden sumar.
Necesita MaestroSuperiores.xlsx y Scores.xlsx en la raíz.
Requiere racafeCore, racafeBD, tidyverse, lubridate, readxl, tictoc y las conexiones a Cafesys, ContabRacafe y Analítica.

Para agregar un punto de compra, incluya una fila con su centro de costos en `puntos_compra`.

Por validar al final: la app anterior fijaba a mano los cortes de Medellín de enero (71.075,85) y febrero de 2025
(110.711,93). Hoy se usan los calculados.
