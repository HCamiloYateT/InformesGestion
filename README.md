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
Hoy muestra datos el Consolidado. El mes se elige en el encabezado; en la vista se cambia entre
acumulado o mensual y sucursal o total.

## Detalle de entradas

Los valores de "Indicadores de proveedores" y de "Indicadores de procedencia" abren el detalle de su sucursal
(`APP/misc/modules/entradas.R`). El detalle sale de `entradas_origen` y `score_mensual`.

- Los kilos salen de los tiquetes activos de `REGTRN` (neto sin impurezas más el ajuste) para que coincidan con el
  resumen diario de `RESDIA`. `DataPrep.R` muestra la diferencia de cada sucursal; la ayuda del detalle también la avisa.
- El umbral del Pareto está en `.pareto()` de `DataPrep.R` y en `.umbral_pareto`, porque el filtro de calidad lo recalcula.
  El total reagrupa las trilladoras: no suma sus conteos.
- `Pergamino` separa el pergamino seco (tipo 1, calidad 1) de los demás. El mapa base es de Esri.
- La ayuda de cada sección del Consolidado cita su fuente en `.fuentes`; si cambia en `DataPrep.R`, se cambia igual ahí.
- Los proveedores se cuentan por nombre y los municipios por código. Las entradas sin código cuentan como un origen.
- Las coordenadas son las de la cabecera municipal en `ANDIVIPOLA`. Los municipios sin coordenadas válidas no se
  dibujan, pero siguen en la tabla, y su volumen se informa debajo del mapa.
- La intensidad del calor es proporcional a los kilos y usa como máximo el mayor municipio del universo.

## Detalle de costos fijos y de utilidad neta

- `costos_fijos.R`: ejecución del presupuesto, año anterior, composición y cumplimiento por subgrupo. Abre siempre en el
  acumulado. La proyección repite el mes de análisis en los que faltan del año. Pasa a rojo desde el 101%.
- `utilidad_neta.R`: cascada, estado de resultados y comparación entre trilladoras. Todo sale de `.resultado_pyg()`, que
  toma los valores de `utilidad` y resta los costos una sola vez.
- Los porcentajes solo aplican sobre una base positiva (`.dividir()`); si no, se muestra "No aplica".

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

- `compras`, `ppto_compras` y `entradas`: kilos de pergamino, por calidad salvo el presupuesto.
- `entradas_origen` y `paretos`: kilos por proveedor y municipio, y concentración del mes y del acumulado.
- `score_proveedores`: score de cumplimiento ponderado del mes y del acumulado, por sucursal y total.
- `score_mensual`: score de cada proveedor por sucursal y mes; `Estimado` marca los que no tienen score propio.
- `produccion`, `despachos`, `rechazos` y `reclamos`: por producto.
- `superiores` y `despachos_superiores`: combinaciones para marcar y participación en los despachos.
- `oportunidad_logistica`, `metas_despachos` y `meta_superiores`: digitadas en otras apps, solo se leen.
- `ingresos`, `costos_fijos` (con presupuesto) y `costos_variables`: de las trilladoras, en pesos.
- `entradas_puntos`, `costos_puntos` e `ingresos_puntos`: de los puntos de compra.
- `cortes`, `otros_ingresos`, `otros_costos` y `utilidad`: hasta la utilidad neta de las trilladoras.
- `pyg_arenales`, `utilidad_arenales`, `facturacion_arenales`, `rechazos_arenales`, `inventario_arenales` y `trm`:
  de Arenales. Cada grupo de cuentas del ERP pasa a un rubro del PyG en `rubros_arenales`.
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
