# Inventario de informes y fuentes para la extracción

## Alcance de la evidencia

La [interfaz anterior disponible](https://github.com/HCamiloYateT/InformeGestionTrilladoras/blob/ca4a5faaf362b1b2a97eb4560b23da9593b08df7/misc/ui/body.R)
implementa Consolidado y deja títulos en las otras ocho vistas. No se pudo cotejar con el ZIP original.
El [servidor](https://github.com/HCamiloYateT/InformeGestionTrilladoras/blob/ca4a5faaf362b1b2a97eb4560b23da9593b08df7/server.R#L55-L91)
excluye Arenales del consolidado y filtra por sucursal para las siete trilladoras.

La columna de fuentes distingue los objetos leídos por el
[módulo Consolidado](https://github.com/HCamiloYateT/InformeGestionTrilladoras/blob/ca4a5faaf362b1b2a97eb4560b23da9593b08df7/misc/modules/Consolidado.R)
de las tablas candidatas de [Ingreso Información PyG](https://github.com/HCamiloYateT/ShinyApps/blob/3ce8cad6b9770f3ba0938167c7b628eb578edfd6/Ingreso%20Informacion%20PyG/server.R).
La captura confirma que se registran esos campos. Falta el proceso que genera `data/data.RData` para demostrar el vínculo con el informe.

## 1. Consolidado

El usuario elige mes, período mensual o acumulado desde enero y vista por sucursal o total.
Por defecto ve el acumulado por sucursal. Las cifras financieras se presentan en miles de COP salvo indicación distinta.

| Sección | Qué se muestra | Insumos que hay que localizar o validar |
|---|---|---|
| 1. Compras | Kilos realizados, presupuesto y realizado / presupuesto | Compras efectivas por fecha y sede. Candidato para presupuesto mensual `ANPYGPTCOM.ValPtoCompras` |
| 2. Entradas | Kilos, número y Pareto de proveedores y municipios, cumplimiento ponderado de proveedores | Entradas con proveedor, municipio de origen, kilos y score. Ver detalle abajo |
| 3. Producción | Sacos de 70 kg por producto y diferenciados / total excelsos | Producción por sede y producto, conversión a sacos y clasificación. Revisar `ANPYGCLPRO` y trillas de terceros |
| 4. Despachos | Sacos por producto, diferenciados / total excelsos y preparaciones superiores contra meta | Despachos y `DespachoSuperiores` con numerador y denominador. La meta se lee de `ANMETASUPREMOS` |
| 5. Rechazos | Sacos por producto y rechazados / despachados. Verde hasta 0,5 %, amarillo hasta 2 %, rojo por encima | Candidato `ANPYGCALTR.NumRechazos`. Confirmar unidad y período de despacho |
| 6. Reclamaciones | Sacos por producto y reclamados / despachados | Candidato `ANPYGCALTR.NumReclamos`. Confirmar si se atribuyen al mes del despacho o del reclamo |
| 7. Ingresos | Valor por producto según estándar por saco despachado | Despachos, tarifa estándar y vigencia. Validar `ANPYGCOSES` y tratamiento de terceros |
| 8. Costos fijos | Mano de obra directa, mantenimiento, funcionamiento, vigilancia, predial y alumbrado, servicios, seguros, viajes y legales. Ejecución / presupuesto | Costos reales por rubro y sede. `PresupuestoMes` en la base preparada. Candidatos `ANPYGPTCOS` y `ANPYGCVIAJ` |
| 9. Costos variables | Consumo y costo de energía, consumo por saco, movilizadores, costo de movilización y COP por saco | `ANPYGENERG`, `ANPYGMOVIL`, producción y metas `metas_kw_mov`. Confirmar unidad de energía, rotulada KW |
| 10. Utilidad operacional | Importe por sede y total | Valor preparado de UTILIDAD / OPERACIONAL. Falta conciliar componentes y signos |
| 11. Otros ingresos | Importe agregado | INGRESOS / OTROS INGRESOS. Identificar conceptos incluidos |
| 12. Otros costos | Importe agregado | COSTOS / OTROS COSTOS. Revisar `ANPYGOTCOS` |
| 13. Costos punto de compra | Costo por sede, con cero para sedes sin punto | COSTOS PC / TOTAL. Distinguir ausencia de punto de falta de información. `ANPYGKLPC` registra kilos, no el costo |
| 14. Utilidad antes del corte | Importe previo al resultado del corte | UTILIDAD / ANTES DEL CORTE. Verificar cómo incorpora las secciones 10 a 13 |
| 15. Resultado del corte | Importe del corte | CORTES / CORTES. Localizar fecha de reconocimiento, sede, valor y signo |
| 16. Utilidad neta | Resultado final por sede y total | UTILIDAD / UTILIDAD NETA. Conciliar con las secciones 14 y 15 antes de derivarlo |
| 17. Talento humano | Planta promedio, horas extra, empleados con extras, costo de extras, accidentes y días de ausencia | Candidatos `ANPYGPERSO`, `ANPYGHOREX` y `ANPYGACCID`. El acumulado suma los conteos mensuales de empleados con extras |

### Detalles de entradas

- [Proveedores](https://github.com/HCamiloYateT/InformeGestionTrilladoras/blob/ca4a5faaf362b1b2a97eb4560b23da9593b08df7/misc/modules/DetalleProveedores.R).
  Al elegir una sede se abre el Pareto, la participación y la tabla de kilos y score.
  Se necesitan mes y acumulado actuales, sus equivalentes del año anterior y el año anterior completo.
- [Municipios](https://github.com/HCamiloYateT/InformeGestionTrilladoras/blob/ca4a5faaf362b1b2a97eb4560b23da9593b08df7/misc/modules/DetalleMunicipio.R).
  El detalle compara kilos por municipio y mapas. Conservar el identificador geográfico y la ubicación de las plantas.
- La app recibe `Indicadores_ent_vig`, `Indicadores_ent_acum`, `Indicadores_ent_vig_ant`, `Indicadores_ent_acum_ant`,
  `detalle_prov` y `detalle_mun`. El total de proveedores o municipios puede incluir entidades compartidas entre sedes.
  Validar deduplicación, umbral del Pareto y ponderación del score con el proceso original.

## 2. Trilladoras individuales

Bachué, Medellín, Popayán, Armenia, Pereira, Bucaramanga y Huila comparten el filtro de sucursal.
El desglose de Consolidado permite preparar los siguientes datos para cada una. Queda pendiente confirmar el contenido de sus pantallas propias.

| Secciones de referencia | Detalle mínimo que conviene conservar por sede |
|---|---|
| 1 y 2 | Compras y entradas separadas. Mantener proveedor y municipio en las entradas |
| 3 a 7 | Producto, volumen producido y despachado, incidencias de calidad y tarifa aplicable |
| 8 y 9 | Rubro, ejecución, presupuesto mensual, energía, movilización y producción para los cocientes |
| 10 a 16 | Concepto financiero, sede, período, importe, signo y referencia del corte cuando aplique |
| 17 | Conteos y valores mensuales con reglas separadas para promedios y sumas |

Separar excelsos convencionales y diferenciados de consumos, pasillas y trillas para terceros.
El denominador de participación de diferenciados solo incluye excelsos convencionales y diferenciados.

## 3. Arenales, centro de mezclas

La captura de PyG permite identificar estos bloques. Sus títulos y presentación en el informe original siguen pendientes.

| Bloque | Evidencia en captura | Pendiente |
|---|---|---|
| Calidad | `ANPYGCALAR` por fecha, sede e ítem con `NumRechazos` y `NumReclamos` | Unidad y base para calcular tasas |
| Energía | `ANPYGENERG.KWEnergia` y `ValEnergia` incluyen Arenales | Volumen de referencia para consumo unitario |
| Movilización | `ANPYGMOVIL.NumMovilizadores` incluye Arenales. El formulario de costo solo ofrece las siete trilladoras | Fuente del costo del centro, si aplica |
| Financieros | `ANPYGAJFIN.Ajuste` exclusivo de Arenales | Signo, periodicidad y resultado al que se aplica |
| Mezclas | El proceso operativo del centro no aparece en las vistas consultadas | Confirmar si se muestran recepciones, componentes, mezclas terminadas, despachos o saldos y con qué unidad |

Los formularios revisados de planta, extras y accidentes solo enumeran las siete trilladoras.
No imputar ceros a Arenales por esa ausencia.

## Orden propuesto de extracción y validación

1. Recuperar el generador de `data.RData` y un cierre de referencia por tipo de informe.
   Mapear `Fecha`, `Anho`, `Mes`, `Sucursal`, `Seccion`, `Subseccion`, `Item`, `Detalle`, `Valor` y `PresupuestoMes`
   de `datos_trl` a sus fuentes. Validar la clave y el nivel de detalle antes de unir tablas.
2. Reconstruir un mes de una sede, incluyendo entradas, producción y despachos. Conciliar por producto y unidad.
   Repetir para enero al mes de corte y conservar el año anterior completo para los comparativos.
3. Conciliar las siete sedes contra Consolidado. Excluir Arenales y filas de sucursal TOTAL de las sumas.
   Recalcular tasas con sumas de componentes. Validar divisiones por cero, promedios de planta y movilizadores,
   totales únicos y conversión de COP a miles de COP.
4. Validar Arenales por separado con un cierre del centro. Confirmar el tratamiento de los traslados entre sedes
   antes de combinar movimientos de origen y destino.
