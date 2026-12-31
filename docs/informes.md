# Informes de gestión de trilladoras y centro de mezclas

Este inventario corresponde al ZIP original InformesGestionTrilladoras y al texto enviado después,
que coincide con DataPrep.R al normalizar los finales de línea. Sustituye las fuentes tentativas de la revisión preliminar.
Las líneas citadas corresponden a esos archivos. Se revisaron las tres vistas en APP/misc/tabs, APP/server.R,
los módulos y funciones de apoyo y la base APP/data/data.RData. No se ejecutaron conexiones ni publicaciones.

## Alcance y fechas

- Compañía 10. NSUCURSA aporta los códigos 15 Bachué, 20 Medellín, 26 Popayán, 30 Armenia, 35 Pereira,
  50 Bucaramanga y 55 Huila. El código 32 identifica Arenales. Consolidado es una vista de las siete trilladoras.
- DataPrep.R 89–145 y 1574–1663. La serie de gestión comienza en enero de 2024 y termina el mes anterior a la ejecución.
  Se unen data_trilladoras y data_arenales en data. Conservar Fecha, Sucursal, Seccion, Subseccion, Item,
  Detalle, Valor y las columnas presupuestales. Hay filas de detalle, subtotales y totales en la misma tabla.
- APP/server.R 44–86 calcula mes, acumulado desde enero, mes previo y su acumulado, mes comparable del año anterior
  y su acumulado. Las posiciones recientes se consultan por separado. Mostrar siempre su propia fecha.
- Las referencias AN… son nombres usados por CargarDatos. Para reemplazarlas con SQL se necesita verificar
  la definición física y la vigencia de cada una. Los importes se presentan habitualmente en miles de COP.

## 1. Consolidado

APP/server.R 102–741 y consolidado.R. Permite alternar mes y acumulado, columnas por sucursal o total,
expandir secciones, consultar el detalle de costos fijos y abrir la cascada de utilidad neta.

| Sección visible | Fuente y cálculo | DataPrep.R |
|---|---|---|
| 1. Compras | RESDIA, movimiento COMPRAS, suma de TotAjt en kilos. Presupuesto ANPPTOCOMPRAS. Cumplimiento = realizado / presupuesto | 528–550 |
| 2. Entradas | RESDIA, movimiento ENTRADAS, suma de TotKls + AjtKls. Cantidades, Pareto y score proceden de REGTRN, con reglas propias descritas abajo | 551–649 |
| 3. Producción | EXCMVI, movimiento 2. Sacos por producto, ANTRASLADOS y terceros de ANTRILLTEREXC y ANTRILLTERCOP. Convertir consumos y pasillas de 62,5 a 70 kg | 650–698 |
| 4. Despachos | EXCMVI, movimiento 3, y terceros. Preparaciones superiores = sacos marcados superiores / sacos elegibles, excluyendo consumos y pasillas. Conservar ambos componentes de DespachoSuperiores. Meta ANMETASUPREMOS en la app | 699–807 |
| 5. Rechazos | ANRECHAZOSTRL por producto y proporción sobre despachos | 808–832 |
| 6. Reclamaciones | ANRECLAMOSTRL por producto y proporción sobre despachos | 833–855 |
| 7. Ingresos | Sacos despachados × ANCOSTOEST por año, producto y sede. Valorar las dos clases de terceros antes de agruparlas | 904–949 |
| 8. Costos fijos | CTBCPBM1 y clasificación de NCUENTAS. Mano de obra, mantenimiento, funcionamiento, vigilancia, predial, servicios, seguros, viajes y legales. ANPYGPTCOS × 1.000 y presupuesto anual / 12, con excepciones | 856–903 y 950–1023 |
| 9. Costos variables | ANKWENERGIA, ANVALENERGIA, ANMOVILIZADORES y movilización contable. Consumo y costo de movilización por saco producido. El ajuste de ANPYGMOVIL se lee pero su unión está comentada | 1024–1117 |
| 10. Utilidad operacional | Ingreso estándar − costos fijos − energía eléctrica − movilización | 1118–1139 |
| 11. Otros ingresos | ANOTROSINGRESOS por mes y sede | 1140–1156 |
| 12. Otros costos | Rechazos × estándar, merma de CORTRLL × meta de cisco de ANMETASCOSTOS y ANOTROSCOSTOS | 1157–1199 |
| 13. Costos punto de compra | Contabilidad de centros 917 a 922 con exclusiones. Separar costos del punto y gastos de planta | 1200–1314 |
| 14. Utilidad antes del corte | Operacional + otros ingresos − otros costos − costos de puntos de compra | 1315–1340 |
| 15. Resultado del corte | CORTRLL excluye estado 3, provisionales y ajustes. Por corte, sacos = kilos / CorPrmUso. El valor suma CVlrObt y multiplica por esos sacos, con redondeos y excepciones | 1341–1409 |
| 16. Utilidad neta | Antes del corte + resultado del corte. data_ut_neta conserva el desglose para la cascada | 1410–1463 |
| 17. Talento humano | Planta, horas extras, empleados con extras, valor de extras, accidentes y días de ausencia. ANPERSONAL, ANNUMHOREXTRA, ANEMPHOREXTRA, ANVALHOREXTRA, ANNUMACCIDENTES y ANDIASACCIDENTES | 1464–1519 |

### Entradas y clasificación de productos

El volumen de entradas y los indicadores tienen bases distintas. En REGTRN se resta la tara de empaque
y la tara bruta del peso bruto. Se usa AsoCed salvo cuando vale cero, caso en que se usa PrvNit.
NPERSONA aporta razón social, ANDIVIPOLA aporta geografía y Scores.xlsx aporta el cumplimiento.
Guardar el identificador del proveedor además del nombre. El informe agrupa por razón social.

El Data Prep calcula participación por sede y mes, ordena los kilos de mayor a menor y cuenta las filas
con participación acumulada estrictamente inferior a 81 %. El score se pondera por kilos.
APP/misc/functions.R 125–218 vuelve a calcular indicadores desde aux_prov y aux_mun.
En CalcularProveedores2 la ordenación y el acumulado son globales antes de reagrupar por sede.
Conciliar esa diferencia con el Pareto local. Los conteos distintos y porcentajes requieren recálculo por período.

Para los productos conservar lote y línea antes de agrupar. Se usan CALTRN, LOTORD, NMARCOM, NPREPARA,
NDEFECTO, ANPYGCLPRO y MaestroSuperiores.xlsx. Las familias incluyen excelsos, supremos/Dunkin/Millstone,
producto de Colombia, Practices, 4C y Crecer, certificados, regionales, perfil de taza, finca, a la medida,
consumos y pasillas y trillas de terceros. El ZIP muestra preparaciones superiores en Despachos.
La participación de diferenciados de la otra versión de GitHub no aparece como panel separado en el ZIP.

## 2. Informe de cada trilladora

APP/misc/tabs/trilladoras.R y APP/server.R 995–1735. Las siete vistas comparten cuatro paneles.

| Panel y detalle | Qué consulta el usuario | Datos adicionales a la matriz anterior |
|---|---|---|
| Información operativa · Compras | Histórico en kg, presupuesto y comparación mensual y acumulada con el año anterior | Conservar el mes y el año comparable |
| Información operativa · Entradas | Histórico en kg e indicadores con ventanas de proveedores y municipios | aux_prov y aux_mun con kilos, score, departamento, municipio y coordenadas |
| Información operativa · Producción y despachos | Sacos de 70 kg, superiores y oportunidad logística | ANOPLOGMENSUAL y ANOPLOGACUM en pantalla. Confirmar equivalencia con ANPYGOPLOG y ANPYGOLAC en Excel |
| Información operativa · Calidad | Sacos rechazados y reclamados y sus indicadores sobre despachos | Conservar producto, mes y despacho de referencia |
| Información financiera · Ingresos y costos | Ingreso estándar, fijos, variables y series de consumo y movilización por saco | ANMETASKW y ANPYGMETAS en pantalla. El archivo preparado también usa ANMETASCOSTOS |
| Información financiera · Resultados | Operacional, otros ingresos y costos, costo del punto, antes del corte, cortes de trilla y neta | Preservar ResumenCortes y ProduccionCortes para el detalle |
| Punto de compra | Mes y acumulado por punto. Sacos, ingresos, costos, utilidad y utilidad por saco | REGALM, REGTRN, RESDIA y centros de costo. Ingreso asignado según participación y estándar. Utilidad = ingresos − costos |
| Otros indicadores · Talento humano | Seis indicadores de la sección 17 | Conservar los datos por mes para evitar interpretar empleados acumulados como personas únicas |
| Otros indicadores · Existencias | Pergamino seco, especial y total en sacos de 70 kg | DSPMAT, DspFac distinto de 4, suma de DspEntKls / 70 |
| Otros indicadores · Café sin negociar | Kilos con anticipo, sin anticipo, total y saldo en COP | DSPMAT, DspFac igual a 4, campos DspCsnAK, DspCsnKls y DspCsnAV |
| Otros indicadores · Ofertas pendientes | Kilos totales, kilos de más de 30 días y anticipos en COP | OFEPEN, saldos OPenOSldK + OPenOSldA, antigüedad desde OPenAFch y saldo OPenAAntV |

Los tres últimos indicadores toman la última fecha disponible de cada consulta (DataPrep.R 1520–1573).
Conservar números sin formato hasta la presentación. La tabla de puntos excluye Honda y sus niveles visibles
omiten Gigante aunque hay filas de Gigante en ENTRADAS PC. Revisar la cobertura antes de sumar.

## 3. Arenales, centro de mezclas

APP/misc/tabs/arenales.R y APP/server.R 742–994. El informe distingue posición, movimientos, PyG y rotación.
Las familias son consumo, consumo mezcla, pasilla molido, pasilla soluble, ripio y robusta.

| Sección | Fuente y regla | Referencia |
|---|---|---|
| Inventario de producto terminado | ANPOSCOP, producto terminado en sacos | server.R 748–790 |
| Ventas por entregar | ANPOSCOP, ventas al corte y meses siguientes. Sumar sacos y ponderar valor por kilo con sacos | server.R 748–790 |
| Contratos pendientes | ANPOSCOP, contratos pendientes en sacos | server.R 748–790 |
| Entradas propias | RESDIA de sede 32, kilos ajustados / 62,5 por producto | DataPrep.R 148–167 |
| Entradas trasladadas | PNAKDX1, movimiento 82, sumar KPnaSac según producto | 168–186 |
| Despachos | EXCMVI, movimiento 3, ExcKls / 62,5 | 187–206 |
| Facturación | FCTFACN1, FCTFACNA y EXPPEDI1. Sacos FcnSacLot por fecha de factura, excluyendo anuladas | 207–228 |
| Rechazos | ANRECHAZOSARE por producto. El ZIP no incluye un panel de reclamos de Arenales | 229–242 |
| Ingresos | CTBCPBM1, NCUENTAS y CuentasArenales.xlsx, hoja V2. Invertir signo de ingresos y dividir por kilos facturados para el valor unitario | 243–302 |
| Costo de venta | Materia prima por producto, costo por kilo, margen y centavos por libra. TRM de EXPMECAF | 303–330 |
| Utilidad bruta | Ingreso contable − costo de venta | 331–355 |
| Costos operacionales | Cuenta y grupo de gasto, entre ellos fletes, personal y empaques | 356–372 |
| Utilidad operacional | Bruta − costos operacionales | 373–385 |
| Otros ingresos | Rubros contables con signo invertido | 386–407 |
| Otros costos | Otros gastos contables menos ajuste financiero de ANFINARENALES | 408–435 |
| Utilidad antes de impuestos | Operacional + otros ingresos − otros costos | 436–450 |
| Impuesto de renta | 35 % de la utilidad mensual positiva, cero en otro caso. Regla histórica del código | 451–465 |
| Utilidad neta | Antes de impuestos − renta. El proceso también prepara indicadores por kilo | 451–491 |
| Rotación de inventarios | CTBSLDC4, cuenta 14301532. Inicial = cierre previo. Promedio = (inicial + final) / 2. Días = 365 × promedio / costo de ventas / 12 | 492–513 |

Las tres tarjetas iniciales usan el último corte de ANPOSCOP con SucursalGrupo = TOTAL y filas TOTAL.
Su alcance debe confirmarse antes de etiquetarlas como saldos exclusivos de Arenales.
La vista no presenta una receta de mezcla ni un balance por lote. Facturación mide sacos e ingresos mide dinero.

## 4. Comprobaciones y decisiones previas a la extracción

La copia de data.RData contiene 66.283 filas en data de enero de 2024 a noviembre de 2026.
ExistenciasPERG, CSN y OFEPEN tienen corte del 19 de diciembre de 2026.
Son fechas del archivo recibido. No certifican la vigencia del sistema.

| Control en R | Resultado y acción |
|---|---|
| Utilidad neta mensual por sede | 245 de 245 combinaciones de siete sedes y 35 meses cumplen antes del corte + resultado del corte, con diferencia inferior a 0,01 |
| Utilidad neta de Arenales | 35 de 35 meses cumplen antes de impuestos − renta con la misma tolerancia |
| Sucursal ausente | 1.469 filas, 210 con valor distinto de cero en variables y utilidades. Revisar códigos antes de convertir a factor y conciliar las filas excluidas por el filtro de sesión |
| Valores no finitos | 31 faltantes de costos de rechazos sin sucursal y 12 infinitos en costos de Arenales. Revisar kilos facturados y otros denominadores antes de dividir |
| Clasificación de costos | 164 filas de Arenales con subsecciones de costo bajo RECHAZOS. El completado de costos asigna esa sección. Corregir antes de agrupar por sección |
| Cobertura de entradas | aux_prov empieza en enero de 2025. REGTRN filtra por número de mes en todos los años. Recuperar años completos si se requiere comparar cierres anteriores |

Estos controles validan consistencia interna del archivo, no la conciliación con los comprobantes del sistema.

### Excepciones que requieren decisión

- Agosto de 2024 excluye traslados en producción y los reincorpora en los denominadores de energía y movilización.
- Desde 2025 se excluyen vigilancia y predial y alumbrado de los costos fijos en el paso de filtrado.
  El presupuesto contiene excepciones de predial y vigilancia. Revisar también el reemplazo de viajes por un ajuste cero.
- El resultado de cortes de Medellín se sobrescribe en enero y febrero de 2025. Preservar valor calculado y ajuste por separado.
- La consulta de punto de compra para Popayán contiene dos límites inferiores de RegCiuC (41000 y 41999).
  Confirmar si debe ser un intervalo antes de cambiar el filtro.
- El ZIP incluye CuentasArenales2.xlsx. El código pide CuentasArenales.xlsx, MaestroSuperiores.xlsx y Scores.xlsx.
  Confirmar la versión de cada maestro. Las plantillas de exportación se encuentran en APP/data.

## 5. Plan de extracción

1. Preparar dimensiones de sede, producto, lote, geografía, proveedor, cuenta y centro de costo.
   Usar racafeBD para las conexiones autorizadas y configuración externa para secretos.
2. Extraer RESDIA por día, sede, movimiento, tipo y calidad. Mantener REGTRN al nivel de registro.
   Validar con una sede y un mes los kilos, proveedores y municipios antes de ampliar al histórico.
3. Extraer EXCMVI por lote y movimiento, conservar kilos y sacos originales, identificar terceros y traslados.
   Conciliar producción, despachos y superiores antes de valorarlos. Conservar numeradores y denominadores.
4. Incorporar contabilidad por comprobante y línea, presupuestos, costos estándar, puntos y cortes.
   Conciliar primero cada sede y después el consolidado, separando detalle y totales.
5. Construir por separado Arenales con inventario, facturas, movimientos y PyG. Conservar fechas independientes
   para posiciones y saldos. Verificar el alcance de ANPOSCOP y los maestros de cuentas.
6. Comparar pantalla y exportaciones PlantillaAcumulado, PlantillaTrilladoras y PlantillaArenales
   con un cierre mensual, un acumulado y un cambio de año antes de sustituir el proceso anterior.
