# Maestros de gestión

Desde la raíz, con las conexiones corporativas configuradas para racafeBD y con racafeCore y readxl instalados, ejecute

```r
source("DataPrep/maestros.R", encoding = "UTF-8")
maestros <- CargarMaestros()
maestros$pendientes
```

La función devuelve una lista en memoria. Las consultas son de lectura.
El alias cafesys consulta sedes, calidades y lotes. El alias syscafe consulta preparaciones,
defectos, marcas, personas y cuentas. Ambos usan ConsultaSistema con SYS_UID y SYS_PWD.
CargarDatos consulta ANPYGCLPRO y ANDIVIPOLA en la conexión de Analítica.

Coloque los complementos en DataPrep/insumos o pase otra carpeta con el argumento ruta.

| Archivo | Clave | Campos usados |
|---|---|---|
| MaestroSuperiores.xlsx | DefCod y CodPre | Superior |
| Scores.xlsx | PerRazSoc normalizado | Score |
| CuentasArenales.xlsx o CuentasArenales2.xlsx | CtaCod | Categoría y grupo, hoja V2, primeras tres columnas en ese orden |

Utilice una sola versión de cuentas. Si falta un archivo, se emite una advertencia y el campo asociado
queda en NA. Revise pendientes antes de usar la clasificación. Un NA también puede indicar un código sin
correspondencia. Se rechazan claves vacías o duplicadas antes de cruzar los catálogos.

- sucursales contiene siete trilladoras y el centro de mezclas. Consolidado es una vista.
- calidades usa TipCaf y CalCod. lotes usa SucCod y LotCod y conserva los códigos originales.
- productos, marcas, preparaciones y defectos permiten auditar la clasificación de los lotes.
- personas conserva PerCod. dane conserva CodMun en el tipo de origen.
- cuentas contiene el PyG de la compañía 10. cuentas_arenales clasifica las cuentas activas de la compañía
  por sede y cuenta, pues el proceso original consulta movimientos de varias sedes para este informe.
- puntos_compra, lineas_arenales y traslados_arenales contienen las equivalencias del proceso original.

No se guardan datos ni credenciales en el repositorio. La TRM y los movimientos quedan para otra etapa.
Para probar con datos simulados ejecute `Rscript tests/maestros.R`.
