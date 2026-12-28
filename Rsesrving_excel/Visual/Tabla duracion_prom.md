# Tabla Dinámica: Duración Promedio Ponderada por Prima

## 1. Descripción general

Este procedimiento permite generar una tabla dinámica en Microsoft Excel mediante VBA, con el propósito de agregar información de primas emitidas y productos de prima por duración, agrupados por ramo o subramo y año.

La tabla dinámica constituye un insumo para el cálculo de la duración promedio ponderada por prima, dentro de los procesos de procesamiento y validación de información del RR-4.

El procedimiento se encuentra diseñado para reproducir una configuración previamente identificada en un archivo Excel, permitiendo su reutilización en ejecuciones posteriores.

## 2. Identificación de la tabla dinámica

| Propiedad | Valor |
|---|---|
| Nombre original | `TablaDinámica1` |
| Hoja original | `DurProm_Pond` |
| Tabla de origen | `Tabla1` |
| Tipo de procedimiento | Agregación mediante tabla dinámica |
| Lenguaje de automatización | VBA |
| Macro de reproducción | `Crear_Tabla_Dinamica_DurProm` |
| Archivo de código | `Crear_Tabla_Dinamica_DurProm.bas` |

## 3. Estructura de los datos de entrada

El procedimiento utiliza una tabla estructurada de Excel denominada `Tabla1`.

### 3.1. Variables requeridas

| Variable | Descripción | Uso |
|---|---|---|
| `Ramo o Subramo` | Clasificación del registro por ramo o subramo. | Agrupación principal |
| `Año` | Año asociado al registro. | Agrupación secundaria |
| `Prima emitida` | Importe de prima emitida correspondiente al registro. | Agregación por suma |
| `Prima emitida*DurProm` | Producto de la prima emitida por la duración promedio del registro. | Agregación por suma |

### 3.2. Consideraciones

- Los nombres de las columnas deben coincidir exactamente con los establecidos en el código VBA.
- Las variables utilizadas para las agregaciones deben contener valores numéricos.
- La tabla de origen debe existir antes de ejecutar la macro.
- El procedimiento no genera ni transforma las variables de entrada.
- La variable `Prima emitida*DurProm` debe encontrarse calculada previamente.

## 4. Configuración de la tabla dinámica

### 4.1. Campos de filas

La tabla utiliza dos niveles de agrupación:

| Posición | Campo |
|---|---|
| 1 | `Ramo o Subramo` |
| 2 | `Año` |

Esta configuración permite obtener agregaciones para cada combinación de ramo o subramo y año.

### 4.2. Campos de columnas

Se utiliza el campo especial `Valores` de Excel para presentar las medidas agregadas en columnas independientes.

### 4.3. Campos de valores

| Campo de origen | Función | Nombre mostrado | Formato |
|---|---|---|---|
| `Prima emitida` | Suma | `Suma de Prima emitida` | `#,##0` |
| `Prima emitida*DurProm` | Suma | `Suma de Prima emitida*DurProm` | `#,##0` |

Ambos campos utilizan la función `xlSum`, cuyo identificador VBA es `-4157`.

El formato `#,##0` presenta los resultados sin decimales, pero no modifica la precisión de los valores almacenados.

### 4.4. Filtros

La configuración original no contiene campos en el área de filtros de la tabla dinámica.

Esto no implica necesariamente que no existan filtros aplicados directamente sobre los elementos de las filas o columnas.

## 5. Metodología de agregación

Para cada combinación de ramo o subramo y año, se calculan las siguientes magnitudes.

### 5.1. Prima emitida total

\[
P_{r,a}=\sum_{i\in I_{r,a}}P_i
\]

Donde:

- \(P_{r,a}\): prima emitida agregada del ramo o subramo \(r\) y año \(a\).
- \(P_i\): prima emitida del registro \(i\).
- \(I_{r,a}\): conjunto de registros correspondientes a la combinación de ramo o subramo y año.

### 5.2. Suma de prima por duración

\[
PD_{r,a}=\sum_{i\in I_{r,a}}P_iD_i
\]

Donde:

- \(PD_{r,a}\): suma de los productos de prima por duración.
- \(D_i\): duración promedio asociada al registro \(i\).

### 5.3. Duración promedio ponderada

A partir de las dos agregaciones anteriores, es posible calcular:

\[
\overline{D}_{r,a}
=
\frac{PD_{r,a}}{P_{r,a}}
=
\frac{\sum_{i\in I_{r,a}}P_iD_i}
{\sum_{i\in I_{r,a}}P_i}
\]

**Importante:** la tabla dinámica documentada únicamente realiza las dos agregaciones. El cálculo de la razón anterior no forma parte de la configuración extraída y debe implementarse por separado, cuando corresponda.

Asimismo, deberá definirse el tratamiento de los grupos cuya suma de primas sea cero.

## 6. Procedimiento de ejecución

### 6.1. Requisitos

- Microsoft Excel de escritorio con soporte para VBA.
- Archivo habilitado para macros (`.xlsm`).
- Tabla estructurada `Tabla1`.
- Variables requeridas disponibles.
- Módulo VBA que contenga `Crear_Tabla_Dinamica_DurProm`.

### 6.2. Ejecución

1. Abrir el archivo Excel.
2. Verificar la existencia de `Tabla1`.
3. Confirmar los nombres de las variables requeridas.
4. Abrir el editor VBA mediante `Alt + F11`.
5. Ejecutar la macro `Crear_Tabla_Dinamica_DurProm` mediante `F5` o desde `Alt + F8` en Excel.
6. Revisar la hoja generada.
7. Validar los resultados agregados contra la información de origen.

### 6.3. Resultados

La macro propuesta genera una nueva hoja denominada:

`DurProm_HHMMSS`

La tabla dinámica se crea a partir de la celda `A3`.

La salida contiene las sumas de prima emitida y de prima por duración, agrupadas por ramo o subramo y año.

## 7. Controles de validación recomendados

| Control | Objetivo |
|---|---|
| Existencia de `Tabla1` | Verificar la disponibilidad del origen de datos. |
| Estructura de columnas | Confirmar que las cuatro variables requeridas estén presentes. |
| Tipos de datos | Verificar que las variables de agregación sean numéricas. |
| Integridad de agrupaciones | Confirmar que los registros se clasifiquen correctamente por ramo y año. |
| Conciliación de primas | Comparar la suma de primas de origen contra la agregación obtenida. |
| Conciliación de productos | Comparar la suma de prima por duración contra los registros originales. |
| Revisión de filtros | Confirmar que no existan exclusiones no previstas. |
| Validación de resultados | Identificar diferencias entre la ejecución actual y la configuración original. |

La ejecución de estos controles debe documentarse por separado. Su inclusión en esta sección no significa que estén automatizados en la macro.

## 8. Alcance y limitaciones

El procedimiento permite:

- Crear una tabla dinámica a partir de una tabla estructurada existente.
- Agrupar información por ramo o subramo y año.
- Obtener las dos sumas configuradas.
- Presentar las medidas agregadas en columnas.
- Reutilizar el código VBA en ejecuciones posteriores.

El procedimiento no contempla actualmente:

- La generación de la base original.
- El cálculo previo de la duración promedio.
- La construcción de la variable `Prima emitida*DurProm`.
- El cálculo final de la duración promedio ponderada.
- La conciliación automática de resultados.
- La reproducción de todas las propiedades visuales y filtros específicos de la tabla original.

## 9. Control de versiones

El código VBA puede almacenarse en GitHub mediante un archivo `.bas`.

Se recomienda conservar:

- El código fuente de la macro.
- La documentación de su funcionamiento.
- Los cambios realizados a la metodología.
- Las dependencias y variables requeridas.
- Los resultados de las pruebas de validación.

Los archivos de datos originales y las evidencias institucionales pueden mantenerse en el entorno autorizado de la organización, separados del repositorio de código.

## 10. Estado de implementación

| Componente | Estado |
|---|---|
| Identificación de la tabla original | Completado |
| Extracción de campos y agregaciones | Completado |
| Elaboración de macro de reproducción | Completado |
| Validación de ejecución sobre nueva base | Pendiente de confirmar |
| Conciliación con tabla original | Pendiente |
| Automatización de duración ponderada | No incluida |

---

## 11. Conclusión

La tabla dinámica `TablaDinámica1` permite consolidar, por ramo o subramo y año, las primas emitidas y los productos de prima por duración.

Su configuración se ha trasladado a una propuesta de automatización mediante VBA, facilitando la documentación, reutilización y control de versiones del procedimiento.

La reproducción funcional y la equivalencia de resultados deberán confirmarse mediante pruebas sobre las bases correspondientes antes de incorporar la macro como parte de un proceso operativo recurrente.
