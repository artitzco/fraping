# fraping para Python

Este README es un documento temporal de contexto para la versión Python de
`fraping`. No pretende ser una guía de usuario ni una referencia de API. Su objetivo
es ayudar a personas y agentes que trabajen en el repositorio a entender qué se está
construyendo, por qué se está reorganizando y cuál es el estado actual de la
arquitectura.

El README principal de la raíz conserva el contexto histórico del paquete original en
R y su relación con el artículo académico asociado. Este archivo se centra solamente
en la reconstrucción Python.

## Propósito

`fraping` nació como una librería en R para analizar datos de microscopía FRAP
(Fluorescence Recovery After Photobleaching). Esa versión resolvió un problema real y
acompañó un trabajo académico, pero también acumuló decisiones de diseño difíciles de
mantener.

La versión Python no busca copiar línea por línea el paquete en R. El objetivo es
reconstruir la librería con una arquitectura más clara, extensible y fácil de razonar.
La prioridad actual es separar responsabilidades: datos, modelos, ajuste,
simulación y comparación deben vivir en capas distinguibles.

## Estado actual

El paquete Python vive directamente en `fraping/`, en la raíz del repositorio. Esta
decisión reemplaza la ubicación inicial `python/fraping/` y refleja que el desarrollo
actual está centrado en la nueva librería Python.

La librería aún está en fase de construcción. Algunas APIs pueden cambiar mientras se
define el modelo conceptual definitivo. Por ahora, el código debe favorecer claridad
arquitectónica sobre compatibilidad prematura.

## Arquitectura actual

La organización conceptual vigente es:

- `data.py`: estructuras para representar réplicas FRAP, datasets, curvas de
  fluorescencia, normalización, ajuste por réplica y generación de mallas de tiempo.
- `models.py`: modelos paramétricos de recuperación basados en distribuciones de
  `scipy.stats`.
- `simulation.py`: utilidades de simulación y remuestreo de parámetros.
- `fitting/`: paquete de ajuste y evaluación de modelos, organizado en:
    - `core.py`: clases de coordinación (`ModelComparison`, `InitialParameterSearch`).
    - `plotting.py`: funciones de visualización separadas de la lógica de cálculo.
- `comparison/`: infraestructura para comparar fluorescencias o datasets ya
  configurados.

## Datos y fluorescencia

`FRAPData` representa una réplica individual. `FRAPDataset` agrupa réplicas y coordina
operaciones sobre ellas. La fluorescencia se construye a partir de fórmulas evaluadas
con `numexpr`, usando intensidades crudas o normalizadas por área.

El acceso a la fluorescencia se centraliza en el método unificado `fluorescence()`:
- Si `model=None`, devuelve los datos experimentales crudos.
- Si se proporciona un `model`, realiza el ajuste y devuelve la curva predicha.

Este método ha reemplazado al antiguo `fitted_fluorescence` para simplificar la API. La
columna que contiene los valores de intensidad se denomina siempre **`value`**.

El manejo del tiempo es una parte central del diseño. `FRAPDataset` conserva métodos
para obtener rangos, número de puntos y una malla común de tiempo. La opción
`native_time` permite distinguir entre usar esa malla común o preservar el tiempo
nativo de cada réplica.

## Modelos y ajuste

Los modelos de recuperación derivan de `RecoveryModel` y se expresan como CDFs de
distribuciones de `scipy.stats`, escaladas por un parámetro `alpha`.

La etapa de ajuste vive en `fitting/`. Ambas clases usan una interfaz fluida con
métodos encadenables para su configuración:

- `ModelComparison`: evaluación comparativa de modelos de recuperación sobre un
  `FRAPDataset`. Se configura con `set_dataset()` y `add_model()`. Las métricas
  se calculan bajo demanda mediante `metrics()`.
- `InitialParameterSearch`: búsqueda global de parámetros iniciales mediante
  `scipy.optimize.differential_evolution`. Se configura con `set_model()` y
  `add_dataset()` (soporta múltiples datasets que se consolidan por promediado).

Esta separación busca distinguir el inicio del proceso analítico (ajustar modelos,
decidir parámetros, evaluar desempeño) de las comparaciones posteriores entre
resultados o condiciones experimentales.

## Comparaciones

La carpeta `comparison/` contiene la infraestructura para comparar fluorescencias o
datasets ya configurados.

El núcleo está en `comparison/core.py`:

- `Fluorescence`: configuración necesaria para construir una tabla de fluorescencia
  desde un `FRAPDataset`.
- `FluorescenceComparison`: coordinador que alinea datos en una malla de tiempo y
  ejecuta métodos registrados.
- `ComparisonResult`: contenedor minimalista para el DataFrame de resultados
  consolidado.

El módulo apuesta por un diseño basado en funciones atómicas en lugar de jerarquías de
clases. Los métodos concretos viven en `comparison/methods.py`. La implementación
incluye:

- `pointwise_ttest`: comparación punto a punto entre dos grupos usando t-test.
- `pointwise_shapiro`: prueba de normalidad Shapiro-Wilk por grupo.

La arquitectura permite registrar funciones (temporales/pointwise o globales) que son
ejecutadas por el coordinador, consolidando los resultados en un DataFrame único con
soporte para MultiIndex cuando se usan múltiples métodos.

## Convenciones y Estándares

Para mantener la coherencia en toda la librería, se han establecido los siguientes
estándares:

- **Nomenclatura de Datos**:
  - La columna principal de resultados se llama siempre **`value`**.
  - El valor por defecto de la columna `model` es **`'source'`**.
  - El valor por defecto de la columna `aggregated` es **`'raw'`**.
- **Orden de Parámetros**: Los métodos opcionales siguen el orden: `time`,
  `native_time`, `normalize`, `after_bleach`, `norm_range`, `formula`, `model`, `loss`,
  `nsim`, `method`, `seed`, `agg`.
- **Ajuste de Modelos**: Se utiliza **`'log1p'`** como función de pérdida estándar
  por defecto en todos los procesos de optimización.

## Principios de diseño

- No traducir ciegamente la versión R; reconstruir según las necesidades actuales.
- Mantener responsabilidades separadas antes de optimizar comodidad superficial.
- Evitar compatibilidad prematura mientras la API todavía está en formación.
- No forzar reutilización si vuelve el código más opaco o acoplado.
- Preferir nombres que reflejen el dominio: datos, modelos, ajuste, comparación.
- Mantener las comparaciones concretas fuera del núcleo de comparación.

## Limitaciones actuales

- No hay una suite de tests Python consolidada.
- Los contratos de entrada para archivos Excel todavía no están formalizados.
- Algunos nombres, mensajes y docstrings mezclan inglés y español.
- Varias clases todavía pueden cambiar de nombre conforme se estabilice la arquitectura.
- La documentación de usuario final aún no existe para la versión Python.

## Entorno

El entorno oficial para ejecutar la versión Python es `conda python312`. Cualquier
instalación de dependencias o verificación del paquete debe hacerse en ese entorno,
salvo instrucción explícita en contrario.
