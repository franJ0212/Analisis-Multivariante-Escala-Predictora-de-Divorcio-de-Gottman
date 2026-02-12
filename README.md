# Análisis Multivariante: Escala Predictora de Divorcio de Gottman

Este repositorio contiene un ejercicio analítico exploratorio centrado en estudiar la estructura latente y la organización interna de la "Gottman Divorce Predictor Scale". Utilizando un conjunto de datos del repositorio UCI Machine Learning, el proyecto aplica diversas técnicas de estadística multivariante para deconstruir la configuración de la escala y comprender los factores subyacentes que sustentan su funcionamiento, analizando cómo se articulan sus componentes.

## Contenido del Repositorio

*   **Codigo_FranciscoHernandez_AnselmoSuarez_(AnalisisPredictoresdeDivorcioGottman).ipynb**: Cuaderno principal que documenta el flujo de trabajo completo, desde la carga de datos hasta la aplicación de modelos de reducción de dimensionalidad y clasificación.
*   **MDS.R**: Script en lenguaje R enfocado específicamente en la ejecución y refinamiento del Escalamiento Multidimensional (MDS).

## Resumen Metodológico y Visualización de Resultados

El estudio aborda la problemática desde perspectivas complementarias: clasificación supervisada y análisis de estructura latente.

### 1. Análisis Discriminante Lineal (LDA)
Se implementó LDA no solo con fines predictivos, sino para examinar la capacidad estructural del instrumento para diferenciar grupos. Los resultados mostraron una separación lineal clara entre las clases (casados vs. divorciados), lo que permite analizar qué dimensiones tienen mayor peso en esta distinción.

### 2. Análisis de Factores (AF)
Para interpretar las dimensiones subyacentes de las 54 preguntas, se ajustó un modelo de 4 factores alineado con la teoría psicológica de Gottman:
*   Consonancia y Resiliencia
*   Represión y Conciliación
*   Comunicación Hostil
*   Distanciamiento y Aislamiento

![Distribución Factorial](F1vsF2.png)

### 3. Escalamiento Multidimensional (MDS)
Se aplicó MDS (Mínimos Cuadrados Interval) para visualizar la proximidad entre observaciones. El análisis reveló un patrón distintivo: las parejas casadas muestran alta cohesión (homogeneidad en sus bases), mientras que las divorciadas presentan una gran dispersión, indicando que las rutas hacia el divorcio son multifactoriales y heterogéneas.

![Escalamiento Multidimensional](MDS+interval.png)

### 4. Análisis de Correspondencia
Se examinaron las asociaciones entre los perfiles de respuesta y el estado de la relación. Se observó que las respuestas de evitación del conflicto y comunicación hostil se asocian fuertemente al grupo de divorciados.

![Análisis de Correspondencia - Casados](AC-casados.png)
![Análisis de Correspondencia - Divorciados](AC-Divorciados.png)

## Créditos
**Autores:** Lic. Anselmo Daniel Suarez Muñoz y Lic. Francisco Javier Hernández Velasco
**Institución:** CIMAT
**Fecha:** Junio 2024

*Este proyecto se presenta como muestra de competencias en análisis estadístico multivariante, minería de datos y uso de herramientas computacionales para la investigación social.*
