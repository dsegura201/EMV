# Análisis exploratorio de una base de datos de glaucoma

Práctica de **Estadística Multivariante** · Universidad de Granada · Curso 2026–2027

## Objetivo

Analizar los datos de pacientes intervenidos de glaucoma mediante láser (`Tarea_Glaucoma_DB.xlsx`, hoja `SLT`) para responder a la pregunta:

> ¿Está relacionada la condición del paciente antes de la operación con su evolución posterior?

## Los datos

- 121 registros, cada uno correspondiente a **un ojo intervenido** (algunos pacientes pueden tener los dos ojos).
- 18 variables: sexo, edad, ojo, tipo de glaucoma, impactos, cuadrantes, energía, cirugías previas, número de fármacos, dolor y **presión intraocular (PIO)** antes de la intervención y a la semana, al mes y a los tres meses.
- El seguimiento llega solo a los 3 meses y hay muchos datos ausentes (el 71 % a los tres meses), por lo que no se pueden sacar conclusiones sobre el largo plazo.

## Qué se ha hecho

- **Depuración** de los datos sin modificar el original: anotaciones de texto en variables numéricas, PIO imposibles (0 mmHg), fechas convertidas por Excel y categorías mal escritas.
- **Estadística descriptiva y gráficos**: histogramas, diagramas de caja, evolución de la PIO y diagramas de dispersión.
- **Comparación antes–después**: test t para datos emparejados, comprobación de normalidad (Shapiro–Wilk y Q–Q), Wilcoxon, tamaño del efecto, corrección de Holm y test de Friedman.
- **Relación entre la condición inicial y la evolución**: correlaciones de Pearson y Spearman, regresión lineal simple y comparación por grupos (Kruskal–Wallis).
- **Análisis de sensibilidad** para valores atípicos y para la posible dependencia entre ojos del mismo paciente.

## Conclusiones principales

- La PIO baja de forma significativa tras la intervención: en los 35 ojos con dato a los tres meses pasa de 25,31 a 18,49 mmHg (reducción media de 6,83 mmHg; IC 95 %: 4,83–8,83).
- La PIO inicial se relaciona con la evolución: los ojos con más presión de partida tienen mayores reducciones, pero terminan con presiones finales más altas (r = 0,65; pendiente 0,52). Puede influir la regresión a la media.
- No se encontró relación con la edad, el sexo, los fármacos previos, los impactos, la energía ni el tipo de glaucoma.
- Limitaciones: muchos datos ausentes, posible dependencia entre ojos, seguimiento de solo 3 meses y sin grupo de control.

## Contenido del repositorio

| Archivo | Descripción |
|---|---|
| `Memoria.pdf` | Informe completo de la práctica |
| `analisis_glaucoma.R` | Script de R con el análisis |
| `Tarea_Glaucoma_DB.xlsx` | Base de datos original |

## Cómo reproducirlo

Hace falta R y el paquete `readxl`. Con el Excel y el script en la misma carpeta:

```r
install.packages("readxl")
source("analisis_glaucoma.R")
```
