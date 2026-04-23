# Validación, monitoreo e indicadores del proceso de admisión escolar en R

## Descripción
Este proyecto desarrolla un pipeline reproducible en **R/RStudio** para consolidar, validar y analizar datos simulados de un proceso de admisión escolar. El flujo incluye control de calidad, detección de inconsistencias, construcción de indicadores operativos y generación automatizada de reportes para apoyo a la gestión y toma de decisiones.

## Objetivos
- Consolidar múltiples tablas asociadas al proceso de admisión.
- Implementar validaciones de calidad de datos y reglas de negocio.
- Detectar inconsistencias críticas para la operación.
- Construir indicadores operativos y territoriales.
- Generar visualizaciones e informe automatizado en R Markdown.

## Estructura del proyecto
- `R/`: scripts del flujo analítico.
- `data/raw/`: datos simulados de entrada.
- `data/processed/`: bases procesadas y resultados.
- `report/`: informe en R Markdown.
- `output/`: tablas y gráficos exportados.

## Herramientas
- R
- RStudio
- tidyverse
- janitor
- lubridate
- R Markdown

## Estado actual
- [x] Estructura inicial del proyecto
- [x] Script de paquetes
- [x] Simulación de datos
- [x] Esqueleto inicial del informe
- [ ] Validaciones
- [ ] Indicadores
- [ ] Visualizaciones finales
- [ ] Exportación automatizada

## Cómo ejecutar
1. Abrir el proyecto en RStudio.
2. Ejecutar `R/00_paquetes.R`.
3. Ejecutar `R/01_simular_datos.R`.
4. Renderizar `report/informe_admision.Rmd`.

## Autor
Jorge Auad Oliva
