# Validación, monitoreo e indicadores del proceso de admisión escolar en R

## Descripción general

Este repositorio presenta un pipeline reproducible en **R/RStudio** orientado a la consolidación, validación y análisis de datos simulados de un proceso de admisión escolar.

El proyecto fue diseñado para representar un escenario de trabajo analítico con foco en:

- integración de múltiples tablas,
- control de calidad de datos,
- detección de inconsistencias,
- construcción de indicadores operativos,
- generación automatizada de reportes para apoyo a la gestión.

Más que un ejercicio de modelamiento predictivo, este trabajo busca demostrar capacidades aplicadas en **análisis de datos, validación, trazabilidad y monitoreo de procesos**.

---

## Objetivo del proyecto

Desarrollar un flujo analítico reproducible que permita:

1. consolidar información proveniente de distintas fuentes,
2. validar reglas de consistencia y negocio,
3. identificar errores críticos en los datos,
4. construir indicadores de demanda, vacantes, asignación y lista de espera,
5. generar un informe automatizado en R Markdown.

---

## Componentes del proyecto

El repositorio incluye las siguientes etapas:

- **Simulación de datos** para representar un proceso de admisión escolar.
- **Carga y limpieza** de archivos estructurados.
- **Validación de calidad de datos** y detección de inconsistencias.
- **Consolidación analítica** de las tablas principales.
- **Cálculo de indicadores operativos** por región y nivel educativo.
- **Visualización de resultados**.
- **Reporte automatizado** en formato HTML.

---

## Estructura del repositorio

```text
admision-escolar-r/
├── data/
│   ├── raw/                # Datos simulados de entrada
│   └── processed/          # Datos procesados, indicadores y salidas intermedias
├── img/                    # Recursos gráficos del proyecto
├── output/                 # Archivos exportados
├── R/                      # Scripts del flujo analítico
├── report/                 # Informe automatizado en R Markdown / HTML
├── README.md
├── .gitignore
└── mini-proyecto-admision-r.Rproj
