# ============================================================
# 00_paquetes.R
# Proyecto: Validación, monitoreo e indicadores del proceso
#           de admisión escolar en R
# Autor: Jorge Auad Oliva
# Objetivo: instalar y cargar paquetes necesarios
# ============================================================

paquetes <- c(
  "tidyverse",
  "janitor",
  "lubridate",
  "skimr",
  "glue",
  "scales",
  "rmarkdown",
  "knitr",
  "here"
)

instalar_si_falta <- function(paquete) {
  if (!require(paquete, character.only = TRUE)) {
    install.packages(paquete, dependencies = TRUE)
    library(paquete, character.only = TRUE)
  }
}

invisible(lapply(paquetes, instalar_si_falta))

message("Paquetes cargados correctamente.")


