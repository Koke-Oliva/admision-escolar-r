# ============================================================
# 05_indicadores.R
# Proyecto: Validación, monitoreo e indicadores del proceso
#           de admisión escolar en R
# Autor: Jorge Auad Oliva
# Objetivo: construir indicadores operativos, territoriales y
#           de calidad de datos
# ============================================================

source(here::here("R", "00_paquetes.R"))

if (!file.exists(here::here("data", "processed", "base_consolidada.csv"))) {
  source(here::here("R", "04_consolidacion.R"))
}

if (!file.exists(here::here("data", "processed", "inconsistencias.csv"))) {
  source(here::here("R", "03_validaciones.R"))
}

estudiantes <- readr::read_csv(here::here("data", "processed", "estudiantes_limpios.csv"), show_col_types = FALSE)
establecimientos <- readr::read_csv(here::here("data", "processed", "establecimientos_limpios.csv"), show_col_types = FALSE)
vacantes <- readr::read_csv(here::here("data", "processed", "vacantes_limpias.csv"), show_col_types = FALSE)
postulaciones <- readr::read_csv(here::here("data", "processed", "postulaciones_limpias.csv"), show_col_types = FALSE)
asignaciones <- readr::read_csv(here::here("data", "processed", "asignaciones_limpias.csv"), show_col_types = FALSE)
lista_espera <- readr::read_csv(here::here("data", "processed", "lista_espera_limpia.csv"), show_col_types = FALSE)
inconsistencias <- readr::read_csv(here::here("data", "processed", "inconsistencias.csv"), show_col_types = FALSE)

postulaciones_validas <- postulaciones %>% filter(estado_postulacion == "Válida")

total_vacantes_validas <- vacantes %>%
  filter(vacantes_disponibles >= 0) %>%
  summarise(total = sum(vacantes_disponibles, na.rm = TRUE)) %>%
  pull(total)

indicadores_generales <- tibble::tibble(
  indicador = c(
    "Total estudiantes",
    "Total postulaciones",
    "Total postulaciones válidas",
    "Total establecimientos",
    "Total vacantes disponibles válidas",
    "Total estudiantes asignados",
    "Total estudiantes en lista de espera",
    "Tasa de asignación sobre estudiantes",
    "Ratio postulaciones válidas por vacante",
    "Total inconsistencias detectadas"
  ),
  valor = c(
    n_distinct(estudiantes$id_estudiante),
    nrow(postulaciones),
    nrow(postulaciones_validas),
    n_distinct(establecimientos$rbd),
    total_vacantes_validas,
    n_distinct(asignaciones$id_estudiante),
    n_distinct(lista_espera$id_estudiante),
    n_distinct(asignaciones$id_estudiante) / n_distinct(estudiantes$id_estudiante),
    nrow(postulaciones_validas) / total_vacantes_validas,
    nrow(inconsistencias)
  )
)

postulaciones_region <- postulaciones_validas %>%
  left_join(establecimientos %>% select(rbd, region, comuna), by = c("rbd_postulado" = "rbd")) %>%
  count(region, name = "postulaciones_validas")

vacantes_region <- vacantes %>%
  filter(vacantes_disponibles >= 0) %>%
  left_join(establecimientos %>% select(rbd, region), by = "rbd") %>%
  group_by(region) %>%
  summarise(vacantes_disponibles = sum(vacantes_disponibles, na.rm = TRUE), .groups = "drop")

asignaciones_region <- asignaciones %>%
  left_join(establecimientos %>% select(rbd, region), by = c("rbd_asignado" = "rbd")) %>%
  count(region, name = "asignados")

indicadores_region <- vacantes_region %>%
  full_join(postulaciones_region, by = "region") %>%
  full_join(asignaciones_region, by = "region") %>%
  mutate(
    across(c(vacantes_disponibles, postulaciones_validas, asignados), ~ replace_na(., 0)),
    ratio_demanda_vacante = if_else(vacantes_disponibles > 0, postulaciones_validas / vacantes_disponibles, NA_real_),
    tasa_asignacion_region = if_else(postulaciones_validas > 0, asignados / postulaciones_validas, NA_real_)
  ) %>%
  arrange(desc(ratio_demanda_vacante))

postulaciones_nivel <- postulaciones_validas %>%
  count(nivel_postula, name = "postulaciones_validas")

vacantes_nivel <- vacantes %>%
  filter(vacantes_disponibles >= 0) %>%
  group_by(nivel) %>%
  summarise(vacantes_disponibles = sum(vacantes_disponibles, na.rm = TRUE), .groups = "drop")

asignaciones_nivel <- asignaciones %>%
  count(nivel_asignado, name = "asignados")

lista_nivel <- lista_espera %>%
  count(nivel, name = "lista_espera")

indicadores_nivel <- vacantes_nivel %>%
  full_join(postulaciones_nivel, by = c("nivel" = "nivel_postula")) %>%
  full_join(asignaciones_nivel, by = c("nivel" = "nivel_asignado")) %>%
  full_join(lista_nivel, by = "nivel") %>%
  mutate(
    across(c(vacantes_disponibles, postulaciones_validas, asignados, lista_espera), ~ replace_na(., 0)),
    ratio_demanda_vacante = if_else(vacantes_disponibles > 0, postulaciones_validas / vacantes_disponibles, NA_real_),
    tasa_asignacion_nivel = if_else(postulaciones_validas > 0, asignados / postulaciones_validas, NA_real_)
  ) %>%
  arrange(desc(ratio_demanda_vacante))

indicadores_calidad <- inconsistencias %>%
  count(severidad, tipo_error, sort = TRUE, name = "cantidad")

alertas <- dplyr::bind_rows(
  indicadores_region %>%
    filter(!is.na(ratio_demanda_vacante) & ratio_demanda_vacante > 1.20) %>%
    transmute(tipo_alerta = "Presión alta de demanda por vacante", unidad = region, valor = ratio_demanda_vacante),
  indicadores_nivel %>%
    filter(!is.na(ratio_demanda_vacante) & ratio_demanda_vacante > 1.20) %>%
    transmute(tipo_alerta = "Presión alta por nivel", unidad = nivel, valor = ratio_demanda_vacante)
)

# Guardar salidas
readr::write_csv(indicadores_generales, here::here("data", "processed", "indicadores_generales.csv"))
readr::write_csv(indicadores_region, here::here("data", "processed", "indicadores_region.csv"))
readr::write_csv(indicadores_nivel, here::here("data", "processed", "indicadores_nivel.csv"))
readr::write_csv(indicadores_calidad, here::here("data", "processed", "indicadores_calidad.csv"))
readr::write_csv(alertas, here::here("data", "processed", "alertas.csv"))

message("Indicadores calculados correctamente.")
print(indicadores_generales)
