# ============================================================
# 04_consolidacion.R
# Proyecto: Validación, monitoreo e indicadores del proceso
#           de admisión escolar en R
# Autor: Jorge Auad Oliva
# Objetivo: consolidar tablas para análisis descriptivo y
#           seguimiento operacional del proceso
# ============================================================

source(here::here("R", "00_paquetes.R"))

if (!file.exists(here::here("data", "processed", "estudiantes_limpios.csv"))) {
  source(here::here("R", "02_cargar_y_limpiar.R"))
}

estudiantes <- readr::read_csv(
  here::here("data", "processed", "estudiantes_limpios.csv"),
  show_col_types = FALSE
)

establecimientos <- readr::read_csv(
  here::here("data", "processed", "establecimientos_limpios.csv"),
  show_col_types = FALSE
)

vacantes <- readr::read_csv(
  here::here("data", "processed", "vacantes_limpias.csv"),
  show_col_types = FALSE
)

postulaciones <- readr::read_csv(
  here::here("data", "processed", "postulaciones_limpias.csv"),
  show_col_types = FALSE
)

asignaciones <- readr::read_csv(
  here::here("data", "processed", "asignaciones_limpias.csv"),
  show_col_types = FALSE
)

lista_espera <- readr::read_csv(
  here::here("data", "processed", "lista_espera_limpia.csv"),
  show_col_types = FALSE
)

# ------------------------------------------------------------
# Tablas únicas para evitar joins many-to-many no deseados
# ------------------------------------------------------------

estudiantes_unicos <- estudiantes %>%
  arrange(id_estudiante) %>%
  distinct(id_estudiante, .keep_all = TRUE)

establecimientos_unicos <- establecimientos %>%
  arrange(rbd) %>%
  distinct(rbd, .keep_all = TRUE)

vacantes_unicas <- vacantes %>%
  arrange(rbd, nivel) %>%
  distinct(rbd, nivel, .keep_all = TRUE)

asignaciones_unicas <- asignaciones %>%
  arrange(id_estudiante, rbd_asignado, nivel_asignado) %>%
  distinct(
    id_estudiante,
    rbd_asignado,
    nivel_asignado,
    .keep_all = TRUE
  )

# ------------------------------------------------------------
# Base consolidada principal
# ------------------------------------------------------------

base_consolidada <- postulaciones %>%
  left_join(
    estudiantes_unicos %>%
      select(
        id_estudiante,
        run,
        sexo,
        edad,
        region_residencia = region,
        comuna_residencia = comuna,
        prioridad_social,
        hermano_en_establecimiento,
        necesidades_educativas
      ),
    by = "id_estudiante"
  ) %>%
  left_join(
    establecimientos_unicos %>%
      select(
        rbd,
        nombre_establecimiento,
        dependencia,
        region_establecimiento = region,
        comuna_establecimiento = comuna,
        zona
      ),
    by = c("rbd_postulado" = "rbd")
  ) %>%
  left_join(
    vacantes_unicas %>%
      select(
        rbd,
        nivel,
        vacantes_disponibles,
        vacantes_reservadas_pie,
        vacantes_totales
      ),
    by = c("rbd_postulado" = "rbd", "nivel_postula" = "nivel")
  ) %>%
  left_join(
    asignaciones_unicas %>%
      select(
        id_estudiante,
        rbd_asignado,
        nivel_asignado,
        estado_asignacion,
        prioridad_aplicada,
        puntaje_orden
      ),
    by = c(
      "id_estudiante" = "id_estudiante",
      "rbd_postulado" = "rbd_asignado",
      "nivel_postula" = "nivel_asignado"
    )
  ) %>%
  mutate(
    fue_asignado_a_esta_postulacion = if_else(!is.na(estado_asignacion), 1L, 0L)
  )

# ------------------------------------------------------------
# Base consolidada de lista de espera
# ------------------------------------------------------------

base_lista_espera <- lista_espera %>%
  left_join(
    establecimientos_unicos %>%
      select(
        rbd,
        nombre_establecimiento,
        region,
        comuna,
        dependencia
      ),
    by = c("rbd_lista" = "rbd")
  )

# ------------------------------------------------------------
# Exportación de resultados
# ------------------------------------------------------------

readr::write_csv(
  base_consolidada,
  here::here("data", "processed", "base_consolidada.csv")
)

readr::write_csv(
  base_lista_espera,
  here::here("data", "processed", "base_lista_espera_consolidada.csv")
)

# ------------------------------------------------------------
# Resumen de control
# ------------------------------------------------------------

message("Consolidación completada correctamente.")
message("Filas de postulaciones: ", nrow(postulaciones))
message("Filas de base consolidada: ", nrow(base_consolidada))

if (nrow(postulaciones) != nrow(base_consolidada)) {
  warning("La base consolidada no tiene la misma cantidad de filas que postulaciones. Revisar joins.")
}

print(dplyr::glimpse(base_consolidada))