# ============================================================
# 03_validaciones.R
# Proyecto: Validación, monitoreo e indicadores del proceso
#           de admisión escolar en R
# Autor: Jorge Auad Oliva
# Objetivo: aplicar reglas de validación de datos y reglas de
#           negocio, generando tablas de inconsistencias
# ============================================================

source(here::here("R", "00_paquetes.R"))

if (!file.exists(here::here("data", "processed", "estudiantes_limpios.csv"))) {
  source(here::here("R", "02_cargar_y_limpiar.R"))
}

# -----------------------------
# 1) Cargar datos limpios
# -----------------------------
estudiantes <- readr::read_csv(here::here("data", "processed", "estudiantes_limpios.csv"), show_col_types = FALSE)
establecimientos <- readr::read_csv(here::here("data", "processed", "establecimientos_limpios.csv"), show_col_types = FALSE)
vacantes <- readr::read_csv(here::here("data", "processed", "vacantes_limpias.csv"), show_col_types = FALSE)
postulaciones <- readr::read_csv(here::here("data", "processed", "postulaciones_limpias.csv"), show_col_types = FALSE)
asignaciones <- readr::read_csv(here::here("data", "processed", "asignaciones_limpias.csv"), show_col_types = FALSE)
lista_espera <- readr::read_csv(here::here("data", "processed", "lista_espera_limpia.csv"), show_col_types = FALSE)

# -----------------------------
# 2) Función auxiliar
# -----------------------------
crear_inconsistencia <- function(data, tipo_error, severidad, tabla_origen, id_registro, detalle) {
  data %>%
    transmute(
      tipo_error = tipo_error,
      severidad = severidad,
      tabla_origen = tabla_origen,
      id_registro = as.character({{ id_registro }}),
      detalle = {{ detalle }}
    )
}

edad_esperada <- function(nivel, edad) {
  dplyr::case_when(
    nivel == "Prekinder" & edad %in% 4:5 ~ TRUE,
    nivel == "Kinder" & edad %in% 5:6 ~ TRUE,
    nivel == "1B" & edad %in% 6:7 ~ TRUE,
    nivel == "2B" & edad %in% 7:8 ~ TRUE,
    nivel == "3B" & edad %in% 8:9 ~ TRUE,
    TRUE ~ FALSE
  )
}

# -----------------------------
# 3) Validaciones por tabla
# -----------------------------
inc_est_id_duplicado <- estudiantes %>%
  add_count(id_estudiante, name = "n_id") %>%
  filter(n_id > 1) %>%
  crear_inconsistencia(
    tipo_error = "Id estudiante duplicado",
    severidad = "Crítica",
    tabla_origen = "estudiantes",
    id_registro = id_estudiante,
    detalle = paste0("El id_estudiante aparece ", n_id, " veces.")
  )

inc_est_run_duplicado <- estudiantes %>%
  add_count(run, name = "n_run") %>%
  filter(n_run > 1) %>%
  crear_inconsistencia(
    tipo_error = "RUN duplicado",
    severidad = "Crítica",
    tabla_origen = "estudiantes",
    id_registro = id_estudiante,
    detalle = paste0("El RUN ", run, " aparece ", n_run, " veces.")
  )

inc_est_comuna_faltante <- estudiantes %>%
  filter(is.na(comuna) | comuna == "") %>%
  crear_inconsistencia(
    tipo_error = "Comuna faltante",
    severidad = "Moderada",
    tabla_origen = "estudiantes",
    id_registro = id_estudiante,
    detalle = "El estudiante no registra comuna de residencia."
  )

inc_est_edad_nivel <- estudiantes %>%
  mutate(edad_valida = edad_esperada(nivel_postula, edad)) %>%
  filter(!edad_valida) %>%
  crear_inconsistencia(
    tipo_error = "Edad incompatible con nivel",
    severidad = "Crítica",
    tabla_origen = "estudiantes",
    id_registro = id_estudiante,
    detalle = paste0("Edad ", edad, " no compatible con nivel ", nivel_postula, ".")
  )

inc_vacantes_negativas <- vacantes %>%
  filter(vacantes_disponibles < 0 | vacantes_reservadas_pie < 0 | vacantes_totales < 0) %>%
  crear_inconsistencia(
    tipo_error = "Vacantes negativas",
    severidad = "Crítica",
    tabla_origen = "vacantes",
    id_registro = paste(rbd, nivel, sep = "_"),
    detalle = paste0("Valores de vacantes no válidos para RBD ", rbd, " y nivel ", nivel, ".")
  )

inc_vacantes_total_inconsistente <- vacantes %>%
  filter(vacantes_totales != vacantes_disponibles + vacantes_reservadas_pie) %>%
  crear_inconsistencia(
    tipo_error = "Vacantes totales inconsistentes",
    severidad = "Crítica",
    tabla_origen = "vacantes",
    id_registro = paste(rbd, nivel, sep = "_"),
    detalle = "vacantes_totales no coincide con la suma de disponibles y PIE."
  )

inc_post_preferencia <- postulaciones %>%
  filter(!preferencia %in% 1:3) %>%
  crear_inconsistencia(
    tipo_error = "Preferencia fuera de rango",
    severidad = "Moderada",
    tabla_origen = "postulaciones",
    id_registro = id_postulacion,
    detalle = paste0("Preferencia declarada: ", preferencia, ".")
  )

inc_post_rbd_inexistente <- postulaciones %>%
  anti_join(establecimientos %>% select(rbd), by = c("rbd_postulado" = "rbd")) %>%
  crear_inconsistencia(
    tipo_error = "RBD postulado inexistente",
    severidad = "Crítica",
    tabla_origen = "postulaciones",
    id_registro = id_postulacion,
    detalle = paste0("El RBD postulado ", rbd_postulado, " no existe en establecimientos.")
  )

inc_post_estudiante_inexistente <- postulaciones %>%
  anti_join(estudiantes %>% select(id_estudiante), by = "id_estudiante") %>%
  crear_inconsistencia(
    tipo_error = "Estudiante inexistente en postulación",
    severidad = "Crítica",
    tabla_origen = "postulaciones",
    id_registro = id_postulacion,
    detalle = paste0("El id_estudiante ", id_estudiante, " no existe en estudiantes.")
  )

inc_post_duplicada <- postulaciones %>%
  add_count(id_estudiante, rbd_postulado, nivel_postula, name = "n_dup") %>%
  filter(n_dup > 1) %>%
  crear_inconsistencia(
    tipo_error = "Postulación duplicada mismo establecimiento-nivel",
    severidad = "Crítica",
    tabla_origen = "postulaciones",
    id_registro = id_postulacion,
    detalle = paste0(
      "El estudiante ", id_estudiante,
      " registra ", n_dup,
      " postulaciones al mismo establecimiento y nivel."
    )
  )

inc_asig_multiasignado <- asignaciones %>%
  add_count(id_estudiante, name = "n_asig") %>%
  filter(n_asig > 1) %>%
  crear_inconsistencia(
    tipo_error = "Estudiante con múltiples asignaciones",
    severidad = "Crítica",
    tabla_origen = "asignaciones",
    id_registro = id_estudiante,
    detalle = paste0("El estudiante posee ", n_asig, " asignaciones registradas.")
  )

inc_asig_rbd_inexistente <- asignaciones %>%
  anti_join(establecimientos %>% select(rbd), by = c("rbd_asignado" = "rbd")) %>%
  crear_inconsistencia(
    tipo_error = "RBD asignado inexistente",
    severidad = "Crítica",
    tabla_origen = "asignaciones",
    id_registro = id_estudiante,
    detalle = paste0("El RBD asignado ", rbd_asignado, " no existe en establecimientos.")
  )

postulaciones_validas_clave <- postulaciones %>%
  filter(estado_postulacion == "Válida") %>%
  distinct(id_estudiante, rbd_postulado, nivel_postula)

inc_asig_sin_post_valida <- asignaciones %>%
  anti_join(
    postulaciones_validas_clave,
    by = c("id_estudiante" = "id_estudiante", "rbd_asignado" = "rbd_postulado", "nivel_asignado" = "nivel_postula")
  ) %>%
  crear_inconsistencia(
    tipo_error = "Asignación sin postulación válida asociada",
    severidad = "Crítica",
    tabla_origen = "asignaciones",
    id_registro = id_estudiante,
    detalle = "No se encontró una postulación válida compatible con la asignación."
  )

inc_lista_asignado <- lista_espera %>%
  semi_join(asignaciones %>% select(id_estudiante), by = "id_estudiante") %>%
  crear_inconsistencia(
    tipo_error = "Estudiante asignado y en lista de espera",
    severidad = "Crítica",
    tabla_origen = "lista_espera",
    id_registro = id_estudiante,
    detalle = "El estudiante figura simultáneamente como asignado y en lista de espera."
  )

inc_lista_rbd_inexistente <- lista_espera %>%
  anti_join(establecimientos %>% select(rbd), by = c("rbd_lista" = "rbd")) %>%
  crear_inconsistencia(
    tipo_error = "RBD de lista de espera inexistente",
    severidad = "Crítica",
    tabla_origen = "lista_espera",
    id_registro = id_estudiante,
    detalle = paste0("El RBD ", rbd_lista, " no existe en establecimientos.")
  )

asignaciones_por_cupo <- asignaciones %>%
  count(rbd_asignado, nivel_asignado, name = "n_asignados") %>%
  left_join(
    vacantes %>% select(rbd, nivel, vacantes_disponibles),
    by = c("rbd_asignado" = "rbd", "nivel_asignado" = "nivel")
  ) %>%
  filter(!is.na(vacantes_disponibles)) %>%
  filter(n_asignados > vacantes_disponibles)

inc_sobreasignacion <- asignaciones_por_cupo %>%
  crear_inconsistencia(
    tipo_error = "Sobreasignación respecto a vacantes disponibles",
    severidad = "Crítica",
    tabla_origen = "asignaciones",
    id_registro = paste(rbd_asignado, nivel_asignado, sep = "_"),
    detalle = paste0(
      "Se registran ", n_asignados,
      " asignaciones para ", vacantes_disponibles,
      " vacantes disponibles."
    )
  )

# -----------------------------
# 4) Consolidar inconsistencias
# -----------------------------
inconsistencias <- dplyr::bind_rows(
  inc_est_id_duplicado,
  inc_est_run_duplicado,
  inc_est_comuna_faltante,
  inc_est_edad_nivel,
  inc_vacantes_negativas,
  inc_vacantes_total_inconsistente,
  inc_post_preferencia,
  inc_post_rbd_inexistente,
  inc_post_estudiante_inexistente,
  inc_post_duplicada,
  inc_asig_multiasignado,
  inc_asig_rbd_inexistente,
  inc_asig_sin_post_valida,
  inc_lista_asignado,
  inc_lista_rbd_inexistente,
  inc_sobreasignacion
) %>%
  mutate(id_error = row_number()) %>%
  select(id_error, everything())

resumen_validaciones <- inconsistencias %>%
  count(severidad, tipo_error, tabla_origen, sort = TRUE, name = "cantidad")

metricas_calidad <- tibble::tibble(
  total_estudiantes = nrow(estudiantes),
  total_postulaciones = nrow(postulaciones),
  total_asignaciones = nrow(asignaciones),
  total_lista_espera = nrow(lista_espera),
  total_inconsistencias = nrow(inconsistencias),
  registros_evaluados = nrow(estudiantes) + nrow(postulaciones) + nrow(asignaciones) + nrow(lista_espera) + nrow(vacantes),
  tasa_inconsistencias = total_inconsistencias / registros_evaluados
)

# -----------------------------
# 5) Guardar salidas
# -----------------------------
readr::write_csv(inconsistencias, here::here("data", "processed", "inconsistencias.csv"))
readr::write_csv(resumen_validaciones, here::here("data", "processed", "resumen_validaciones.csv"))
readr::write_csv(metricas_calidad, here::here("data", "processed", "metricas_calidad.csv"))

message("Validaciones ejecutadas correctamente.")
print(resumen_validaciones)
