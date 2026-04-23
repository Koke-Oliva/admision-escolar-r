# ============================================================
# 01_simular_datos.R
# Proyecto: Validación, monitoreo e indicadores del proceso
#           de admisión escolar en R
# Autor: Jorge Auad Oliva
# Objetivo: simular datos plausibles del proceso de admisión
#           escolar e inyectar algunas inconsistencias controladas
# ============================================================

source(here::here("R", "00_paquetes.R"))

set.seed(123)

# -----------------------------
# 1) Parámetros generales
# -----------------------------
n_estudiantes <- 2000
n_establecimientos <- 120
niveles <- c("Prekinder", "Kinder", "1B", "2B", "3B")
regiones <- c("Metropolitana", "Biobío", "Valparaíso")
comunas <- tibble::tribble(
  ~region,            ~comuna,
  "Metropolitana",   "Santiago",
  "Metropolitana",   "Maipú",
  "Metropolitana",   "Puente Alto",
  "Metropolitana",   "La Florida",
  "Biobío",          "Concepción",
  "Biobío",          "Talcahuano",
  "Biobío",          "San Pedro de la Paz",
  "Biobío",          "Coronel",
  "Valparaíso",      "Valparaíso",
  "Valparaíso",      "Viña del Mar",
  "Valparaíso",      "Quilpué",
  "Valparaíso",      "Villa Alemana"
)

dependencias <- c("Municipal", "SLEP", "Particular subvencionado", "Particular pagado")
prioridades <- c("Alta", "Media", "Baja")

# -----------------------------
# 2) Funciones auxiliares
# -----------------------------
generar_run <- function(n) {
  cuerpo <- sample(7000000:26000000, n, replace = FALSE)
  dv <- sample(c(0:9, "K"), n, replace = TRUE)
  paste0(cuerpo, "-", dv)
}

asignar_edad_por_nivel <- function(nivel) {
  dplyr::case_when(
    nivel == "Prekinder" ~ sample(4:5, 1),
    nivel == "Kinder"    ~ sample(5:6, 1),
    nivel == "1B"        ~ sample(6:7, 1),
    nivel == "2B"        ~ sample(7:8, 1),
    nivel == "3B"        ~ sample(8:9, 1),
    TRUE ~ sample(4:9, 1)
  )
}

# -----------------------------
# 3) Establecimientos
# -----------------------------
establecimientos <- tibble(
  rbd = sample(10000:99999, n_establecimientos, replace = FALSE),
  nombre_establecimiento = paste("Establecimiento", 1:n_establecimientos),
  dependencia = sample(dependencias, n_establecimientos, replace = TRUE,
                       prob = c(0.30, 0.20, 0.40, 0.10)),
  zona = sample(c("Urbana", "Rural"), n_establecimientos, replace = TRUE,
                prob = c(0.8, 0.2)),
  capacidad_total = sample(seq(150, 900, by = 10), n_establecimientos, replace = TRUE)
) %>%
  bind_cols(
    comunas %>%
      slice_sample(n = n_establecimientos, replace = TRUE)
  ) %>%
  mutate(
    nivel_ofrece = sample(niveles, n_establecimientos, replace = TRUE)
  ) %>%
  select(rbd, nombre_establecimiento, dependencia, region, comuna, zona,
         nivel_ofrece, capacidad_total)

# -----------------------------
# 4) Vacantes por establecimiento y nivel
# -----------------------------
vacantes <- expand_grid(
  rbd = establecimientos$rbd,
  nivel = niveles
) %>%
  mutate(
    vacantes_disponibles = sample(10:80, n(), replace = TRUE),
    vacantes_reservadas_pie = sample(0:10, n(), replace = TRUE),
    vacantes_totales = vacantes_disponibles + vacantes_reservadas_pie
  )

# Inyectar inconsistencias controladas
set.seed(124)
idx_vacantes_negativas <- sample(1:nrow(vacantes), 4)
vacantes$vacantes_disponibles[idx_vacantes_negativas] <- c(-2, -1, -3, -4)
vacantes$vacantes_totales[idx_vacantes_negativas] <- vacantes$vacantes_disponibles[idx_vacantes_negativas] + vacantes$vacantes_reservadas_pie[idx_vacantes_negativas]

# -----------------------------
# 5) Estudiantes
# -----------------------------
nivel_postula_vec <- sample(niveles, n_estudiantes, replace = TRUE,
                            prob = c(0.16, 0.18, 0.24, 0.22, 0.20))

edad_vec <- purrr::map_int(nivel_postula_vec, asignar_edad_por_nivel)

estudiantes <- tibble(
  id_estudiante = 1:n_estudiantes,
  run = generar_run(n_estudiantes),
  sexo = sample(c("F", "M"), n_estudiantes, replace = TRUE),
  edad = edad_vec,
  nivel_postula = nivel_postula_vec,
  prioridad_social = sample(prioridades, n_estudiantes, replace = TRUE,
                            prob = c(0.25, 0.45, 0.30)),
  hermano_en_establecimiento = sample(c("Sí", "No"), n_estudiantes, replace = TRUE,
                                      prob = c(0.18, 0.82)),
  necesidades_educativas = sample(c("Sí", "No"), n_estudiantes, replace = TRUE,
                                  prob = c(0.12, 0.88))
) %>%
  bind_cols(
    comunas %>%
      slice_sample(n = n_estudiantes, replace = TRUE)
  ) %>%
  mutate(
    fecha_nacimiento = lubridate::today() - lubridate::years(edad) - sample(0:364, n(), replace = TRUE)
  ) %>%
  select(id_estudiante, run, sexo, fecha_nacimiento, edad, region, comuna,
         nivel_postula, prioridad_social, hermano_en_establecimiento,
         necesidades_educativas)

# Inyectar inconsistencias en estudiantes
set.seed(125)
idx_edades_invalidas <- sample(1:nrow(estudiantes), 6)
estudiantes$edad[idx_edades_invalidas] <- c(2, 3, 12, 13, 15, 16)

idx_comuna_na <- sample(setdiff(1:nrow(estudiantes), idx_edades_invalidas), 8)
estudiantes$comuna[idx_comuna_na] <- NA

estudiantes_duplicados <- estudiantes %>%
  slice(sample(1:n(), 3))

estudiantes <- bind_rows(estudiantes, estudiantes_duplicados)

# -----------------------------
# 6) Postulaciones
# Cada estudiante postula a 1-3 opciones
# -----------------------------
set.seed(126)
postulaciones_lista <- purrr::map(1:n_estudiantes, function(i) {

  estudiante_i <- estudiantes %>%
    filter(id_estudiante == i) %>%
    slice(1)

  n_pref <- sample(1:3, 1, prob = c(0.15, 0.35, 0.50))

  candidatos <- establecimientos %>%
    filter(region == estudiante_i$region)

  if (nrow(candidatos) < n_pref) {
    candidatos <- establecimientos
  }

  seleccionados <- candidatos %>%
    slice_sample(n = n_pref, replace = FALSE)

  tibble(
    id_estudiante = i,
    preferencia = 1:n_pref,
    rbd_postulado = seleccionados$rbd,
    nivel_postula = estudiante_i$nivel_postula,
    fecha_postulacion = sample(seq(as.Date("2026-07-15"), as.Date("2026-08-15"), by = "day"),
                               n_pref, replace = TRUE),
    estado_postulacion = sample(c("Válida", "Observada", "Rechazada"),
                                n_pref, replace = TRUE,
                                prob = c(0.85, 0.10, 0.05))
  )
})

postulaciones <- bind_rows(postulaciones_lista) %>%
  mutate(id_postulacion = row_number()) %>%
  select(id_postulacion, everything())

# Inyectar postulaciones duplicadas y RBD inválidos
set.seed(127)
postulaciones_duplicadas <- postulaciones %>%
  slice(sample(1:n(), 10))

postulaciones <- bind_rows(postulaciones, postulaciones_duplicadas)

idx_rbd_invalidos <- sample(1:nrow(postulaciones), 12)
postulaciones$rbd_postulado[idx_rbd_invalidos] <- sample(c(999999, 888888, 777777), 12, replace = TRUE)

# -----------------------------
# 7) Asignaciones
# Heurística simple: asignar a parte de postulaciones válidas
# -----------------------------
postulaciones_validas <- postulaciones %>%
  filter(estado_postulacion == "Válida") %>%
  group_by(id_estudiante) %>%
  slice_min(preferencia, n = 1, with_ties = FALSE) %>%
  ungroup()

n_asignados <- round(0.78 * n_distinct(postulaciones_validas$id_estudiante))
ids_asignados <- sample(unique(postulaciones_validas$id_estudiante), n_asignados)

asignaciones <- postulaciones_validas %>%
  filter(id_estudiante %in% ids_asignados) %>%
  transmute(
    id_estudiante,
    rbd_asignado = rbd_postulado,
    nivel_asignado = nivel_postula,
    estado_asignacion = "Asignado",
    prioridad_aplicada = sample(prioridades, n(), replace = TRUE,
                                prob = c(0.30, 0.40, 0.30)),
    puntaje_orden = round(runif(n(), min = 0.50, max = 1.00), 3),
    fecha_resultado = as.Date("2026-08-25")
  )

# Inyectar asignaciones duplicadas para generar inconsistencia
set.seed(128)
asignaciones_inconsistentes <- asignaciones %>%
  slice(sample(1:n(), 5)) %>%
  mutate(
    rbd_asignado = sample(establecimientos$rbd, n(), replace = TRUE)
  )

asignaciones <- bind_rows(asignaciones, asignaciones_inconsistentes)

# -----------------------------
# 8) Lista de espera
# -----------------------------
ids_no_asignados <- setdiff(unique(postulaciones$id_estudiante), unique(asignaciones$id_estudiante))

lista_espera <- postulaciones %>%
  filter(id_estudiante %in% ids_no_asignados) %>%
  group_by(id_estudiante) %>%
  slice_min(preferencia, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    id_estudiante,
    rbd_lista = rbd_postulado,
    nivel = nivel_postula,
    posicion_lista = sample(1:80, n(), replace = TRUE),
    fecha_actualizacion = as.Date("2026-08-26")
  )

# Inyectar inconsistencia: estudiante asignado también en lista de espera
set.seed(129)
ids_asignados_para_lista <- sample(unique(asignaciones$id_estudiante), 5)
lista_extra <- postulaciones %>%
  filter(id_estudiante %in% ids_asignados_para_lista) %>%
  group_by(id_estudiante) %>%
  slice_min(preferencia, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    id_estudiante,
    rbd_lista = rbd_postulado,
    nivel = nivel_postula,
    posicion_lista = sample(1:20, n(), replace = TRUE),
    fecha_actualizacion = as.Date("2026-08-26")
  )

lista_espera <- bind_rows(lista_espera, lista_extra)

# -----------------------------
# 9) Guardar archivos
# -----------------------------
readr::write_csv(estudiantes, here::here("data", "raw", "estudiantes.csv"))
readr::write_csv(establecimientos, here::here("data", "raw", "establecimientos.csv"))
readr::write_csv(vacantes, here::here("data", "raw", "vacantes.csv"))
readr::write_csv(postulaciones, here::here("data", "raw", "postulaciones.csv"))
readr::write_csv(asignaciones, here::here("data", "raw", "asignaciones.csv"))
readr::write_csv(lista_espera, here::here("data", "raw", "lista_espera.csv"))

message("Datos simulados guardados correctamente en data/raw/.")

# -----------------------------
# 10) Resumen rápido
# -----------------------------
cat("\nResumen de tablas generadas:\n")
cat("- estudiantes:", nrow(estudiantes), "filas\n")
cat("- establecimientos:", nrow(establecimientos), "filas\n")
cat("- vacantes:", nrow(vacantes), "filas\n")
cat("- postulaciones:", nrow(postulaciones), "filas\n")
cat("- asignaciones:", nrow(asignaciones), "filas\n")
cat("- lista_espera:", nrow(lista_espera), "filas\n")
