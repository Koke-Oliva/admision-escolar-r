# ============================================================
# 02_cargar_y_limpiar.R
# Proyecto: Validación, monitoreo e indicadores del proceso
#           de admisión escolar en R
# Autor: Jorge Auad Oliva
# Objetivo: cargar archivos crudos, homologar estructura y
#           guardar versiones limpias para análisis posterior
# ============================================================

source(here::here("R", "00_paquetes.R"))

# -----------------------------
# 1) Crear carpetas necesarias
# -----------------------------
carpetas <- c(
  here::here("data", "raw"),
  here::here("data", "processed"),
  here::here("output", "tablas"),
  here::here("output", "graficos")
)

purrr::walk(carpetas, ~ dir.create(.x, recursive = TRUE, showWarnings = FALSE))

# -----------------------------
# 2) Función auxiliar de lectura
# -----------------------------
leer_csv_seguro <- function(ruta) {
  if (!file.exists(ruta)) {
    stop(glue::glue("No existe el archivo: {ruta}"))
  }

  readr::read_csv(ruta, show_col_types = FALSE) %>%
    janitor::clean_names()
}

# -----------------------------
# 3) Cargar datos crudos
# -----------------------------
estudiantes <- leer_csv_seguro(here::here("data", "raw", "estudiantes.csv"))
establecimientos <- leer_csv_seguro(here::here("data", "raw", "establecimientos.csv"))
vacantes <- leer_csv_seguro(here::here("data", "raw", "vacantes.csv"))
postulaciones <- leer_csv_seguro(here::here("data", "raw", "postulaciones.csv"))
asignaciones <- leer_csv_seguro(here::here("data", "raw", "asignaciones.csv"))
lista_espera <- leer_csv_seguro(here::here("data", "raw", "lista_espera.csv"))

# -----------------------------
# 4) Homologación y limpieza básica
# -----------------------------
texto_a_titulo <- function(x) {
  x %>%
    stringr::str_trim() %>%
    stringr::str_squish() %>%
    stringr::str_to_title(locale = "es")
}

estudiantes_limpios <- estudiantes %>%
  mutate(
    run = stringr::str_trim(run),
    sexo = stringr::str_to_upper(sexo),
    region = texto_a_titulo(region),
    comuna = texto_a_titulo(comuna),
    nivel_postula = texto_a_titulo(nivel_postula),
    prioridad_social = texto_a_titulo(prioridad_social),
    hermano_en_establecimiento = texto_a_titulo(hermano_en_establecimiento),
    necesidades_educativas = texto_a_titulo(necesidades_educativas),
    fecha_nacimiento = as.Date(fecha_nacimiento)
  )

establecimientos_limpios <- establecimientos %>%
  mutate(
    nombre_establecimiento = stringr::str_squish(nombre_establecimiento),
    dependencia = texto_a_titulo(dependencia),
    region = texto_a_titulo(region),
    comuna = texto_a_titulo(comuna),
    zona = texto_a_titulo(zona),
    nivel_ofrece = texto_a_titulo(nivel_ofrece)
  )

vacantes_limpias <- vacantes %>%
  mutate(
    nivel = texto_a_titulo(nivel),
    across(c(vacantes_disponibles, vacantes_reservadas_pie, vacantes_totales), as.integer)
  )

postulaciones_limpias <- postulaciones %>%
  mutate(
    nivel_postula = texto_a_titulo(nivel_postula),
    estado_postulacion = texto_a_titulo(estado_postulacion),
    fecha_postulacion = as.Date(fecha_postulacion)
  )

asignaciones_limpias <- asignaciones %>%
  mutate(
    nivel_asignado = texto_a_titulo(nivel_asignado),
    estado_asignacion = texto_a_titulo(estado_asignacion),
    prioridad_aplicada = texto_a_titulo(prioridad_aplicada),
    fecha_resultado = as.Date(fecha_resultado)
  )

lista_espera_limpia <- lista_espera %>%
  mutate(
    nivel = texto_a_titulo(nivel),
    fecha_actualizacion = as.Date(fecha_actualizacion)
  )

# -----------------------------
# 5) Resumen rápido de carga
# -----------------------------
resumen_carga <- tibble::tibble(
  tabla = c(
    "estudiantes_limpios",
    "establecimientos_limpios",
    "vacantes_limpias",
    "postulaciones_limpias",
    "asignaciones_limpias",
    "lista_espera_limpia"
  ),
  filas = c(
    nrow(estudiantes_limpios),
    nrow(establecimientos_limpios),
    nrow(vacantes_limpias),
    nrow(postulaciones_limpias),
    nrow(asignaciones_limpias),
    nrow(lista_espera_limpia)
  ),
  columnas = c(
    ncol(estudiantes_limpios),
    ncol(establecimientos_limpios),
    ncol(vacantes_limpias),
    ncol(postulaciones_limpias),
    ncol(asignaciones_limpias),
    ncol(lista_espera_limpia)
  )
)

# -----------------------------
# 6) Guardar versiones procesadas
# -----------------------------
readr::write_csv(estudiantes_limpios, here::here("data", "processed", "estudiantes_limpios.csv"))
readr::write_csv(establecimientos_limpios, here::here("data", "processed", "establecimientos_limpios.csv"))
readr::write_csv(vacantes_limpias, here::here("data", "processed", "vacantes_limpias.csv"))
readr::write_csv(postulaciones_limpias, here::here("data", "processed", "postulaciones_limpias.csv"))
readr::write_csv(asignaciones_limpias, here::here("data", "processed", "asignaciones_limpias.csv"))
readr::write_csv(lista_espera_limpia, here::here("data", "processed", "lista_espera_limpia.csv"))
readr::write_csv(resumen_carga, here::here("data", "processed", "resumen_carga.csv"))

message("Carga y limpieza básica completadas correctamente.")
print(resumen_carga)
