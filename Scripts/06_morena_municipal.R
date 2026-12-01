################################################################################
###     06. ¿GANÓ MORENA LA ELECCIÓN DE AYUNTAMIENTO? 2018, 2021 Y 2024      ###
###   FUENTE: ERIC MAGAR, REPOSITORIO elecRetrns (aymu1970-on.coalAgg.csv)   ###
################################################################################

# ¿Qué hace este script?
#   1. Descarga la versión de GitHub de aymu1970-on.coalAgg.csv (una fila por elección
#      municipal, con los votos de cada coalición ya sumados).
#   2. Se queda con las elecciones de 2018, 2021 y 2024 y quita duplicados.
#   3. Crea la dummy gana_morena (1 si ganó Morena o una coalición que la incluía).
#   4. Guarda el margen de victoria y un margen "con signo" para Morena.
#   5. Lo une con la lista completa de municipios (2,478) para que se vea quién no
#      tuvo elección.
#   6. Compara con cifras de referencia y guarda los resultados.
#
# REF-R01 ¿Por qué la versión de GitHub y no la copia local del repositorio?
#   La copia local (julio de 2026) tiene 12 municipios de Guerrero 2018 con la
#   coalición pt-morena-pes como ganadora cuando en realidad ganaron otros partidos
#   (PRI, PT, PAN-PRD...). Con la copia local salen 357 victorias de Morena en 2018;
#   con la de GitHub, 345, que es la cifra correcta.
#
# Advertencias sobre los datos:
#   - No todos los estados votan cada año (es su calendario, no un error):
#       2018: sin elección en Aguascalientes, Baja California, Durango, Hidalgo,
#             Nayarit y Tlaxcala; Veracruz solo tiene 3 extraordinarias.
#       2021: sin elección en Durango.
#       2024: sin elección en Durango y Veracruz (votaron en 2025).
#     Esos municipios quedan con NA.
#   - Oaxaca: solo están los ~152-154 municipios que eligen por partidos políticos. Los
#     de usos y costumbres no aparecen (quedan con NA).
#   - mg = 1 significa que hubo un solo candidato.
#   - Los municipios nuevos aparecen con status "new" y no tienen elecciones previas.


################################################################################
###                         PAQUETES Y CONFIGURACIÓN                         ###
################################################################################

if (!requireNamespace('pacman', quietly = TRUE)) install.packages('pacman')
pacman::p_load(dplyr, tidyr, stringr, purrr, here)
here::i_am('Scripts/06_morena_municipal.R')

url_github    <- "https://raw.githubusercontent.com/emagar/elecRetrns/master/data/aymu1970-on.coalAgg.csv"
archivo_local <- here("Raw_Data", "datos_electoral", "magar", "aymu1970-on.coalAgg.csv")   # copia que se guarda en Raw_Data
anios         <- c(2018, 2021, 2024)


################################################################################
###                            DESCARGA Y LECTURA                            ###
################################################################################

# Se descarga una sola vez. Si quieres actualizarla, borra el archivo y vuelve a correr.
if (!file.exists(archivo_local)) {
  download.file(url_github, archivo_local, mode = "wb")
}

# Revisión de seguridad: que no tenga marcadores de conflicto de git ("<<<<<<<").
lineas <- readLines(archivo_local, warn = FALSE, encoding = "UTF-8")
if (any(str_detect(lineas, fixed("<<<<<<<")))) {
  stop("El archivo tiene marcadores de conflicto (<<<<<<<). Bórralo y descárgalo de nuevo.")
}

# Leemos todo como texto y luego convertimos lo numérico. Así no perdemos nada.
ay <- read.csv(archivo_local, colClasses = "character", encoding = "UTF-8")


################################################################################
###                     FILTRAR AÑOS Y QUITAR DUPLICADOS                     ###
################################################################################

# REF-R02 Algunos municipios tienen dos filas el mismo año: por ejemplo, una elección anulada
# (cancelled) y su extraordinaria (extra). Nos quedamos con la que valió:
#   prioridad 1: ok, new           (elección ordinaria)
#   prioridad 2: extra, new--extra (extraordinaria)
#   prioridad 3: cualquier otro status que no esté en la lista de descarte
# Y descartamos las que no tuvieron una elección válida: cancelled, appointed
# (presidente municipal designado) y new--cancelled.
descartar <- c("cancelled", "appointed", "new--cancelled")

ay_anios <- ay |>
  mutate(yr = as.integer(yr)) |>
  filter(yr %in% anios, !status %in% descartar) |>
  mutate(prioridad = case_when(status %in% c("ok", "new") ~ 1,
                               status %in% c("extra", "new--extra") ~ 2,
                               TRUE ~ 3)) |>
  arrange(inegi, yr, prioridad) |>
  distinct(inegi, yr, .keep_all = TRUE)      # se queda con la de mayor prioridad

# Revisión: ¿quedó algún duplicado? (debe ser 0)
cat("Duplicados municipio-año:", sum(duplicated(ay_anios[, c("inegi", "yr")])), "\n")
# ¿Qué status quedaron?
print(table(ay_anios$status, ay_anios$yr))


################################################################################
###                  DUMMY DE VICTORIA DE MORENA Y MÁRGENES                  ###
################################################################################

# Columnas de votos (v01..v23) y de etiquetas (l01..l23). Están ordenadas de mayor a
# menor votación: l01 es el ganador, l02 el segundo lugar, etc.
cols_v <- names(ay_anios)[str_detect(names(ay_anios), "^v\\d{2}$")]
cols_l <- str_replace(cols_v, "^v", "l")

ay_anios <- ay_anios |>
  mutate(across(c(all_of(cols_v), efec, mg), ~ suppressWarnings(as.numeric(.x))))

# Posición de la candidatura de Morena: la primera etiqueta lXX que contiene "morena".
# Si Morena no compitió, queda NA.
etiquetas <- as.matrix(ay_anios[, cols_l])
votos     <- as.matrix(ay_anios[, cols_v])
pos_morena <- apply(etiquetas, 1, function(x) {
  p <- which(str_detect(x, "morena"))
  if (length(p) == 0) NA_integer_ else p[1]
})
votos_morena <- votos[cbind(seq_len(nrow(votos)), ifelse(is.na(pos_morena), 1, pos_morena))]
votos_morena[is.na(pos_morena)] <- NA

elecciones <- ay_anios |>
  mutate(
    CVE_MUN = sprintf("%05d", as.integer(inegi)),   # clave INEGI de 5 dígitos, como texto
    anio    = yr,
    # REF-R03 Dummy: 1 si el ganador (win) incluye a Morena, sola o en coalición.
    gana_morena = as.integer(str_detect(win, "morena")),
    # ¿Morena compitió (sola o en coalición)?
    compitio_morena = as.integer(!is.na(pos_morena)),
    lugar_morena    = pos_morena,
    # Margen de victoria del ganador, en escala 0-1 (ya viene calculado).
    mg = mg,
    # REF-R04 Margen con signo para Morena:
    #   positivo si ganó (= mg, su ventaja sobre el segundo lugar),
    #   negativo si perdió (= (votos de Morena − votos del ganador) / votación efectiva),
    #   NA si no compitió.
    margen_morena = case_when(gana_morena == 1 ~ mg,
                              compitio_morena == 1 ~ (votos_morena - v01) / efec,
                              TRUE ~ NA_real_)
  ) |>
  select(CVE_MUN, anio, emm, status, ganador = win, gana_morena, compitio_morena,
         lugar_morena, mg, margen_morena)


################################################################################
###                  VALIDACIÓN CONTRA CIFRAS DE REFERENCIA                  ###
################################################################################

# REF-R05 Cifras de la versión de GitHub (24-nov-2026) con estas mismas reglas.
referencia <- tibble(anio = anios,
                     ref_municipios = c(1608, 1903, 1800),
                     ref_gana_morena = c(345, 490, 739),
                     ref_mediana_mg = c(0.104, 0.099, 0.111))

validacion <- elecciones |>
  group_by(anio) |>
  # Ojo: dentro de summarise() cada resultado reemplaza a la columna del mismo nombre,
  # por eso la mediana va ANTES que la suma y la suma se llama distinto.
  summarise(municipios = n(),
            mediana_mg = round(median(mg[gana_morena == 1]), 3),
            n_gana_morena = sum(gana_morena)) |>
  left_join(referencia, by = "anio")
print(validacion)
# Si municipios o n_gana_morena no coinciden con ref_*, revisa duplicados o vuelve a
# descargar el archivo antes de seguir.


################################################################################
###                 UNIR CON LA LISTA COMPLETA DE MUNICIPIOS                 ###
################################################################################

# REF-R06 Usamos los 2,469 municipios de CONAPO 2020 (clean_base_marginacion, el universo del
# proyecto) para que la base tenga a todos, con NA donde no hubo elección.
# Antes: los 2,478 de indicadores_marginacion_2025.csv, que salía de un script que quedó
# fuera del proyecto. Los 2,469 están todos en esa lista; solo salen 9 municipios creados
# después de 2020, que la base maestra no usa (cambio de integración, 29-nov).
municipios <- read.csv(here("Clean_Data", "clean_base_marginacion.csv"), encoding = "UTF-8",
                       colClasses = c(CVE_ENT = "character", CVE_MUN = "character")) |>
  select(CVE_MUN, NOM_MUN)

# ¿Hay elecciones con claves que no están en la lista? (debería ser 0)
cat("Claves de elección fuera de la lista INEGI:",
    length(setdiff(elecciones$CVE_MUN, municipios$CVE_MUN)), "\n")

morena_largo <- municipios |>
  crossing(anio = anios) |>                           # todos los municipios x años
  left_join(elecciones, by = c("CVE_MUN", "anio")) |>
  mutate(hubo_eleccion = as.integer(!is.na(emm)), .after = anio) |>
  arrange(CVE_MUN, anio)

# Resumen: cuántos municipios tienen elección y cuántos quedan NA, por año.
morena_largo |>
  group_by(anio) |>
  summarise(con_eleccion = sum(hubo_eleccion),
            sin_eleccion = sum(hubo_eleccion == 0),
            pct_gana_morena = round(100 * mean(gana_morena, na.rm = TRUE), 1),
            n_gana_morena = sum(gana_morena, na.rm = TRUE)) |>
  print()


################################################################################
###                         GUARDAMOS LOS RESULTADOS                         ###
################################################################################

# Formato largo: una fila por municipio y año.
write.csv(morena_largo, here("Clean_Data", "morena_ayuntamientos_2018_2024_largo.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

# Formato ancho: una columna por variable y año (gana_morena_2018, mg_2018, ...).
morena_ancho <- morena_largo |>
  select(CVE_MUN, NOM_MUN, anio, gana_morena, mg, margen_morena) |>
  pivot_wider(names_from = anio, values_from = c(gana_morena, mg, margen_morena))
write.csv(morena_ancho, here("Clean_Data", "morena_ayuntamientos_2018_2024_ancho.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

message("Listo: morena_ayuntamientos_2018_2024_largo.csv y _ancho.csv")
