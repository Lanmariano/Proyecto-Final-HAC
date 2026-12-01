################################################################################
###   07. ¿MORENA EN EL PODER EN 2021T2? ALCALDE Y GOBERNADOR EN FUNCIONES   ###
################################################################################

# Reglas acordadas (24-nov-2026):
#   - REF-R16 "Morena en el poder" = el alcalde EN FUNCIONES en 2021T2 (antes de la expansión),
#     no el ganador de junio de 2021 (que tomó posesión después).
#   - En la práctica: la última elección de ayuntamiento celebrada antes del 1 de junio
#     de 2021. Depende del calendario de cada estado (Hidalgo votó en 2020, Durango y
#     Aguascalientes en 2019, Veracruz y Nayarit en 2017, Tlaxcala en 2016...).
#   - Si hubo extraordinaria antes de esa fecha, cuenta la extraordinaria, no la anulada.
#   - REF-R17 Coaliciones: cuenta como Morena si la etiqueta del ganador incluye "morena".
#     Robustez: (a) Morena sola; (b) Morena o sus aliados (PT, PVEM), aunque fueran solos.
#   - REF-R18 NA (no FALSO): usos y costumbres (no aparecen en la base), concejos designados,
#     elecciones anuladas sin extraordinaria.
#   - REF-R19 Robustez: gobernador en funciones en 2021T2 (la última elección de gobernador antes
#     del 1 de junio de 2021). En 2021 cambiaron 15 gubernaturas, pero los nuevos
#     tomaron posesión después de 2021T2.
#   - Fuente: versión de GitHub de elecRetrns (Magar). La copia local de Rodrigo tiene
#     12 municipios de Guerrero 2018 mal codificados.
#
# PENDIENTE: verificar con el calendario oficial de cada estado la fecha de toma de
# posesión. La tabla por estado que produce este script trae la fecha de la elección del
# alcalde en funciones; la toma de posesión hay que llenarla a mano.
#
# REF-R20 Limitación: se usa el partido que GANÓ la elección. Si el alcalde o gobernador cambió
# de partido, pidió licencia o fue sustituido (por ejemplo, gobernadores interinos), no
# se refleja.

################################################################################
###                             PAQUETES Y RUTAS                             ###
################################################################################

if (!requireNamespace('pacman', quietly = TRUE)) install.packages('pacman')
pacman::p_load(dplyr, tidyr, stringr, here)
here::i_am('Scripts/07_morena_poder_2021T2.R')

fecha_corte  <- 20210601   # elecciones ANTES de esta fecha (aaaammdd)
fecha_minima <- 20160101   # y no anteriores a esta: el periodo más largo en funciones
                           # en 2021T2 es el de Tlaxcala (electo en junio de 2016). Sin
                           # este límite, municipios que pasaron a usos y costumbres
                           # (sobre todo en Oaxaca) tomarían elecciones de los años 90.

url_ay  <- "https://raw.githubusercontent.com/emagar/elecRetrns/master/data/aymu1970-on.coalAgg.csv"
url_gob <- "https://raw.githubusercontent.com/emagar/elecRetrns/master/data/goed1961-on.csv"
archivo_ay  <- here("Raw_Data", "datos_electoral", "magar", "aymu1970-on.coalAgg.csv")
archivo_gob <- here("Raw_Data", "datos_electoral", "magar", "goed1961-on_github.csv")
if (!file.exists(archivo_ay))  download.file(url_ay,  archivo_ay,  mode = "wb")
if (!file.exists(archivo_gob)) download.file(url_gob, archivo_gob, mode = "wb")

universo <- read.csv(here("Clean_Data", "clean_base_marginacion.csv"), encoding = "UTF-8",
                     colClasses = c(CVE_MUN = "character")) |>
  select(CVE_MUN)


################################################################################
###           FUNCIÓN: ¿LA ETIQUETA DEL GANADOR INCLUYE A MORENA?            ###
################################################################################

# Las etiquetas unen partidos con guion: "pt-morena-pes", "pvem-pt-morena", "morena"...
# Partimos la etiqueta en partidos y revisamos cada uno, para no confundir "pt" con
# otra cosa que contenga esas letras.
partidos_de <- function(etiqueta) str_split(etiqueta, "-")

morena_coalicion <- function(etiqueta) {
  map_lgl_simple(partidos_de(etiqueta), function(p) "morena" %in% p)
}
morena_sola <- function(etiqueta) {
  map_lgl_simple(partidos_de(etiqueta), function(p) identical(p, "morena"))
}
morena_o_aliados <- function(etiqueta) {
  map_lgl_simple(partidos_de(etiqueta), function(p) any(c("morena", "pt", "pvem") %in% p))
}
# Versión simple de purrr::map_lgl con sapply (devuelve NA si la etiqueta es NA).
map_lgl_simple <- function(lista, f) {
  vapply(lista, function(p) if (all(is.na(p))) NA else f(p), logical(1))
}


################################################################################
###                      ALCALDE EN FUNCIONES EN 2021T2                      ###
################################################################################

ay <- read.csv(archivo_ay, colClasses = "character", encoding = "UTF-8") |>
  mutate(date = as.numeric(date),
         CVE_MUN = sprintf("%05d", as.integer(inegi)))

# Última elección (de cualquier tipo) antes del corte. Si es una anulada o designación,
# el municipio queda NA (concejo o sin alcalde electo).
# Si en la misma fecha hay dos filas, preferimos la válida.
descartar <- c("cancelled", "appointed", "new--cancelled")

alcalde <- ay |>
  filter(date < fecha_corte, date >= fecha_minima) |>
  mutate(valida = !status %in% descartar) |>
  arrange(CVE_MUN, desc(date), desc(valida)) |>
  distinct(CVE_MUN, .keep_all = TRUE) |>
  transmute(CVE_MUN,
            alc_fecha_eleccion = date,
            alc_status = status,
            alc_ganador = ifelse(valida, win, NA),
            alc_motivo_na = ifelse(valida, NA, paste("Última elección:", status)))

alcalde <- alcalde |>
  mutate(morena_alcalde         = as.integer(morena_coalicion(alc_ganador)),
         morena_alcalde_sola    = as.integer(morena_sola(alc_ganador)),
         morena_alcalde_aliados = as.integer(morena_o_aliados(alc_ganador)))


################################################################################
###                    GOBERNADOR EN FUNCIONES EN 2021T2                     ###
################################################################################

meses <- c(ene = 1, feb = 2, mar = 3, abr = 4, may = 5, jun = 6, jul = 7, ago = 8,
           sep = 9, oct = 10, nov = 11, dic = 12)

gob <- read.csv(archivo_gob, colClasses = "character", encoding = "UTF-8") |>
  mutate(date = as.numeric(yr) * 10000 + meses[str_to_lower(mo)] * 100 + as.numeric(dy)) |>
  filter(date < fecha_corte) |>
  arrange(edon, desc(date)) |>
  distinct(edon, .keep_all = TRUE) |>
  transmute(CVE_ENT = sprintf("%02d", as.integer(edon)),
            gob_fecha_eleccion = date,
            gob_ganador = win,
            morena_gobernador = as.integer(morena_coalicion(win)))


################################################################################
###                             UNIR AL UNIVERSO                             ###
################################################################################

poder <- universo |>
  left_join(alcalde, by = "CVE_MUN") |>
  mutate(CVE_ENT = str_sub(CVE_MUN, 1, 2),
         alc_motivo_na = case_when(
           !is.na(alc_motivo_na) ~ alc_motivo_na,
           is.na(alc_fecha_eleccion) & CVE_ENT == "20" ~ "Sin elección por partidos desde 2016 (usos y costumbres)",
           is.na(alc_fecha_eleccion) ~ "Sin elección en la base entre 2016 y el corte",
           TRUE ~ NA_character_)) |>
  left_join(gob, by = "CVE_ENT") |>
  select(-CVE_ENT)

stopifnot(nrow(poder) == 2469, !any(duplicated(poder$CVE_MUN)))


################################################################################
###                                 REVISIÓN                                 ###
################################################################################

cat("Alcalde de Morena (coalición) en 2021T2:\n")
print(table(poder$morena_alcalde, useNA = "ifany"))
cat("\nMotivos de NA:\n")
print(poder |> filter(is.na(morena_alcalde)) |> count(alc_motivo_na))
cat("\nVariantes de robustez:\n")
print(poder |> summarise(coalicion = sum(morena_alcalde, na.rm = TRUE),
                          sola = sum(morena_alcalde_sola, na.rm = TRUE),
                          con_aliados = sum(morena_alcalde_aliados, na.rm = TRUE)))
cat("\nEstados con gobernador de Morena en 2021T2:", sum(gob$morena_gobernador), "\n")

# REF-R21 Tabla por estado: fecha de la elección del alcalde en funciones (la más común) y del
# gobernador. La columna toma_posesion_alcalde se llena a mano con el calendario oficial.
# Valor más frecuente (NA si no hay datos).
moda <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing = TRUE))[1]
}

tabla_estados <- poder |>
  mutate(CVE_ENT = str_sub(CVE_MUN, 1, 2)) |>
  group_by(CVE_ENT) |>
  summarise(municipios = n(),
            con_alcalde_identificado = sum(!is.na(alc_ganador)),
            eleccion_alcalde_mas_comun = moda(alc_fecha_eleccion),
            alcaldes_morena = sum(morena_alcalde, na.rm = TRUE),
            eleccion_gobernador = first(gob_fecha_eleccion),
            gobernador = first(gob_ganador),
            .groups = "drop") |>
  mutate(toma_posesion_alcalde = "VERIFICAR")
print(tabla_estados, n = Inf)


################################################################################
###                         GUARDAMOS LOS RESULTADOS                         ###
################################################################################

write.csv(poder, here("Clean_Data", "morena_poder_2021T2.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tabla_estados, here("Clean_Data", "calendario_alcaldes_2021T2.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: morena_poder_2021T2.csv y calendario_alcaldes_2021T2.csv")
