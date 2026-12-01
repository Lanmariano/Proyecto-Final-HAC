################################################################################
###  10. ¿GOBERNABA MORENA? PANEL POR MUNICIPIO Y TRIMESTRE, 2021T2-2024T1   ###
################################################################################

# Responde a la condición 1 del jurado: medir al alcalde que gobernaba DURANTE la ventana
# (2021T3-2024T1), no solo al de 2021T2.
#
# Para cada municipio y cada trimestre se marca:
#   1  = el alcalde (o el gobernador) en funciones era de Morena
#   0  = era de otro partido
#   NA = no hay alcalde de partido: usos y costumbres, concejo municipal (elección
#        anulada o designación) o municipio sin elección en la base desde 2016.
#
# Reglas:
#   - REF-R34 Se codifica quién gobernaba el ÚLTIMO DÍA del trimestre, igual que la BDIF, que
#     cuenta las sucursales al cierre de cada trimestre.
#   - REF-R35 Un electo gobierna desde su toma de posesión, que la fija la ley de cada estado y
#     es la misma para todos sus municipios (tabla del paso 1).
#   - REF-R36 Elecciones extraordinarias: la fecha exacta de toma no está en la base. Se aproxima
#     con 30 días después de la elección, y nunca antes de la toma ordinaria del estado.
#     Son 29 municipios (columna alc_toma_aproximada = 1).
#   - Morena = la etiqueta del ganador incluye "morena" (en coalición o sola), igual
#     que en 02_morena_poder_2021T2.R. Robustez: Morena sola; Morena o aliados (PT, PVEM).
#   - Se incluye 2021T2 solo como control: debe coincidir con morena_poder_2021T2.csv.
#   - Partido en el trimestre de llegada: para los municipios que recibieron sucursal,
#     el valor del panel en su trimestre de llegada (columna `llegada`, regla de
#     persistencia). Para Bansefi y los "nunca" queda NA.
#
# REF-R37 Fuentes de las fechas de toma de posesión:
#   - Ayuntamientos y gobernadores 2021: Alcaldes de México, "¿Cuándo toman posesión los
#     nuevos gobernadores y presidentes municipales?", 8-jul-2021.
#   - Ayuntamientos de Durango 2022: inicio de funciones el 1-sep-2022 (El Siglo de
#     Torreón; sentencia TEPJF SG-JE-46/2023).
#   - Gobernadores 2022: Hidalgo 5-sep, Durango 15-sep, Quintana Roo 25-sep, Tamaulipas
#     1-oct y Oaxaca 1-dic (La Razón); Aguascalientes 1-oct-2022 (La Jornada, 1-oct-2022).
#   - Gobernadores 2023: Estado de México 16-sep-2023 y Coahuila 1-dic-2023 (Expansión).
#
# Limitaciones: se usa el partido que GANÓ la elección. Licencias, sustituciones,
# interinatos y cambios de partido durante el periodo no se reflejan.
#
# Requiere haber corrido antes:
#   05_sucursales_llegada.R  -> sucursales_llegada.csv
#   02_morena_poder_2021T2.R -> morena_poder_2021T2.csv (y las copias de elecRetrns)

################################################################################
###                             PAQUETES Y RUTAS                             ###
################################################################################

if (!requireNamespace('pacman', quietly = TRUE)) install.packages('pacman')
pacman::p_load(dplyr, tidyr, stringr, writexl, here)
here::i_am('Scripts/10_morena_trimestral.R')

N_UNIVERSO   <- 2469
fecha_minima <- as.Date("2016-01-01")   # igual que en el script 07

archivo_ay  <- here("Raw_Data", "datos_electoral", "magar", "aymu1970-on.coalAgg.csv")
archivo_gob <- here("Raw_Data", "datos_electoral", "magar", "goed1961-on_github.csv")

# Trimestres: nombre y último día. 2021T2 va solo como control.
trimestres <- tibble(
  trimestre = c("2021Q2", "2021Q3", "2021Q4", "2022Q1", "2022Q2", "2022Q3", "2022Q4",
                "2023Q1", "2023Q2", "2023Q3", "2023Q4", "2024Q1"),
  cierre = as.Date(c("2021-06-30", "2021-09-30", "2021-12-31", "2022-03-31",
                     "2022-06-30", "2022-09-30", "2022-12-31", "2023-03-31",
                     "2023-06-30", "2023-09-30", "2023-12-31", "2024-03-31"))) |>
  mutate(columna = paste0("T", str_sub(trimestre, 6, 6), "_", str_sub(trimestre, 1, 4)))
ventana <- trimestres$columna[-1]       # T3_2021 ... T1_2024 (11 trimestres)


################################################################################
###                     CALENDARIO DE TOMAS DE POSESIÓN                      ###
################################################################################

# Ayuntamientos electos el 6 de junio de 2021 (31 estados; Durango e Hidalgo no votaron
# ayuntamientos en 2021).
toma_ay_2021 <- tribble(
  ~CVE_ENT, ~toma_ordinaria,
  "01", "2021-10-15",  "02", "2021-10-01",  "03", "2021-09-30",  "04", "2021-10-01",
  "05", "2022-01-01",  "06", "2021-10-15",  "07", "2021-10-01",  "08", "2021-09-10",
  "09", "2021-10-01",  "11", "2021-10-10",  "12", "2021-09-30",  "14", "2021-10-01",
  "15", "2022-01-01",  "16", "2021-09-01",  "17", "2022-01-01",  "18", "2021-09-17",
  "19", "2021-09-30",  "20", "2022-01-01",  "21", "2021-10-15",  "22", "2021-10-01",
  "23", "2021-09-30",  "24", "2021-10-01",  "25", "2021-11-01",  "26", "2021-09-16",
  "27", "2021-10-05",  "28", "2021-10-01",  "29", "2021-08-31",  "30", "2022-01-01",
  "31", "2021-09-01",  "32", "2021-09-15") |>
  mutate(toma_ordinaria = as.Date(toma_ordinaria), ciclo = 2021L)
# Baja California Sur: la fuente da "del 25 al 29 de septiembre"; se usa el 30 porque
# cae en el mismo trimestre.

toma_ay_otros <- tribble(
  ~CVE_ENT, ~ciclo, ~toma_ordinaria,
  "10", 2022L, "2022-09-01") |>            # Durango, electos el 5-jun-2022
  mutate(toma_ordinaria = as.Date(toma_ordinaria))

calendario_ay <- bind_rows(toma_ay_2021, toma_ay_otros)

# Gobernadores electos en 2021, 2022 y 2023.
calendario_gob <- tribble(
  ~CVE_ENT, ~anio_eleccion, ~toma_gob,
  "29", 2021L, "2021-08-31",  "08", 2021L, "2021-09-08",  "03", 2021L, "2021-09-10",
  "32", 2021L, "2021-09-12",  "26", 2021L, "2021-09-13",  "04", 2021L, "2021-09-16",
  "18", 2021L, "2021-09-19",  "24", 2021L, "2021-09-26",  "16", 2021L, "2021-10-01",
  "22", 2021L, "2021-10-01",  "19", 2021L, "2021-10-03",  "12", 2021L, "2021-10-15",
  "02", 2021L, "2021-11-01",  "06", 2021L, "2021-11-01",  "25", 2021L, "2021-11-01",
  "13", 2022L, "2022-09-05",  "10", 2022L, "2022-09-15",  "23", 2022L, "2022-09-25",
  "01", 2022L, "2022-10-01",  "28", 2022L, "2022-10-01",  "20", 2022L, "2022-12-01",
  "15", 2023L, "2023-09-16",  "05", 2023L, "2023-12-01") |>
  mutate(toma_gob = as.Date(toma_gob))


################################################################################
###           FUNCIÓN: ¿LA ETIQUETA DEL GANADOR INCLUYE A MORENA?            ###
###                       (IGUAL QUE EN EL SCRIPT 07)                        ###
################################################################################

map_lgl_simple <- function(lista, f) {
  vapply(lista, function(p) if (all(is.na(p))) NA else f(p), logical(1))
}
partidos_de      <- function(etiqueta) str_split(etiqueta, "-")
morena_coalicion <- function(e) map_lgl_simple(partidos_de(e), function(p) "morena" %in% p)
morena_sola      <- function(e) map_lgl_simple(partidos_de(e), function(p) identical(p, "morena"))
morena_o_aliados <- function(e) map_lgl_simple(partidos_de(e),
                                               function(p) any(c("morena", "pt", "pvem") %in% p))


################################################################################
###             ELECCIONES DE AYUNTAMIENTO CON SU FECHA DE TOMA              ###
################################################################################

universo <- read.csv(here("Clean_Data", "clean_base_marginacion.csv"), encoding = "UTF-8",
                     colClasses = c(CVE_MUN = "character")) |>
  select(CVE_MUN, NOM_ENT, NOM_MUN) |>
  mutate(CVE_ENT = str_sub(CVE_MUN, 1, 2))
stopifnot(nrow(universo) == N_UNIVERSO)

descartar <- c("cancelled", "appointed", "new--cancelled", "new--appointed")

ay <- read.csv(archivo_ay, colClasses = "character", encoding = "UTF-8") |>
  filter(!is.na(inegi), inegi != "") |>
  mutate(CVE_MUN = sprintf("%05d", as.integer(inegi)),
         CVE_ENT = str_sub(CVE_MUN, 1, 2),
         fecha   = as.Date(date, format = "%Y%m%d"),
         valida  = !status %in% descartar) |>
  filter(!is.na(fecha), fecha >= fecha_minima, fecha <= as.Date("2024-03-31"),
         CVE_MUN %in% universo$CVE_MUN)

# Ciclo al que pertenece cada elección: la ordinaria de 2021 y las extraordinarias que
# la repusieron (hasta mayo de 2022) son el ciclo 2021; la de Durango 2022, el ciclo 2022.
ay <- ay |>
  mutate(ciclo = case_when(
    CVE_ENT == "10" & fecha >= as.Date("2022-01-01") ~ 2022L,
    fecha >= as.Date("2021-06-01") ~ 2021L,
    TRUE ~ NA_integer_)) |>
  left_join(calendario_ay, by = c("CVE_ENT", "ciclo")) |>
  mutate(
    es_extra = status == "extra" | (fecha > as.Date("2021-06-06") & ciclo == 2021L) |
               (CVE_ENT == "13" & fecha == as.Date("2021-06-06")),   # extras de Hidalgo
    toma = case_when(
      is.na(ciclo) ~ fecha,                       # antes de 2021: ya gobernaba en 2021T2
      es_extra & !is.na(toma_ordinaria) ~ pmax(fecha + 30, toma_ordinaria),
      es_extra ~ fecha + 30,                      # Hidalgo: no hubo ordinaria en 2021
      TRUE ~ toma_ordinaria),
    alc_toma_aproximada = as.integer(es_extra & !is.na(ciclo)))   # solo 2021-2022

stopifnot(!any(is.na(ay$toma)))


################################################################################
###                            PANEL DE ALCALDES                             ###
################################################################################

# Para cada trimestre: la elección con la toma más reciente hasta el cierre. Si es una
# anulada o designación, ese trimestre gobierna un concejo (NA).
en_funciones <- function(cierre) {
  ay |>
    filter(toma <= cierre) |>
    arrange(CVE_MUN, desc(toma), desc(fecha), desc(valida)) |>
    distinct(CVE_MUN, .keep_all = TRUE) |>
    transmute(CVE_MUN,
              ganador = ifelse(valida, win, NA),
              aprox   = alc_toma_aproximada,
              motivo  = ifelse(valida, NA, paste("Concejo:", status)))
}

panel_largo <- trimestres |>
  rowwise() |>
  mutate(datos = list(en_funciones(cierre))) |>
  ungroup() |>
  select(trimestre, columna, datos) |>
  unnest(datos)

# Todas las combinaciones municipio × trimestre (los que no aparecen quedan NA).
panel_largo <- universo |>
  select(CVE_MUN) |>
  crossing(trimestres |> select(trimestre, columna)) |>
  left_join(panel_largo, by = c("CVE_MUN", "trimestre", "columna")) |>
  mutate(morena        = as.integer(morena_coalicion(ganador)),
         morena_sola   = as.integer(morena_sola(ganador)),
         morena_aliado = as.integer(morena_o_aliados(ganador)))

stopifnot(nrow(panel_largo) == N_UNIVERSO * nrow(trimestres))

# Ancho: una columna por trimestre (1/0/NA).
alcalde_ancho <- panel_largo |>
  select(CVE_MUN, columna, morena) |>
  pivot_wider(names_from = columna, values_from = morena) |>
  select(CVE_MUN, all_of(trimestres$columna))

# REF-R38 Resumen de la ventana por municipio.
resumen_alc <- panel_largo |>
  filter(columna %in% ventana) |>
  group_by(CVE_MUN) |>
  summarise(alc_trim_observados    = sum(!is.na(morena)),
            alc_trim_morena        = sum(morena, na.rm = TRUE),
            prop_morena_alcalde    = ifelse(alc_trim_observados > 0,
                                            alc_trim_morena / alc_trim_observados, NA),
            prop_morena_alcalde_sola    = ifelse(alc_trim_observados > 0,
                                                 mean(morena_sola, na.rm = TRUE), NA),
            prop_morena_alcalde_aliados = ifelse(alc_trim_observados > 0,
                                                 mean(morena_aliado, na.rm = TRUE), NA),
            alc_cambio_partido     = as.integer(n_distinct(morena[!is.na(morena)]) > 1),
            alc_toma_aproximada    = as.integer(any(aprox == 1, na.rm = TRUE)),
            .groups = "drop") |>
  mutate(morena_alcalde_mayoria = as.integer(prop_morena_alcalde > 0.5))


################################################################################
###                          PANEL DE GOBERNADORES                           ###
################################################################################

meses <- c(ene = 1, feb = 2, mar = 3, abr = 4, may = 5, jun = 6, jul = 7, ago = 8,
           sep = 9, oct = 10, nov = 11, dic = 12)

gob <- read.csv(archivo_gob, colClasses = "character", encoding = "UTF-8") |>
  mutate(CVE_ENT = sprintf("%02d", as.integer(edon)),
         anio_eleccion = as.integer(yr),
         fecha = as.Date(sprintf("%s-%02d-%02d", yr, meses[str_to_lower(mo)], as.integer(dy)))) |>
  filter(fecha < as.Date("2024-01-01")) |>
  left_join(calendario_gob, by = c("CVE_ENT", "anio_eleccion")) |>
  mutate(toma = coalesce(toma_gob, fecha))   # antes de 2021: ya gobernaba en 2021T2

# Toda elección de 2021-2023 debe tener su toma en el calendario.
stopifnot(all(!is.na(gob$toma_gob[gob$anio_eleccion >= 2021])))

gob_largo <- trimestres |>
  rowwise() |>
  mutate(datos = list(gob |> filter(toma <= cierre) |> arrange(CVE_ENT, desc(toma)) |>
                        distinct(CVE_ENT, .keep_all = TRUE) |> select(CVE_ENT, win))) |>
  ungroup() |>
  select(trimestre, columna, datos) |>
  unnest(datos) |>
  mutate(morena_gob = as.integer(morena_coalicion(win)))

stopifnot(nrow(gob_largo) == 32 * nrow(trimestres))

gobernador_ancho <- universo |>
  select(CVE_MUN, CVE_ENT) |>
  left_join(gob_largo |> select(CVE_ENT, columna, morena_gob) |>
              pivot_wider(names_from = columna, values_from = morena_gob),
            by = "CVE_ENT") |>
  select(CVE_MUN, all_of(trimestres$columna))

resumen_gob <- gobernador_ancho |>
  transmute(CVE_MUN, prop_morena_gobernador = rowMeans(across(all_of(ventana))))


################################################################################
###                    PARTIDO EN EL TRIMESTRE DE LLEGADA                    ###
################################################################################

sucursales <- read.csv(here("Clean_Data", "sucursales_llegada.csv"), colClasses = c(CVE_MUN = "character"),
                       encoding = "UTF-8", check.names = FALSE)
names(sucursales)[1] <- str_remove(names(sucursales)[1], "^\ufeff")

# REF-R39 `llegada` es el trimestre de llegada con la regla de persistencia ("2022Q1"); NA
# para Bansefi y para los que nunca recibieron.
gob_por_municipio <- universo |>
  select(CVE_MUN, CVE_ENT) |>
  inner_join(gob_largo |> select(CVE_ENT, trimestre, morena_gob_llegada = morena_gob),
             by = "CVE_ENT", relationship = "many-to-many") |>
  select(-CVE_ENT)

llegada <- sucursales |>
  select(CVE_MUN, llegada) |>
  left_join(panel_largo |> select(CVE_MUN, trimestre, morena_alcalde_llegada = morena),
            by = c("CVE_MUN", "llegada" = "trimestre")) |>
  left_join(gob_por_municipio, by = c("CVE_MUN", "llegada" = "trimestre"))

stopifnot(nrow(llegada) == N_UNIVERSO)


################################################################################
###                              COMPROBACIONES                              ###
################################################################################

# REF-R40 7.1 2021T2 debe coincidir con el script 07.
control <- read.csv(here("Clean_Data", "morena_poder_2021T2.csv"), colClasses = c(CVE_MUN = "character"),
                    encoding = "UTF-8") |>
  select(CVE_MUN, morena_alcalde, morena_gobernador) |>
  left_join(alcalde_ancho |> select(CVE_MUN, T2_2021), by = "CVE_MUN") |>
  left_join(gobernador_ancho |> select(CVE_MUN, gob_T2_2021 = T2_2021), by = "CVE_MUN")
dif_alc <- sum(xor(is.na(control$morena_alcalde), is.na(control$T2_2021)) |
                 (control$morena_alcalde != control$T2_2021), na.rm = TRUE)
dif_gob <- sum(control$morena_gobernador != control$gob_T2_2021, na.rm = TRUE)
cat("Diferencias con el script 02 en 2021T2 -> alcalde:", dif_alc, "| gobernador:", dif_gob, "\n")

# 7.2 Conteo por trimestre.
por_trimestre <- panel_largo |>
  group_by(trimestre) |>
  summarise(alcaldes_morena = sum(morena == 1, na.rm = TRUE),
            alcaldes_otro   = sum(morena == 0, na.rm = TRUE),
            alcaldes_NA     = sum(is.na(morena)), .groups = "drop") |>
  left_join(gob_largo |> group_by(trimestre) |>
              summarise(gobernadores_morena = sum(morena_gob), .groups = "drop"),
            by = "trimestre")
print(por_trimestre)

cat("\nMunicipios que cambiaron de partido (Morena / otro) dentro de la ventana:",
    sum(resumen_alc$alc_cambio_partido), "\n")


################################################################################
###                         GUARDAMOS LOS RESULTADOS                         ###
################################################################################

alcalde_excel <- universo |> select(CVE_MUN, NOM_ENT, NOM_MUN) |>
  left_join(alcalde_ancho, by = "CVE_MUN") |>
  left_join(resumen_alc, by = "CVE_MUN")

gobernador_excel <- universo |> select(CVE_MUN, NOM_ENT, NOM_MUN) |>
  left_join(gobernador_ancho, by = "CVE_MUN") |>
  left_join(resumen_gob, by = "CVE_MUN")

# REF-R41 Base para pegar a la base maestra (una fila por municipio, nombres con prefijo).
para_base <- alcalde_ancho |>
  rename_with(~ paste0("alc_", .x), -CVE_MUN) |>
  left_join(resumen_alc, by = "CVE_MUN") |>
  left_join(gobernador_ancho |> rename_with(~ paste0("gob_", .x), -CVE_MUN), by = "CVE_MUN") |>
  left_join(resumen_gob, by = "CVE_MUN") |>
  left_join(llegada |> select(-llegada), by = "CVE_MUN")
stopifnot(nrow(para_base) == N_UNIVERSO, !any(duplicated(para_base$CVE_MUN)))

calendario_excel <- calendario_ay |>
  mutate(cargo = "Ayuntamientos", eleccion = ifelse(ciclo == 2021L, "6-jun-2021", "5-jun-2022")) |>
  select(CVE_ENT, cargo, eleccion, toma_posesion = toma_ordinaria) |>
  bind_rows(calendario_gob |> mutate(cargo = "Gobernador", eleccion = as.character(anio_eleccion)) |>
              select(CVE_ENT, cargo, eleccion, toma_posesion = toma_gob)) |>
  left_join(universo |> distinct(CVE_ENT, NOM_ENT), by = "CVE_ENT") |>
  relocate(NOM_ENT, .after = CVE_ENT) |>
  arrange(cargo, CVE_ENT)

notas <- tibble(nota = c(
  "1 = gobernaba Morena (sola o en coalición); 0 = otro partido; NA = usos y costumbres, concejo municipal o sin elección en la base desde 2016.",
  "Cada trimestre se codifica con quien gobernaba el último día del trimestre (igual que la BDIF, que cuenta sucursales al cierre).",
  "T2_2021 es solo de control: debe coincidir con morena_poder_2021T2.csv. La ventana del análisis es T3_2021 a T1_2024.",
  "prop_morena_alcalde = trimestres con alcalde de Morena / trimestres con alcalde de partido, dentro de la ventana.",
  "morena_alcalde_mayoria = 1 si prop_morena_alcalde > 0.5.",
  "Extraordinarias: toma aproximada como 30 días después de la elección, nunca antes de la toma ordinaria del estado (alc_toma_aproximada = 1).",
  "Se usa el partido que ganó la elección; licencias, sustituciones y cambios de partido no se reflejan.",
  "Fuente de resultados: elecRetrns (Magar), versión de GitHub. Fechas de toma: ver hoja calendario y el encabezado de 06_morena_trimestral.R."))

write_xlsx(list(alcalde = alcalde_excel, gobernador = gobernador_excel,
                resumen_por_trimestre = por_trimestre, calendario_tomas = calendario_excel,
                notas = notas),
           here("Clean_Data", "morena_trimestral_2021_2024.xlsx"))
write.csv(para_base, here("Clean_Data", "morena_trimestral.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Listo: morena_trimestral_2021_2024.xlsx y morena_trimestral.csv")
