################################################################################
###  11. BASE MAESTRA v2: COLUMNAS PARA LAN, VECINOS Y MORENA POR TRIMESTRE  ###
################################################################################

# Parte de base_maestra.csv (script 08) y le agrega:
#   - Columnas que pidió Lan (cuaderno 05, 29-nov):
#       q_marg, q_banca, oaxaca, uyc, log_pob, recibio_bin, morena_gana_2021
#   - Vecinos y distancias (script 09)   -> vecinos_distancias.csv (2024T1 y 2021T2)
#   - Morena por trimestre (script 10)   -> morena_trimestral.csv
# Guarda base_maestra_v2.csv / .rds y diccionario_base_maestra_v2.csv. La base maestra
# original no se toca.
#
# Decisiones (Rodrigo, 29-nov):
#   - REF-R42 q_marg: quintil de IM_2020 entre los 2,469 municipios. 1 = MÁS marginado.
#   - REF-R43 q_banca: 0 = sin banca comercial en 2019. Entre los que sí tenían, quintil de
#     sucursales por 10 mil adultos con 1 = MÁS banca y 5 = menos banca.
#   - REF-R44 morena_gana_2021: 1 si margen_morena_ay_2021 > 0; 0 si perdió o si hubo elección
#     de ayuntamiento en 2021 y Morena no estaba en la boleta; NA si no hubo elección de
#     ayuntamiento en 2021 (Durango, Hidalgo, usos y costumbres, anuladas sin repetir).
#
# Requiere haber corrido antes: 08_base_maestra.R, 09_vecinos.R y 10_morena_trimestral.R.

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "stringr")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(stringr)

library(here)
here::i_am("Scripts/11_base_maestra_v2.R")

N_UNIVERSO <- 2469

leer <- function(ruta) {
  x <- read.csv(ruta, encoding = "UTF-8", colClasses = c(CVE_MUN = "character"),
                check.names = FALSE)
  names(x)[1] <- str_remove(names(x)[1], "^\ufeff")
  x
}

unir <- function(base, nueva, fuente) {
  stopifnot(!any(duplicated(nueva$CVE_MUN)), !any(names(nueva)[-1] %in% names(base)))
  resultado <- left_join(base, nueva, by = "CVE_MUN")
  if (nrow(resultado) != N_UNIVERSO) stop("La unión con ", fuente, " cambió el número de filas")
  cat(sprintf("%-22s filas: %d | sin dato: %d\n", fuente, nrow(resultado),
              length(setdiff(base$CVE_MUN, nueva$CVE_MUN))))
  resultado
}


################################################################################
###                         1. BASE MAESTRA ORIGINAL                         ###
################################################################################

base <- leer(here("Clean_Data", "base_maestra.csv")) %>%
  mutate(CVE_ENT = sprintf("%02d", as.integer(CVE_ENT)))
stopifnot(nrow(base) == N_UNIVERSO, !any(duplicated(base$CVE_MUN)))


################################################################################
###                    REF-R45 2. COLUMNAS QUE PIDIÓ LAN                     ###
################################################################################

# ¿Hubo elección de ayuntamiento válida en 2021? (para distinguir "Morena no compitió"
# de "no hubo elección").
eleccion_2021 <- read.csv(here("Raw_Data", "datos_electoral", "magar", "aymu1970-on.coalAgg.csv"), colClasses = "character",
                          encoding = "UTF-8") %>%
  filter(str_starts(date, "2021"), !status %in% c("cancelled", "appointed",
                                                   "new--cancelled", "new--appointed")) %>%
  transmute(CVE_MUN = sprintf("%05d", as.integer(inegi))) %>%
  distinct() %>%
  pull(CVE_MUN)

base <- base %>%
  mutate(
    q_marg = ntile(IM_2020, 5),                          # IM bajo = más marginado = 1
    q_banca = NA_integer_,
    oaxaca = as.integer(CVE_ENT == "20"),
    uyc = as.integer(coalesce(str_detect(alc_motivo_na, "usos y costumbres"), FALSE)),
    log_pob = log(POB_TOT),
    recibio_bin = recibio,                               # 1 llegó, 0 nunca, NA Bansefi
    morena_gana_2021 = case_when(
      !is.na(margen_morena_ay_2021) ~ as.integer(margen_morena_ay_2021 > 0),
      CVE_MUN %in% eleccion_2021 ~ 0L,                   # hubo elección, Morena no compitió
      TRUE ~ NA_integer_))

# q_banca: quintiles solo entre los que tenían banca; 1 = más banca.
con_banca <- base$sin_banca_2019 == 0
base$q_banca[!con_banca] <- 0L
base$q_banca[con_banca]  <- 6L - ntile(base$suc_bm_pc_2019[con_banca], 5)


################################################################################
###                    3. VECINOS Y MORENA POR TRIMESTRE                     ###
################################################################################

base <- unir(base, leer(here("Clean_Data", "vecinos_distancias.csv")), "Vecinos y distancias")
base <- unir(base, leer(here("Clean_Data", "morena_trimestral.csv")), "Morena por trimestre")


################################################################################
###                            4. COMPROBACIONES                             ###
################################################################################

stopifnot(nrow(base) == N_UNIVERSO, !any(duplicated(base$CVE_MUN)))

# REF-R46 4.1 Quintiles: ~494 por quintil de marginación; ~188 por quintil de banca.
print(table(q_marg = base$q_marg))
print(table(q_banca = base$q_banca))
# El quintil 1 de marginación debe tener el IM más bajo.
print(base %>% group_by(q_marg) %>% summarise(IM_min = min(IM_2020), IM_max = max(IM_2020)))
# El quintil 1 de banca debe tener MÁS sucursales por adulto que el 5.
print(base %>% filter(q_banca > 0) %>% group_by(q_banca) %>%
        summarise(suc_min = min(suc_bm_pc_2019), suc_max = max(suc_bm_pc_2019)))

# REF-R47 4.2 Las nuevas columnas cuadran con las que ya había.
stopifnot(sum(base$oaxaca) == 570,
          sum(base$uyc) == 417, all(base$oaxaca[base$uyc == 1] == 1),
          identical(base$recibio_bin, base$recibio),
          sum(base$recibio_bin == 1, na.rm = TRUE) == 1481,
          sum(base$recibio_bin == 0, na.rm = TRUE) == 500,
          sum(is.na(base$recibio_bin)) == 488,
          all(base$q_banca == 0 | base$sin_banca_2019 == 0))
print(table(morena_gana_2021 = base$morena_gana_2021, useNA = "ifany"))

# 4.3 Tabla de NA por columna nueva.
nuevas <- setdiff(names(base), names(leer(here("Clean_Data", "base_maestra.csv"))))
na_nuevas <- tibble(columna = nuevas, n_na = colSums(is.na(base[nuevas]))) %>% filter(n_na > 0)
print(na_nuevas, n = Inf)


################################################################################
###                              5. DICCIONARIO                              ###
################################################################################

trim_alc <- grep("^alc_T[1-4]_20", names(base), value = TRUE)
trim_gob <- grep("^gob_T[1-4]_20", names(base), value = TRUE)

diccionario <- tribble(
  ~variable, ~descripcion, ~fuente,
  "CVE_ENT", "Clave de entidad, texto de 2 dígitos", "CONAPO 2020",
  "NOM_ENT", "Nombre de la entidad", "CONAPO 2020",
  "CVE_MUN", "Clave INEGI del municipio, texto de 5 dígitos. Llave de todas las uniones", "CONAPO 2020",
  "NOM_MUN", "Nombre del municipio", "CONAPO 2020",
  "POB_TOT", "Población total 2020", "CONAPO 2020 (Censo 2020)",
  "PL.5000", "% de población en localidades de menos de 5,000 habitantes", "CONAPO 2020",
  "IM_2020", "Índice de marginación 2020. Más alto = MENOS marginación", "CONAPO 2020",
  "GM_2020", "Grado de marginación 2020 (Muy alto a Muy bajo)", "CONAPO 2020",
  "IMN_2020", "Índice de marginación normalizado 2020", "CONAPO 2020",
  "bansefi", "1 si ya tenía sucursal en 2021T2 (red heredada de Bansefi)", "BDIF CNBV vía Álvarez Flores, Barba e Islas (2026)",
  "situacion", "Bansefi / Recibió sucursal / Nunca (hasta 2024T1)", "Derivada (script 05)",
  "recibio", "1 recibió sucursal en 2021T3-2024T1, 0 nunca, NA Bansefi", "Derivada (script 05)",
  "llegada", "Trimestre de llegada, regla de persistencia (\"2022Q1\")", "Derivada (script 05)",
  "trim_llegada", "Número de trimestre de llegada (1 = 2021T3 ... 11 = 2024T1)", "Derivada (script 05)",
  "llegada_primera", "Trimestre de llegada, regla de primera aparición (robustez)", "Derivada (script 05)",
  "suc_2021T2", "Sucursales del Banco del Bienestar en 2021T2", "BDIF CNBV",
  "suc_2024T1", "Sucursales del Banco del Bienestar en 2024T1", "BDIF CNBV",
  "suc_nuevas", "suc_2024T1 - suc_2021T2", "Derivada",
  "revisar", "Nota de calidad del dato de sucursales (NA = nada que revisar)", "Derivada (script 05)",
  "suc_bm_pc_2019", "Sucursales de banca comercial por 10 mil adultos, 2019T4", "Álvarez Flores, Barba e Islas (2026)",
  "sin_banca_2019", "1 si no tenía ninguna sucursal de banca comercial en 2019T4", "Álvarez Flores, Barba e Islas (2026)",
  "alc_fecha_eleccion", "Fecha de la elección del alcalde en funciones en 2021T2 (aaaammdd)", "elecRetrns (Magar)",
  "alc_status", "Estatus de esa elección en elecRetrns", "elecRetrns (Magar)",
  "alc_ganador", "Etiqueta del ganador (partido o coalición)", "elecRetrns (Magar)",
  "alc_motivo_na", "Por qué no hay alcalde de partido en 2021T2", "Derivada (script 07)",
  "morena_alcalde", "1 si el alcalde en funciones en 2021T2 era de Morena (sola o en coalición)", "Derivada (script 07)",
  "morena_alcalde_sola", "Igual, pero solo Morena sin coalición", "Derivada (script 07)",
  "morena_alcalde_aliados", "Igual, contando también PT o PVEM aunque fueran solos", "Derivada (script 07)",
  "gob_fecha_eleccion", "Fecha de la elección del gobernador en funciones en 2021T2", "elecRetrns (Magar)",
  "gob_ganador", "Partido o coalición del gobernador en funciones en 2021T2", "elecRetrns (Magar)",
  "morena_gobernador", "1 si el gobernador en funciones en 2021T2 era de Morena", "Derivada (script 07)",
  "margen_morena_ay_2018", "Margen de Morena en la elección de ayuntamiento de 2018 (positivo = ganó)", "elecRetrns (Magar)",
  "margen_morena_ay_2021", "Margen de Morena en la elección de ayuntamiento de 2021", "elecRetrns (Magar)",
  "margen_morena_ay_2024", "Margen de Morena en la elección de ayuntamiento de 2024", "elecRetrns (Magar)",
  "q_marg", "Quintil de IM_2020 entre los 2,469 municipios. 1 = más marginado, 5 = menos", "Derivada (script 11)",
  "q_banca", "0 = sin banca comercial en 2019. Entre los que tenían: quintil de suc_bm_pc_2019, 1 = más banca, 5 = menos banca", "Derivada (script 11)",
  "oaxaca", "1 si el municipio es de Oaxaca", "Derivada (script 11)",
  "uyc", "1 si se rige por usos y costumbres (sin elección por partidos desde 2016)", "Derivada (script 11)",
  "log_pob", "Logaritmo natural de POB_TOT", "Derivada (script 11)",
  "recibio_bin", "Igual que recibio: 1 llegó, 0 nunca, NA Bansefi (nombre que pidió Lan)", "Derivada (script 11)",
  "morena_gana_2021", "1 si Morena ganó el ayuntamiento en 2021; 0 si perdió o no compitió; NA si no hubo elección en 2021", "Derivada (script 11)",
  "n_vecinos", "Municipios con los que comparte frontera (más de 1 m de línea)", "Polígonos INEGI 2020 (script 09)",
  "n_vecinos_con_suc", "Cuántos de esos vecinos tenían sucursal en 2024T1", "Derivada (script 09)",
  "vecino_con_suc", "1 si al menos un vecino tenía sucursal en 2024T1. Solo descriptiva: no usar como control", "Derivada (script 09)",
  "dist_suc_km", "Km del centroide al centroide más cercano de un municipio con sucursal en 2024T1 (0 si tenía). Solo descriptiva: no usar como control", "Derivada (script 09)",
  "dist_sucursal_real_km", "Km del centroide a la sucursal real más cercana (coordenadas de 2026; solo robustez)", "babien.csv (script 09)",
  "n_vecinos_con_suc_2021T2", "Cuántos vecinos tenían sucursal en 2021T2 (red Bansefi, antes de la expansión)", "Derivada (script 09)",
  "vecino_con_suc_2021T2", "1 si al menos un vecino tenía sucursal en 2021T2. Para usar como control", "Derivada (script 09)",
  "dist_suc_2021T2_km", "Km del centroide al centroide más cercano de un municipio con sucursal en 2021T2 (0 si tenía). Para usar como control", "Derivada (script 09)",
  "alc_trim_observados", "Trimestres de la ventana (2021T3-2024T1) con alcalde de partido", "Derivada (script 10)",
  "alc_trim_morena", "Trimestres de la ventana con alcalde de Morena", "Derivada (script 10)",
  "prop_morena_alcalde", "alc_trim_morena / alc_trim_observados", "Derivada (script 10)",
  "prop_morena_alcalde_sola", "Igual, solo Morena sin coalición", "Derivada (script 10)",
  "prop_morena_alcalde_aliados", "Igual, contando PT o PVEM", "Derivada (script 10)",
  "alc_cambio_partido", "1 si dentro de la ventana pasó de Morena a otro partido o al revés", "Derivada (script 10)",
  "alc_toma_aproximada", "1 si alguna toma de posesión es aproximada (elección extraordinaria)", "Derivada (script 10)",
  "morena_alcalde_mayoria", "1 si Morena gobernó más de la mitad de la ventana", "Derivada (script 10)",
  "prop_morena_gobernador", "Proporción de la ventana con gobernador de Morena", "Derivada (script 10)",
  "morena_alcalde_llegada", "1 si el alcalde era de Morena en el trimestre de llegada (NA si no recibió)", "Derivada (script 10)",
  "morena_gob_llegada", "1 si el gobernador era de Morena en el trimestre de llegada (NA si no recibió)", "Derivada (script 10)"
) %>%
  bind_rows(tibble(variable = trim_alc,
                   descripcion = paste("1 si el alcalde era de Morena al cierre de",
                                       str_remove(trim_alc, "^alc_"), "; 0 otro; NA sin alcalde de partido"),
                   fuente = "Derivada (script 10)"),
            tibble(variable = trim_gob,
                   descripcion = paste("1 si el gobernador era de Morena al cierre de",
                                       str_remove(trim_gob, "^gob_")),
                   fuente = "Derivada (script 10)"))

diccionario <- diccionario %>%
  mutate(orden = match(variable, names(base))) %>%
  arrange(orden) %>%
  mutate(tipo = vapply(base[variable], function(x) class(x)[1], character(1)),
         n_na = colSums(is.na(base[variable]))) %>%
  select(variable, tipo, n_na, descripcion, fuente)

# REF-R48 Toda columna de la base debe estar en el diccionario, y al revés.
stopifnot(setequal(diccionario$variable, names(base)))


################################################################################
###                                6. GUARDAR                                ###
################################################################################

write.csv(base, here("Clean_Data", "base_maestra_v2.csv"), row.names = FALSE, fileEncoding = "UTF-8")
saveRDS(base, here("Clean_Data", "base_maestra_v2.rds"))
write.csv(diccionario, here("Clean_Data", "diccionario_base_maestra_v2.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: base_maestra_v2.csv / .rds y diccionario_base_maestra_v2.csv (",
        nrow(base), " filas, ", ncol(base), " columnas)")
