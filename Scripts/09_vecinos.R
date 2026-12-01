################################################################################
###       09. MUNICIPIOS VECINOS Y DISTANCIA A LA SUCURSAL MÁS CERCANA       ###
################################################################################

# Para cada uno de los 2,469 municipios (CONAPO 2020) calcula:
#   n_vecinos             municipios con los que comparte frontera (más de 1 metro de
#                         línea; tocarse solo en un punto NO cuenta como vecino)
#   n_vecinos_con_suc     cuántos de esos vecinos tenían sucursal del Banco del Bienestar
#                         en 2024T1
#   vecino_con_suc        1 si al menos un vecino tenía sucursal en 2024T1, 0 si no
#   dist_suc_km           km del centroide del municipio al centroide más cercano de un
#                         municipio con sucursal en 2024T1 (0 si el propio municipio tenía)
#   dist_sucursal_real_km km del centroide a la sucursal real más cercana (coordenadas de
#                         babien.csv; es una foto de 2026, solo sirve como robustez)
#   n_vecinos_con_suc_2021T2, vecino_con_suc_2021T2, dist_suc_2021T2_km
#                         lo mismo, pero con las sucursales de 2021T2 (la red heredada de
#                         Bansefi), ANTES de la expansión. Son las que sirven como control en
#                         una regresión: las de 2024T1 valen 0 justo en los municipios que
#                         recibieron sucursal, así que dependen del resultado.
#
# REF-R27 Polígonos: municipios INEGI del Censo 2020 (paquete mxmaps, rama censo2020), guardados
# en municipios_inegi_2020.gpkg. No se usa la cartografía de Luminocity porque es la
# electoral del INE (2,459 municipios, claves del INE, sin Querétaro).
#
# Requiere haber corrido antes:
#   05_sucursales_llegada.R  -> sucursales_llegada.csv

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("sf", "dplyr", "stringr")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(sf)
library(dplyr)
library(stringr)

library(here)
here::i_am("Scripts/09_vecinos.R")

N_UNIVERSO <- 2469
CRS_METROS <- 6372      # Cónica conforme de Lambert de INEGI (metros), para medir en km
FRONTERA_MINIMA_M <- 1  # metros de frontera compartida para contar como vecinos

sf_use_s2(FALSE)        # todo se calcula en el plano proyectado


################################################################################
###                         1. POLÍGONOS MUNICIPALES                         ###
################################################################################

municipios <- st_read(here("Raw_Data", "datos_geo", "municipios_inegi_2020.gpkg"), layer = "municipios", quiet = TRUE) %>%
  mutate(CVE_MUN = as.character(CVE_MUN)) %>%
  st_make_valid() %>%                       # 6 polígonos vienen con errores de geometría
  st_collection_extract("POLYGON") %>%      # quita líneas o puntos sueltos de make_valid
  st_transform(CRS_METROS) %>%
  group_by(CVE_MUN) %>% summarise(.groups = "drop")       # una fila por municipio

stopifnot(nrow(municipios) == N_UNIVERSO, !any(duplicated(municipios$CVE_MUN)),
          all(nchar(municipios$CVE_MUN) == 5))


################################################################################
###              2. ¿QUÉ MUNICIPIOS TENÍAN SUCURSAL EN 2024T1?               ###
################################################################################

sucursales <- read.csv(here("Clean_Data", "sucursales_llegada.csv"), colClasses = c(CVE_MUN = "character"),
                       encoding = "UTF-8", check.names = FALSE)
names(sucursales)[1] <- str_remove(names(sucursales)[1], "^\ufeff")

municipios <- municipios %>%
  left_join(sucursales %>% select(CVE_MUN, situacion, suc_2021T2, suc_2024T1), by = "CVE_MUN") %>%
  mutate(con_suc      = !is.na(suc_2024T1) & suc_2024T1 > 0,
         con_suc_2021 = !is.na(suc_2021T2) & suc_2021T2 > 0)   # red Bansefi, antes de la expansión

stopifnot(nrow(municipios) == N_UNIVERSO, sum(is.na(municipios$situacion)) == 0)
cat("Municipios con sucursal en 2024T1:", sum(municipios$con_suc),
    "| en 2021T2:", sum(municipios$con_suc_2021), "\n")


################################################################################
###                                3. VECINOS                                ###
################################################################################

# REF-R28 3.1 Pares de municipios que se tocan o se enciman. Se usa st_intersects y no
#     st_touches porque el mapa está simplificado y algunos vecinos se enciman unos
#     metros; con st_touches esos pares se perderían.
toca <- st_intersects(municipios, municipios)

pares <- data.frame(i = rep(seq_along(toca), lengths(toca)), j = unlist(toca)) %>%
  filter(i < j)                              # cada par una sola vez (y no consigo mismo)

# REF-R29 3.2 Largo de la frontera compartida, para descartar los que solo se tocan en un punto.
bordes <- st_boundary(st_geometry(municipios))
pares$frontera_m <- mapply(function(a, b) {
  inter <- st_intersection(bordes[a], bordes[b])
  if (length(inter) == 0) 0 else as.numeric(sum(st_length(inter)))
}, pares$i, pares$j)

vecinos <- pares %>% filter(frontera_m > FRONTERA_MINIMA_M)
cat("Pares que solo se tocan en un punto (no cuentan):",
    sum(pares$frontera_m <= FRONTERA_MINIMA_M), "\n")
cat("Pares de vecinos:", nrow(vecinos), "\n")

# 3.3 Conteo por municipio (cada par cuenta para los dos lados).
vecinos_largo <- bind_rows(vecinos %>% select(mun = i, vec = j),
                           vecinos %>% select(mun = j, vec = i)) %>%
  mutate(vec_con_suc      = municipios$con_suc[vec],
         vec_con_suc_2021 = municipios$con_suc_2021[vec])

conteo <- vecinos_largo %>%
  group_by(mun) %>%
  summarise(n_vecinos = n(), n_vecinos_con_suc = sum(vec_con_suc),
            n_vecinos_con_suc_2021T2 = sum(vec_con_suc_2021), .groups = "drop")

municipios$n_vecinos         <- 0L
municipios$n_vecinos_con_suc <- 0L
municipios$n_vecinos[conteo$mun]         <- conteo$n_vecinos
municipios$n_vecinos_con_suc[conteo$mun] <- conteo$n_vecinos_con_suc
municipios$vecino_con_suc <- as.integer(municipios$n_vecinos_con_suc > 0)
municipios$n_vecinos_con_suc_2021T2 <- 0L
municipios$n_vecinos_con_suc_2021T2[conteo$mun] <- conteo$n_vecinos_con_suc_2021T2
municipios$vecino_con_suc_2021T2 <- as.integer(municipios$n_vecinos_con_suc_2021T2 > 0)


################################################################################
###                              4. DISTANCIAS                               ###
################################################################################

centroides <- st_centroid(st_geometry(municipios))

# REF-R30 4.1 Al centroide más cercano de un municipio con sucursal en 2024T1.
cent_con_suc <- centroides[municipios$con_suc]
cercano      <- st_nearest_feature(centroides, cent_con_suc)
municipios$dist_suc_km <- as.numeric(st_distance(centroides, cent_con_suc[cercano],
                                                 by_element = TRUE)) / 1000
municipios$dist_suc_km[municipios$con_suc] <- 0

# REF-R31 4.1b Lo mismo con la red de 2021T2 (antes de la expansión): para usar como control.
cent_2021   <- centroides[municipios$con_suc_2021]
cercano_2021 <- st_nearest_feature(centroides, cent_2021)
municipios$dist_suc_2021T2_km <- as.numeric(st_distance(centroides, cent_2021[cercano_2021],
                                                        by_element = TRUE)) / 1000
municipios$dist_suc_2021T2_km[municipios$con_suc_2021] <- 0

# REF-R32 4.2 A la sucursal real más cercana (babien.csv, coordenadas de 2026; solo robustez).
babien <- read.csv(here("Raw_Data", "datos_sucursales_bienestar", "babien.csv"), encoding = "UTF-8")
babien <- babien %>%
  filter(!is.na(latitud), !is.na(longitud), toupper(as.character(sin_coordenadas)) != "TRUE") %>%
  st_as_sf(coords = c("longitud", "latitud"), crs = 4326) %>%
  st_transform(CRS_METROS)
cat("Sucursales de babien.csv con coordenadas:", nrow(babien), "\n")

cercana <- st_nearest_feature(centroides, babien)
municipios$dist_sucursal_real_km <- as.numeric(st_distance(centroides,
                                                           st_geometry(babien)[cercana],
                                                           by_element = TRUE)) / 1000


################################################################################
###      REF-R33 5. RESUMEN PARA LOS 500 QUE NUNCA RECIBIERON SUCURSAL       ###
################################################################################

resultado <- municipios %>%
  st_drop_geometry() %>%
  mutate(dist_suc_km = round(dist_suc_km, 2),
         dist_suc_2021T2_km = round(dist_suc_2021T2_km, 2),
         dist_sucursal_real_km = round(dist_sucursal_real_km, 2))

nunca <- resultado %>%
  filter(str_starts(situacion, "Nunca")) %>%
  mutate(grupo = if_else(str_sub(CVE_MUN, 1, 2) == "20", "Oaxaca", "Sin Oaxaca"))

resumen <- bind_rows(nunca %>% mutate(grupo = "Total"), nunca) %>%
  group_by(grupo) %>%
  summarise(n = n(),
            con_vecino_con_suc = sum(vecino_con_suc),
            pct_con_vecino     = round(100 * mean(vecino_con_suc), 1),
            dist_mediana_km    = round(median(dist_suc_km), 1),
            dist_p75_km        = round(quantile(dist_suc_km, 0.75), 1),
            dist_max_km        = round(max(dist_suc_km), 1),
            dist_real_mediana_km = round(median(dist_sucursal_real_km), 1),
            .groups = "drop")
print(resumen)

cat("Correlación entre las dos distancias (nunca):",
    round(cor(nunca$dist_suc_km, nunca$dist_sucursal_real_km), 2), "\n")


################################################################################
###                                6. GUARDAR                                ###
################################################################################

stopifnot(nrow(resultado) == N_UNIVERSO)

resultado %>%
  select(CVE_MUN, n_vecinos, n_vecinos_con_suc, vecino_con_suc,
         dist_suc_km, dist_sucursal_real_km,
         n_vecinos_con_suc_2021T2, vecino_con_suc_2021T2, dist_suc_2021T2_km) %>%
  write.csv(here("Clean_Data", "vecinos_distancias.csv"), row.names = FALSE, fileEncoding = "UTF-8")

write.csv(resumen, here("Clean_Data", "vecinos_resumen_nunca.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Listo: vecinos_distancias.csv y vecinos_resumen_nunca.csv")
