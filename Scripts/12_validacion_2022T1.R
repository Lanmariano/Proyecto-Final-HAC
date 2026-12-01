################################################################################
###                    12. VALIDACIÓN DEL SALTO DE 2022T1                    ###
################################################################################

# REF-R49 2022T1 es el trimestre con más llegadas (193 municipios). Aquí se comprueba que el
# salto no sea un artefacto del dato. Tres comparaciones, trimestre por trimestre
# (2021T1-2024T4):
#   1. Totales: sucursales de banca de desarrollo (BDIF), Banjército y la serie que
#      usamos, suc_bienestar = banca de desarrollo - Banjército.
#   2. La serie que usamos contra suc_bienestar_obs, la serie alternativa de Álvarez
#      Flores, Barba e Islas (2026), que desde 2022 viene de su modelo de portafolio.
#      Se separa en municipios Bansefi y sin Bansefi, y se recalcula la llegada con la
#      serie alternativa para ver cuántos municipios cambian de trimestre.
#   3. Llegadas por trimestre con la regla de persistencia y con la de primera
#      aparición.
#
# REF-R50 Ojo: desde 2022T1 cambian las fuentes de la base. Banjército deja de observarse y se
# extrapola con su valor de diciembre de 2021 (fuente_banjercito = "extrapolado_2021-12"),
# y suc_bienestar_obs pasa de la serie base al modelo de portafolio. Por eso hay que
# revisar que el salto no venga de ese cambio.
#
# Requiere haber corrido antes: 05_sucursales_llegada.R (sucursales_llegada.csv).

################################################################################
###                             PAQUETES Y RUTAS                             ###
################################################################################

if (!requireNamespace('pacman', quietly = TRUE)) install.packages('pacman')
pacman::p_load(dplyr, tidyr, stringr, here)
here::i_am('Scripts/12_validacion_2022T1.R')

linea_base     <- "2021Q2"
inicio_ventana <- "2021Q3"
fin_ventana    <- "2024Q1"
verificacion   <- "2024Q2"


################################################################################
###                      IMPORTAMOS LAS BASES DE DATOS                       ###
################################################################################

universo <- read.csv(here("Clean_Data", "sucursales_llegada.csv"), encoding = "UTF-8",
                     colClasses = c(CVE_MUN = "character")) |>
  select(CVE_MUN, bansefi, llegada, llegada_primera)
stopifnot(nrow(universo) == 2469)

obs <- read.csv(here("Raw_Data", "datos_sucursales_bienestar", "sucursales_bienestar_obs.csv"), fileEncoding = "UTF-8-BOM",
                colClasses = c(cve_mun = "character", periodo = "character"))
obs <- obs |>
  filter(cve_mun %in% universo$CVE_MUN, periodo >= "2021Q1", periodo <= "2024Q4") |>
  rename(CVE_MUN = cve_mun) |>
  left_join(universo |> select(CVE_MUN, bansefi), by = "CVE_MUN")


################################################################################
###                          TOTALES POR TRIMESTRE                           ###
################################################################################

# Las diferencias se calculan por municipio ANTES de summarise(): dentro de summarise()
# un nombre ya resumido (como suc_bienestar) pasa a ser el total y no la columna.
totales <- obs |>
  mutate(dif_mun = abs(suc_bienestar - suc_bienestar_obs)) |>
  group_by(periodo) |>
  summarise(
    fuente_banjercito    = paste(sort(setdiff(unique(fuente_banjercito), c(NA, ""))), collapse = "/"),
    fuente_obs           = paste(sort(setdiff(unique(fuente_obs), c(NA, ""))), collapse = "/"),
    # Diferencia absoluta (sucursales que no coinciden), separada por estrato. Se usa el
    # valor absoluto para que diferencias de signo contrario no se cancelen.
    dif_abs_bansefi      = sum(dif_mun[bansefi %in% 1], na.rm = TRUE),
    dif_abs_sin_bansefi  = sum(dif_mun[bansefi %in% 0], na.rm = TRUE),
    mun_con_suc          = sum(suc_bienestar > 0, na.rm = TRUE),
    mun_con_suc_obs      = sum(suc_bienestar_obs > 0, na.rm = TRUE),
    mun_sin_dato         = sum(is.na(suc_bienestar)),
    n_banca_desarrollo   = sum(suc_bd_bdif, na.rm = TRUE),
    n_banjercito         = sum(suc_banjercito, na.rm = TRUE),
    n_bienestar          = sum(suc_bienestar, na.rm = TRUE),
    n_bienestar_obs      = sum(suc_bienestar_obs, na.rm = TRUE),
    .groups = "drop") |>
  mutate(dif_neta = n_bienestar - n_bienestar_obs) |>
  relocate(n_banca_desarrollo, n_banjercito, n_bienestar, n_bienestar_obs, dif_neta,
           .after = fuente_obs) |>
  mutate(sucursales_nuevas = n_bienestar - lag(n_bienestar))


################################################################################
###                     LLEGADA CON LA SERIE ALTERNATIVA                     ###
################################################################################

# REF-R51 Misma regla de persistencia que el script 05: primer trimestre de la ventana con
# sucursal y con sucursal también en el siguiente trimestre con dato.
llegada_persistente <- function(per, s) {
  for (i in which(per >= inicio_ventana & per <= fin_ventana & !is.na(s) & s > 0)) {
    siguientes <- which(seq_along(s) > i & !is.na(s))
    if (length(siguientes) > 0 && s[siguientes[1]] > 0) return(per[i])
  }
  NA_character_
}

llegada_obs <- obs |>
  filter(periodo >= linea_base, periodo <= verificacion) |>
  arrange(CVE_MUN, periodo) |>
  group_by(CVE_MUN) |>
  summarise(llegada_obs = llegada_persistente(periodo, suc_bienestar_obs), .groups = "drop")

comparacion <- universo |>
  filter(bansefi == 0) |>
  left_join(llegada_obs, by = "CVE_MUN")
stopifnot(nrow(comparacion) == 1981)

distintos <- comparacion |>
  filter(coalesce(llegada, "nunca") != coalesce(llegada_obs, "nunca")) |>
  transmute(CVE_MUN, llegada_serie_usada = coalesce(llegada, "nunca"),
            llegada_serie_obs = coalesce(llegada_obs, "nunca"))
cat("Municipios sin Bansefi cuya llegada cambia con la serie alternativa:", nrow(distintos), "\n")


################################################################################
###             LLEGADAS POR TRIMESTRE CON LAS TRES DEFINICIONES             ###
################################################################################

contar <- function(x, nombre) {
  tibble(periodo = x) |> filter(!is.na(periodo)) |> count(periodo, name = nombre)
}

llegadas <- contar(comparacion$llegada, "llegadas_persistencia") |>
  full_join(contar(comparacion$llegada_primera, "llegadas_primera_aparicion"), by = "periodo") |>
  full_join(contar(comparacion$llegada_obs, "llegadas_serie_obs"), by = "periodo")

validacion <- totales |>
  left_join(llegadas, by = "periodo") |>
  mutate(across(starts_with("llegadas_"), ~ ifelse(periodo >= inicio_ventana &
                                                    periodo <= fin_ventana,
                                                  coalesce(.x, 0L), NA_integer_)))

print(as.data.frame(validacion |>
        select(periodo, n_bienestar, n_bienestar_obs, dif_abs_bansefi, dif_abs_sin_bansefi,
               sucursales_nuevas, starts_with("llegadas_"))))

# REF-R52 Las llegadas totales deben ser 1,481 con la regla principal.
stopifnot(sum(validacion$llegadas_persistencia, na.rm = TRUE) == 1481)


################################################################################
###                         GUARDAMOS LOS RESULTADOS                         ###
################################################################################

write.csv(validacion, here("Clean_Data", "validacion_2022T1.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(distintos, here("Clean_Data", "validacion_2022T1_municipios_distintos.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: validacion_2022T1.csv y validacion_2022T1_municipios_distintos.csv")
