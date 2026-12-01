################################################################################
###             08. BASE MAESTRA: 2,469 MUNICIPIOS (CONAPO 2020)             ###
################################################################################

# REF-R22 Todo se une a clean_base_marginacion con left_join por CVE_MUN (texto de 5
# caracteres). Nunca por nombre. Después de CADA unión se comprueba que sigan siendo
# exactamente 2,469 filas (si crece, hay claves duplicadas). Al final se guarda una
# tabla con las claves que no pegaron, por fuente, y una tabla de NA por columna.
#
# Requiere haber corrido antes:
#   05_sucursales_llegada.R  -> sucursales_llegada.csv
#   02_morena_poder_2021T2.R -> morena_poder_2021T2.csv
#   morena_municipal_2018_2024.R -> morena_ayuntamientos_2018_2024_ancho.csv
#
# Lo que NO entra aquí (va en archivo aparte, solo robustez): la marginación estimada
# 2021-2025 y la serie anual del IMN.

################################################################################
###                             PAQUETES Y RUTAS                             ###
################################################################################

if (!requireNamespace('pacman', quietly = TRUE)) install.packages('pacman')
pacman::p_load(dplyr, tidyr, stringr, here)
here::i_am('Scripts/08_base_maestra.R')

N_UNIVERSO <- 2469


################################################################################
###                            FUNCIONES DE APOYO                            ###
################################################################################

# Une `nueva` a `base` por CVE_MUN, comprueba que no cambie el número de filas y
# registra qué claves de la fuente no pegaron.
no_pegaron <- list()

unir <- function(base, nueva, fuente) {
  stopifnot(!any(duplicated(nueva$CVE_MUN)))
  resultado <- left_join(base, nueva, by = "CVE_MUN")
  if (nrow(resultado) != N_UNIVERSO) stop("La unión con ", fuente, " cambió el número de filas")
  fuera <- setdiff(nueva$CVE_MUN, base$CVE_MUN)
  sin_dato <- setdiff(base$CVE_MUN, nueva$CVE_MUN)
  no_pegaron[[fuente]] <<- tibble(fuente = fuente,
                                  CVE_MUN = c(fuera, sin_dato),
                                  tipo = c(rep("En la fuente, no en el universo", length(fuera)),
                                           rep("En el universo, no en la fuente", length(sin_dato))))
  cat(sprintf("%-28s filas: %d | de la fuente fuera del universo: %d | del universo sin dato: %d\n",
              fuente, nrow(resultado), length(fuera), length(sin_dato)))
  resultado
}

# Lee un CSV con CVE_MUN (o cve_mun) como texto.
leer <- function(ruta, clave = "CVE_MUN") {
  x <- read.csv(ruta, encoding = "UTF-8", colClasses = setNames("character", clave),
                check.names = FALSE)
  names(x)[1] <- str_remove(names(x)[1], "^\ufeff")
  x
}


################################################################################
###                                 UNIVERSO                                 ###
################################################################################

base <- leer(here("Clean_Data", "clean_base_marginacion.csv")) |>
  mutate(CVE_ENT = str_sub(CVE_MUN, 1, 2))     # como texto de 2 dígitos ("01")
stopifnot(nrow(base) == N_UNIVERSO, !any(duplicated(base$CVE_MUN)),
          all(nchar(base$CVE_MUN) == 5))


################################################################################
###                                 UNIONES                                  ###
################################################################################

# 3.1 Sucursales: estrato Bansefi y llegada (claves vigentes; pegan directo).
sucursales <- leer(here("Clean_Data", "sucursales_llegada.csv")) |> select(-oaxaca)
base <- unir(base, sucursales, "Sucursales (llegada)")

# REF-R23 3.2 Acceso financiero previo: banca múltiple por 10 mil adultos, 2019T4. El panel usa
#     límites constantes: entra por el crosswalk (cve_mun vigente -> cve_estable).
#     Los municipios creados después toman el valor de su municipio padre.
crosswalk <- read.csv(here("Raw_Data", "datos_sucursales_bienestar", "crosswalk_municipios.csv"),
                      colClasses = "character", fileEncoding = "UTF-8-BOM", check.names = FALSE)
crosswalk <- crosswalk |> select(CVE_MUN = cve_mun, cve_estable)

encabezado <- names(read.csv(here("Raw_Data", "datos_sucursales_bienestar", "panel_municipio_uso.csv"),
                             fileEncoding = "UTF-8-BOM", nrows = 1, check.names = FALSE))
clases <- ifelse(encabezado %in% c("cve_mun", "periodo", "sucursales_bm", "sucursales_bm_pc"),
                 "character", "NULL")
banca <- read.csv(here("Raw_Data", "datos_sucursales_bienestar", "panel_municipio_uso.csv"),
                  colClasses = clases, check.names = FALSE, fileEncoding = "UTF-8-BOM")
banca <- banca |>
  filter(periodo == "2019Q4") |>
  transmute(cve_estable = cve_mun,
            suc_bm_pc_2019 = as.numeric(sucursales_bm_pc),
            sin_banca_2019 = as.integer(as.numeric(sucursales_bm) == 0))

banca_vigente <- crosswalk |>
  inner_join(banca, by = "cve_estable") |>
  select(-cve_estable)
base <- unir(base, banca_vigente, "Banca comercial 2019T4")

# REF-R24 3.3 Morena en el poder en 2021T2 (alcalde y gobernador en funciones).
poder <- leer(here("Clean_Data", "morena_poder_2021T2.csv"))
base <- unir(base, poder, "Morena en el poder 2021T2")

# REF-R25 3.4 Margen de Morena en elecciones de ayuntamiento 2018, 2021 y 2024.
#     Ojo: es de AYUNTAMIENTOS. Para un margen comparable en todos los municipios hay
#     que usar diputados federales (pendiente).
margen_ay <- leer(here("Clean_Data", "morena_ayuntamientos_2018_2024_ancho.csv")) |>
  select(CVE_MUN, starts_with("margen_morena_")) |>
  rename_with(~ str_replace(.x, "margen_morena_", "margen_morena_ay_"), -CVE_MUN)
base <- unir(base, margen_ay, "Margen Morena ayuntamientos")


################################################################################
###                          COMPROBACIONES FINALES                          ###
################################################################################

stopifnot(nrow(base) == N_UNIVERSO, !any(duplicated(base$CVE_MUN)))

# REF-R26 Tabla de NA por columna (solo las que tienen alguno).
na_por_columna <- tibble(columna = names(base), n_na = colSums(is.na(base))) |>
  filter(n_na > 0) |>
  mutate(motivo = case_when(
    str_detect(columna, "^llegada|^trim_llegada") ~
      "Municipios Bansefi (sin fecha de llegada) o que nunca recibieron sucursal",
    columna == "revisar" ~ "Sin observaciones (NA = nada que revisar)",
    str_detect(columna, "^alc_|^morena_alcalde") ~
      "Usos y costumbres, concejos o municipios sin elección 2016-2021T2",
    str_detect(columna, "^margen_morena_ay") ~
      "Sin elección de ayuntamiento ese año o Morena no compitió",
    str_detect(columna, "^recibio") ~ "Municipios del estrato Bansefi",
    TRUE ~ "Revisar"))
print(na_por_columna, n = Inf)

no_pegaron_tabla <- bind_rows(no_pegaron)
cat("\nClaves que no pegaron, por fuente:\n")
print(no_pegaron_tabla |> count(fuente, tipo))


################################################################################
###                         GUARDAMOS LOS RESULTADOS                         ###
################################################################################

write.csv(base, here("Clean_Data", "base_maestra.csv"), row.names = FALSE, fileEncoding = "UTF-8")
saveRDS(base, here("Clean_Data", "base_maestra.rds"))
write.csv(no_pegaron_tabla, here("Clean_Data", "base_maestra_claves_no_pegaron.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
write.csv(na_por_columna, here("Clean_Data", "base_maestra_NA_por_columna.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: base_maestra.csv / .rds y tablas de revisión")
