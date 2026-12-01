################################################################################
### 05. SUCURSALES DEL BANCO DEL BIENESTAR: ESTRATO Y LLEGADA POR MUNICIPIO  ###
################################################################################

# Reglas acordadas (24-nov-2026):
#   - Universo: los 2,469 municipios de clean_base_marginacion (CONAPO 2020).
#   - REF-R08 Línea base: 2021T2. Estrato Bansefi = tenía al menos una sucursal en 2021T2.
#   - REF-R09 Ventana de llegada: 2021T3 a 2024T1. 2024T2 solo sirve para verificar la
#     persistencia de una llegada en 2024T1; no abre llegadas.
#   - REF-R10 Llegada (regla principal, "persistente"): primer trimestre de la ventana con al
#     menos una sucursal Y con sucursal también en el siguiente trimestre con dato.
#   - REF-R11 Llegada (robustez, "primera"): primer trimestre de la ventana con al menos una
#     sucursal, sin exigir persistencia.
#   - Las 11 aperturas de la CDMX en 2021T3 cuentan en 2021T3.
#   - Los municipios del estrato Bansefi no tienen fecha de llegada: para ellos se
#     miden las sucursales nuevas.
#   - REF-R12 NA no es cero. Si hay NA en la línea base, el municipio sale del análisis de
#     llegada; si hay NA después, se marca para revisar a mano.
#   - Las caídas a cero (por ejemplo, las 9 de 2021T4) se marcan para revisar.
#
# REF-R07 Variable de sucursales: suc_bienestar (CNBV, banca de desarrollo menos Banjército),
# procesada por Álvarez Flores, Barba e Islas (2026).
#
# Referencia de Lan (sin Oaxaca): 1,899 municipios; 456 Bansefi; 1,443 sin Bansefi, de
# los cuales 1,272 recibieron sucursal y 171 nunca. Oaxaca: 570; 32 Bansefi; 209 y 329.

################################################################################
###                             PAQUETES Y RUTAS                             ###
################################################################################

if (!requireNamespace('pacman', quietly = TRUE)) install.packages('pacman')
pacman::p_load(dplyr, tidyr, stringr, here)
here::i_am('Scripts/05_sucursales_llegada.R')

linea_base     <- "2021Q2"
inicio_ventana <- "2021Q3"
fin_ventana    <- "2024Q1"
verificacion   <- "2024Q2"   # solo para comprobar la persistencia de 2024Q1


################################################################################
###                      IMPORTAMOS LAS BASES DE DATOS                       ###
################################################################################

# Universo: clean_base_marginacion (CVE_MUN siempre como texto de 5 caracteres).
universo <- read.csv(here("Clean_Data", "clean_base_marginacion.csv"), encoding = "UTF-8",
                     colClasses = c(CVE_MUN = "character")) |>
  select(CVE_MUN)
stopifnot(nrow(universo) == 2469, all(nchar(universo$CVE_MUN) == 5))

suc <- read.csv(here("Raw_Data", "datos_sucursales_bienestar", "sucursales_bienestar.csv"), fileEncoding = "UTF-8-BOM",
                colClasses = c(cve_mun = "character", periodo = "character"))

# Trimestres que usamos: de la línea base a la verificación.
periodos <- sort(unique(suc$periodo))
periodos <- periodos[periodos >= linea_base & periodos <= verificacion]

# Panel municipio x trimestre, solo con municipios del universo. complete() asegura
# que exista cada combinación; si falta en la fuente, queda NA (no cero).
panel <- suc |>
  filter(periodo %in% periodos) |>
  transmute(CVE_MUN = cve_mun, periodo, suc = suc_bienestar) |>
  right_join(universo |> crossing(periodo = periodos), by = c("CVE_MUN", "periodo")) |>
  arrange(CVE_MUN, periodo)


################################################################################
###                          LLEGADA POR MUNICIPIO                           ###
################################################################################

# Para cada municipio recorremos sus trimestres en orden.
llegada_municipio <- function(per, s) {
  base <- s[per == linea_base]
  en_ventana <- per >= inicio_ventana & per <= fin_ventana

  # Primera aparición: primer trimestre de la ventana con sucursal (> 0).
  idx_primera <- which(en_ventana & !is.na(s) & s > 0)[1]

  # Persistente: además, el siguiente trimestre CON DATO también tiene sucursal.
  idx_persist <- NA_integer_
  for (i in which(en_ventana & !is.na(s) & s > 0)) {
    siguientes <- which(seq_along(s) > i & !is.na(s))
    if (length(siguientes) > 0 && s[siguientes[1]] > 0) { idx_persist <- i; break }
  }

  # Caídas a cero: tenía sucursal en t-1 y 0 en t (dentro del periodo observado).
  caidas <- which(c(FALSE, head(!is.na(s) & s > 0, -1)) & !is.na(s) & s == 0)
  vuelve <- if (length(caidas) > 0) any(!is.na(s[(caidas[1] + 1):length(s)]) &
                                          s[(caidas[1] + 1):length(s)] > 0) else NA

  tibble(
    suc_2021T2      = base,
    suc_2024T1      = s[per == fin_ventana],
    llegada         = if (is.na(idx_persist)) NA_character_ else per[idx_persist],
    llegada_primera = if (is.na(idx_primera)) NA_character_ else per[idx_primera],
    n_na            = sum(is.na(s)),
    periodos_na     = paste(per[is.na(s)], collapse = " "),
    caida_periodo   = if (length(caidas) > 0) per[caidas[1]] else NA_character_,
    caida_vuelve    = vuelve
  )
}

llegadas <- panel |>
  group_by(CVE_MUN) |>
  reframe(llegada_municipio(periodo, suc)) |>
  mutate(
    # REF-R13 Estrato a priori (NA si no hay dato en la línea base).
    bansefi = case_when(is.na(suc_2021T2) ~ NA_integer_,
                        suc_2021T2 > 0 ~ 1L,
                        TRUE ~ 0L),
    # Los municipios Bansefi no tienen fecha de llegada.
    llegada         = ifelse(bansefi %in% 1L, NA, llegada),
    llegada_primera = ifelse(bansefi %in% 1L, NA, llegada_primera),
    # Resumen de la situación de cada municipio.
    situacion = case_when(is.na(bansefi) ~ "Sin dato en línea base",
                          bansefi == 1   ~ "Bansefi (ya tenía en 2021T2)",
                          !is.na(llegada) ~ "Recibió sucursal",
                          TRUE ~ "Nunca (hasta 2024T1)"),
    recibio = case_when(bansefi %in% 0L ~ as.integer(!is.na(llegada)), TRUE ~ NA_integer_),
    # Sucursales nuevas netas entre la línea base y el fin de la ventana.
    suc_nuevas = suc_2024T1 - suc_2021T2,
    # Marcas para revisión a mano.
    revisar = case_when(n_na > 0 ~ paste("NA en", periodos_na),
                        !is.na(caida_periodo) & caida_vuelve ~
                          paste("Cae a 0 en", caida_periodo, "y vuelve (probable hueco del dato)"),
                        !is.na(caida_periodo) ~ paste("Cae a 0 en", caida_periodo, "y no vuelve"),
                        !is.na(llegada_primera) & is.na(llegada) ~
                          "Llegada sin persistencia (solo cuenta en robustez)",
                        TRUE ~ NA_character_),
    # Orden numérico del trimestre de llegada (1 = 2021T3, ..., 11 = 2024T1).
    trim_llegada = match(llegada, periodos[periodos >= inicio_ventana & periodos <= fin_ventana]),
    oaxaca = as.integer(str_sub(CVE_MUN, 1, 2) == "20")
  ) |>
  select(CVE_MUN, oaxaca, bansefi, situacion, recibio, llegada, trim_llegada,
         llegada_primera, suc_2021T2, suc_2024T1, suc_nuevas, revisar)


################################################################################
###                              COMPROBACIONES                              ###
################################################################################

stopifnot(nrow(llegadas) == 2469, !any(duplicated(llegadas$CVE_MUN)))

# REF-R14 Conteos contra la referencia de Lan.
conteos <- llegadas |>
  mutate(grupo = ifelse(oaxaca == 1, "Oaxaca", "Sin Oaxaca")) |>
  group_by(grupo) |>
  # Los nombres empiezan con n_ para no pisar las columnas bansefi y recibio, que
  # summarise() todavía necesita para los cálculos siguientes.
  summarise(municipios = n(),
            n_bansefi = sum(bansefi == 1, na.rm = TRUE),
            n_sin_bansefi = sum(bansefi == 0, na.rm = TRUE),
            n_recibio = sum(recibio == 1, na.rm = TRUE),
            n_nunca = sum(recibio == 0, na.rm = TRUE),
            n_recibio_robustez = sum(bansefi == 0 & !is.na(llegada_primera), na.rm = TRUE),
            suc_nuevas_netas = sum(suc_nuevas, na.rm = TRUE))
print(as.data.frame(conteos))

# Llegadas por trimestre (regla principal y robustez).
print(llegadas |> count(llegada) |> rename(persistente = n) |>
        full_join(llegadas |> count(llegada_primera) |> rename(llegada = llegada_primera,
                                                                 primera = n),
                  by = "llegada"), n = Inf)

# REF-R15 Casos para revisar a mano.
cat("\nMunicipios para revisar a mano:", sum(!is.na(llegadas$revisar)), "\n")
print(llegadas |> filter(!is.na(revisar)) |>
        select(CVE_MUN, situacion, llegada, llegada_primera, revisar), n = Inf)


################################################################################
###                         GUARDAMOS LOS RESULTADOS                         ###
################################################################################

write.csv(llegadas, here("Clean_Data", "sucursales_llegada.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Listo: sucursales_llegada.csv")
