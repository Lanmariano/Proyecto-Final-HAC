################################################################################
###                  15. LA SUCURSAL Y LA ELECCIÓN DE 2024                   ###
################################################################################

# Dos preguntas sobre la relación entre la expansión y la elección federal del 2-jun-2024:
#
# REF-R73 A. ¿Estrategia antes de la elección? Toda la ventana de llegada (2021T3-2024T1) es previa
#    a la elección. Aquí se mide:
#      A1  qué parte de las llegadas ocurrió en los 12 meses previos (2023T2-2024T1)
#      A2  correlación entre ser municipio competido en la federal de 2021 y el trimestre de
#          llegada, entre los que recibieron (el reporte cita r = -0.01)
#
# REF-R74 B. ¿Premio electoral? Si los municipios que recibieron sucursal cambiaron más su voto por
#    la coalición de Morena entre la federal de 2021 y la de 2024:
#      B1  cambio 2021->2024 (pp) ~ recibió sucursal, los 1,981 sin Bansefi
#      B2  igual, controlando el voto de 2021 (por regresión a la media)
#      B3  igual que B1, sin Oaxaca
#    (B1-B3 son los que usa la figura fig13 del script de figuras finales de Razo, pendiente)
#    REF-R75 Ojo: es una asociación. Las sucursales no se asignaron al azar y en 2024 Morena subió
#    en casi todo el país; los efectos fijos por estado absorben lo común a cada estado.
#
# Coalición de Morena: 2021 Morena + PT + PVEM; 2024 Morena + PT + PVEM (Sigamos Haciendo
# Historia), incluidos los votos marcados a la coalición. En % del total de votos.
#
# REF-R72 Fuente: elecRetrns (Magar), copia local en Raw_Data/datos_electoral/magar/elecRetrns:
#   data/casillas/dip2024-pre-trife.csv (diputados federales 2024 por casilla; trae la
#   clave INEGI). El voto 2021 sale de voto_federal_morena.csv (script 14).
#
# No modifica la base maestra. Guarda:
#   voto_federal_2024.csv                               una fila por municipio
#   Output/tablas/tab18_eleccion_2024.csv
#
# MCO con efectos fijos por estado, errores agrupados por estado (HC1 con ajuste), IC con t
# de Student y G - 1 grados de libertad, igual que el resto de las tablas.
#
# Requiere: base_maestra_v2.csv (11) y voto_federal_morena.csv (14). Paquete: sandwich.

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)

library(here)
here::i_am("Scripts/15_eleccion_2024.R")
salida <- here("Output", "tablas")
dir.create(salida, showWarnings = FALSE, recursive = TRUE)

carpeta_elec <- here("Raw_Data", "datos_electoral", "magar", "elecRetrns")
archivo_2024 <- file.path(carpeta_elec, "data", "casillas", "dip2024-pre-trife.csv")
stopifnot(file.exists(archivo_2024))

trimestres <- c("2021Q3", "2021Q4", "2022Q1", "2022Q2", "2022Q3", "2022Q4", "2023Q1",
                "2023Q2", "2023Q3", "2023Q4", "2024Q1")


################################################################################
###                    1. VOTO FEDERAL 2024 POR MUNICIPIO                    ###
################################################################################

columnas <- c("pan", "pri", "prd", "pvem", "pt", "mc", "morena", "pan.pri.prd",
              "pvem.pt.morena", "tot")

v24 <- read.csv(archivo_2024) %>%
  filter(!is.na(inegi), inegi > 0) %>%
  mutate(across(all_of(columnas), ~ as.numeric(.x)),
         CVE_MUN = sprintf("%05d", as.integer(inegi))) %>%
  group_by(CVE_MUN) %>%
  summarise(across(all_of(columnas), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
  transmute(CVE_MUN,
            voto_morena_fed_2024 = 100 * morena / tot,
            voto_coal_fed_2024   = 100 * (morena + pt + pvem + pvem.pt.morena) / tot,
            fuerza_2024          = 100 * (pan + pri + prd + pan.pri.prd) / tot,
            mc_2024              = 100 * mc / tot,
            margen_coal_fed_2024 = voto_coal_fed_2024 - pmax(fuerza_2024, mc_2024)) %>%
  select(-fuerza_2024, -mc_2024)

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
v21  <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), colClasses = c(CVE_MUN = "character"))
stopifnot(nrow(base) == 2469)

voto24 <- base %>% select(CVE_MUN) %>%
  left_join(v24, by = "CVE_MUN") %>%
  left_join(v21 %>% select(CVE_MUN, voto_coal_fed_2021, margen_coal_fed_2021, competido_2021),
            by = "CVE_MUN") %>%
  mutate(cambio_coal_2021_2024 = voto_coal_fed_2024 - voto_coal_fed_2021)
stopifnot(nrow(voto24) == 2469, !any(duplicated(voto24$CVE_MUN)))

cat("Municipios con voto 2024:", sum(!is.na(voto24$voto_coal_fed_2024)), "de 2469 |",
    "con cambio 2021-2024:", sum(!is.na(voto24$cambio_coal_2021_2024)), "\n")
cat("Cambio promedio de la coalición de Morena 2021 -> 2024:",
    round(mean(voto24$cambio_coal_2021_2024, na.rm = TRUE), 1), "pp\n")


################################################################################
###     2. A1: ¿CUÁNTAS LLEGADAS FUERON EN EL AÑO PREVIO A LA ELECCIÓN?      ###
################################################################################

recibieron <- base %>% filter(bansefi == 0, recibio_bin == 1)
previo <- c("2023Q2", "2023Q3", "2023Q4", "2024Q1")
a1 <- data.frame(
  modelo = "A1",
  descripcion = "Llegadas en los 12 meses previos a la elección (2023T2-2024T1)",
  llegadas_total = nrow(recibieron),
  llegadas_ultimo_anio = sum(recibieron$llegada %in% previo),
  pct_ultimo_anio = 100 * mean(recibieron$llegada %in% previo),
  pct_si_fuera_parejo = 100 * length(previo) / length(trimestres))
print(a1)


################################################################################
###                              3. REGRESIONES                              ###
################################################################################

datos <- base %>%
  left_join(voto24, by = "CVE_MUN")

estimar <- function(id, descripcion, muestra, y, terminos, interes, unidad) {
  muestra <- muestra[complete.cases(muestra[, c(y, terminos)]), ]
  modelo  <- lm(reformulate(c(terminos, "factor(CVE_ENT)"), response = y), data = muestra)
  vcov    <- sandwich::vcovCL(modelo, cluster = muestra$CVE_ENT, type = "HC1", cadjust = TRUE)
  g       <- length(unique(muestra$CVE_ENT))
  t_crit  <- qt(0.975, df = g - 1)
  ee      <- sqrt(diag(vcov)[interes])
  data.frame(modelo = id, descripcion, resultado = y, variable = interes,
             coef = unname(coef(modelo)[interes]), error_estandar = unname(ee),
             ic95_inf = unname(coef(modelo)[interes] - t_crit * ee),
             ic95_sup = unname(coef(modelo)[interes] + t_crit * ee),
             unidad, n = nobs(modelo), n_estados = g,
             media_resultado = mean(muestra[[y]]), r2 = summary(modelo)$r.squared,
             row.names = NULL)
}

necesidad   <- c("IM_2020", "sin_banca_2019", "log_pob")
sin_bansefi <- datos %>% filter(bansefi == 0)
recib       <- sin_bansefi %>% filter(recibio_bin == 1)

# A2: correlación simple, sin controles, entre los que recibieron y tienen voto 2021.
recib_voto <- recib %>% filter(!is.na(competido_2021))
a2 <- data.frame(
  modelo = "A2",
  descripcion = "Correlación entre municipio competido 2021 y trimestre de llegada (los que recibieron)",
  resultado = "trim_llegada", variable = "competido_2021",
  r_pearson = cor(recib_voto$trim_llegada, recib_voto$competido_2021),
  p = cor.test(recib_voto$trim_llegada, recib_voto$competido_2021)$p.value,
  n = nrow(recib_voto))
print(a2)

resultados <- bind_rows(
  estimar("B1", "Cambio en el voto de la coalición de Morena 2021->2024 ~ recibió sucursal",
          sin_bansefi, "cambio_coal_2021_2024", c("recibio_bin", necesidad, "uyc"),
          "recibio_bin", "pp de voto"),
  estimar("B2", "Igual que B1, controlando el voto de la coalición en 2021",
          sin_bansefi, "cambio_coal_2021_2024",
          c("recibio_bin", "voto_coal_fed_2021", necesidad, "uyc"), "recibio_bin", "pp de voto"),
  estimar("B3", "Igual que B1, sin Oaxaca",
          sin_bansefi %>% filter(oaxaca == 0), "cambio_coal_2021_2024",
          c("recibio_bin", necesidad), "recibio_bin", "pp de voto")
)

print(resultados %>% mutate(across(where(is.numeric), ~ round(.x, 2))))


################################################################################
###                                4. GUARDAR                                ###
################################################################################

write.csv(voto24 %>% select(CVE_MUN, voto_morena_fed_2024, voto_coal_fed_2024,
                            margen_coal_fed_2024, cambio_coal_2021_2024) %>%
            mutate(across(where(is.double), ~ round(.x, 3))),
          here("Clean_Data", "voto_federal_2024.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(bind_rows(a1 %>% mutate(across(everything(), as.character)),
                    a2 %>% mutate(across(everything(), as.character)),
                    resultados %>% mutate(across(everything(), as.character))),
          file.path(salida, "tab18_eleccion_2024.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Listo: voto_federal_2024.csv y ", file.path(salida, "tab18_eleccion_2024.csv"))
