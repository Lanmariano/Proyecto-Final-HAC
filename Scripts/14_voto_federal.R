################################################################################
###  14. VOTO FEDERAL POR MORENA (DIPUTADOS 2018 Y 2021) Y PRUEBA POLÍTICA   ###
################################################################################

# Construye el voto por Morena en la elección de diputados federales, por municipio, y lo
# usa como medida de APOYO a Morena. A diferencia del alcalde, existe también para los
# municipios de usos y costumbres, así que la prueba política puede incluir a los 1,981
# municipios sin Bansefi.
#
# No modifica base_maestra_v2: la une solo en memoria. Guarda:
#   voto_federal_morena.csv                       una fila por municipio (2,469)
#   Output/tablas/tab17_voto_federal.csv   regresiones
#
# REF-R69 Variables (en % del total de votos de la casilla, nulos incluidos):
#   voto_morena_fed_AAAA   Morena sola
#   voto_coal_fed_AAAA     coalición de Morena: 2018 Morena + PT + PES (Juntos Haremos
#                          Historia); 2021 Morena + PT + PVEM (Juntos Hacemos Historia).
#                          Incluye los votos marcados a la coalición.
#   margen_coal_fed_AAAA   coalición de Morena menos el bloque rival más votado (pp).
#                          2018: PAN-PRD-MC y PRI-PVEM-PANAL; 2021: PAN-PRI-PRD y MC.
#
# REF-R68 Fuente: elecRetrns (Magar), copia local en Raw_Data/datos_electoral/magar/elecRetrns: data/casillas/dip2018.csv
# y dip2021.csv (diputados federales por casilla) y ancillary/mun.yrs.csv (clave INE -> INEGI).
#
# REF-R71 Regresiones (MCO, efectos fijos por estado, errores agrupados por estado HC1 con ajuste,
# IC con t de Student y G - 1 grados de libertad, igual que generar_tablas.R). El voto
# entra por cada 10 puntos porcentuales.
#   F1  recibió sucursal, los 1,981 sin Bansefi, voto de la coalición 2021
#   F2  igual, en la muestra principal de 1,557
#   F3  igual que F1, con el voto de 2018
#   F4  igual que F1, más una indicadora de municipio competido (|margen 2021| < 10 pp)
#   F5  trimestre de llegada entre los 1,481 que recibieron, voto de la coalición 2021
#
# Requiere: base_maestra_v2.csv (script 11). Paquete: sandwich.

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)

library(here)
here::i_am("Scripts/14_voto_federal.R")
salida <- here("Output", "tablas")
dir.create(salida, showWarnings = FALSE, recursive = TRUE)

# Copia local del repositorio elecRetrns de Magar (idéntica a la de GitHub).
carpeta_elec <- here("Raw_Data", "datos_electoral", "magar", "elecRetrns")
archivos <- c(dip2018 = file.path(carpeta_elec, "data", "casillas", "dip2018.csv"),
              dip2021 = file.path(carpeta_elec, "data", "casillas", "dip2021.csv"),
              munyrs  = file.path(carpeta_elec, "ancillary", "mun.yrs.csv"))
stopifnot(all(file.exists(archivos)))


################################################################################
###                          1. VOTO POR MUNICIPIO                           ###
################################################################################

# Clave INE (ife) -> clave INEGI.
equivalencia <- read.csv(archivos["munyrs"]) %>%
  transmute(ife, CVE_MUN = sprintf("%05d", inegi)) %>%
  distinct(ife, .keep_all = TRUE)

# REF-R70 Suma las columnas por municipio. ife = 0 son casillas especiales sin municipio.
sumar <- function(archivo, columnas) {
  read.csv(archivo) %>%
    filter(ife > 0) %>%
    mutate(across(all_of(columnas), ~ as.numeric(.x))) %>%
    inner_join(equivalencia, by = "ife") %>%
    group_by(CVE_MUN) %>%
    summarise(across(all_of(columnas), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
}

v18 <- sumar(archivos["dip2018"], c("pan", "pri", "prd", "pvem", "pt", "mc", "pna", "morena",
                                    "pes", "pan.prd.mc", "pri.pvem.pna", "pt.morena.pes", "tot")) %>%
  transmute(CVE_MUN,
            voto_morena_fed_2018 = 100 * morena / tot,
            voto_coal_fed_2018   = 100 * (morena + pt + pes + pt.morena.pes) / tot,
            frente_2018          = 100 * (pan + prd + mc + pan.prd.mc) / tot,
            todos_2018           = 100 * (pri + pvem + pna + pri.pvem.pna) / tot,
            margen_coal_fed_2018 = voto_coal_fed_2018 - pmax(frente_2018, todos_2018)) %>%
  select(-frente_2018, -todos_2018)

v21 <- sumar(archivos["dip2021"], c("pan", "pri", "prd", "pvem", "pt", "mc", "morena",
                                    "pan.pri.prd", "pvem.pt.morena", "total")) %>%
  transmute(CVE_MUN,
            voto_morena_fed_2021 = 100 * morena / total,
            voto_coal_fed_2021   = 100 * (morena + pt + pvem + pvem.pt.morena) / total,
            va_2021              = 100 * (pan + pri + prd + pan.pri.prd) / total,
            mc_2021              = 100 * mc / total,
            margen_coal_fed_2021 = voto_coal_fed_2021 - pmax(va_2021, mc_2021)) %>%
  select(-va_2021, -mc_2021)

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
stopifnot(nrow(base) == 2469)

voto <- base %>% select(CVE_MUN) %>%
  left_join(v18, by = "CVE_MUN") %>%
  left_join(v21, by = "CVE_MUN") %>%
  mutate(competido_2021 = as.integer(abs(margen_coal_fed_2021) < 10))
stopifnot(nrow(voto) == 2469, !any(duplicated(voto$CVE_MUN)))

cat("Municipios con voto 2018:", sum(!is.na(voto$voto_coal_fed_2018)),
    "| 2021:", sum(!is.na(voto$voto_coal_fed_2021)), "de 2469\n")
cat("Usos y costumbres con voto 2021:",
    sum(!is.na(voto$voto_coal_fed_2021[base$uyc == 1])), "de", sum(base$uyc == 1), "\n")


################################################################################
###                              2. REGRESIONES                              ###
################################################################################

datos <- base %>%
  left_join(voto, by = "CVE_MUN") %>%
  mutate(coal_2021_10 = voto_coal_fed_2021 / 10,   # por cada 10 pp
         coal_2018_10 = voto_coal_fed_2018 / 10)

estimar <- function(id, descripcion, muestra, y, terminos, interes) {
  muestra <- muestra[complete.cases(muestra[, c(y, terminos)]), ]
  modelo  <- lm(reformulate(c(terminos, "factor(CVE_ENT)"), response = y), data = muestra)
  vcov    <- sandwich::vcovCL(modelo, cluster = muestra$CVE_ENT, type = "HC1", cadjust = TRUE)
  g       <- length(unique(muestra$CVE_ENT))
  t_crit  <- qt(0.975, df = g - 1)
  ee      <- sqrt(diag(vcov)[interes])
  escala  <- if (y == "recibio_bin") 100 else 1     # pp para la llegada; trimestres para la fecha
  data.frame(modelo = id, descripcion, resultado = y, variable = interes,
             coef = escala * unname(coef(modelo)[interes]), error_estandar = escala * unname(ee),
             ic95_inf = escala * unname(coef(modelo)[interes] - t_crit * ee),
             ic95_sup = escala * unname(coef(modelo)[interes] + t_crit * ee),
             unidad = if (y == "recibio_bin") "pp" else "trimestres",
             n = nobs(modelo), n_estados = g, r2 = summary(modelo)$r.squared, row.names = NULL)
}

necesidad <- c("IM_2020", "sin_banca_2019", "log_pob")
sin_bansefi <- datos %>% filter(bansefi == 0)
principal   <- sin_bansefi %>% filter(!is.na(morena_alcalde))
recibieron  <- sin_bansefi %>% filter(recibio_bin == 1)

resultados <- bind_rows(
  estimar("F1", "Los 1,981 sin Bansefi; voto de la coalición de Morena 2021 (por 10 pp)",
          sin_bansefi, "recibio_bin", c("coal_2021_10", necesidad, "uyc"), c("coal_2021_10", "uyc")),
  estimar("F2", "Muestra principal de 1,557; voto de la coalición de Morena 2021 (por 10 pp)",
          principal, "recibio_bin", c("coal_2021_10", necesidad), "coal_2021_10"),
  estimar("F3", "Los 1,981 sin Bansefi; voto de la coalición de Morena 2018 (por 10 pp)",
          sin_bansefi, "recibio_bin", c("coal_2018_10", necesidad, "uyc"), "coal_2018_10"),
  estimar("F4", "Los 1,981 sin Bansefi; voto 2021 y municipio competido (|margen| < 10 pp)",
          sin_bansefi, "recibio_bin", c("coal_2021_10", "competido_2021", necesidad, "uyc"),
          c("coal_2021_10", "competido_2021")),
  estimar("F5", "Trimestre de llegada entre los 1,481 que recibieron; voto 2021 (por 10 pp)",
          recibieron, "trim_llegada", c("coal_2021_10", necesidad, "uyc"), "coal_2021_10")
)

print(resultados %>% mutate(across(where(is.numeric), ~ round(.x, 2))))


################################################################################
###                                3. GUARDAR                                ###
################################################################################

write.csv(voto %>% mutate(across(where(is.double), ~ round(.x, 3))),
          here("Clean_Data", "voto_federal_morena.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resultados, file.path(salida, "tab17_voto_federal.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: voto_federal_morena.csv y ", file.path(salida, "tab17_voto_federal.csv"))
