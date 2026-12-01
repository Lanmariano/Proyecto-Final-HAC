################################################################################
###          22. MODELO PRINCIPAL: LA ECUACIÓN DE LA SECCIÓN 4               ###
################################################################################

# Estimamos el modelo lineal de probabilidad de la sección 4 del reporte y guardamos
# todos sus coeficientes, no solo el de interés. Seguimos el capítulo 11.1 de Hanck,
# Arnold, Gerber y Schmelzer, Introduction to Econometrics with R:
# https://www.econometrics-with-r.org/11.1-binary-dependent-variables-and-the-linear-probability-model.html
# Ahí el modelo se estima con lm() y los coeficientes se reportan con coeftest() y un
# estimador robusto de la varianza. Nosotros usamos vcovCL() para agrupar por estado
# (Zeileis, Köll y Graham, 2020, Journal of Statistical Software 95(1)).
#
# Tres modelos, cada uno con la población en logaritmo y en deciles:
#   recmod1  necesidad      1,981 municipios sin Bansefi
#   recmod2  competencia    1,974 con voto federal 2021
#   recmod3  alcalde        1,557 con alcalde de partido
#
# Requiere: base_maestra_v2.csv (script 11) y voto_federal_morena.csv (script 14).
# Guarda:   Output/tablas/tab11_modelo_principal.csv  (coeficientes)
#           Output/tablas/tab11b_ajuste_modelo.csv    (n y R² con y sin población)

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "sandwich", "lmtest")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(sandwich)
library(lmtest)

library(here)
here::i_am("Scripts/22_modelo_principal.R")
salida <- here("Output", "tablas")
dir.create(salida, showWarnings = FALSE, recursive = TRUE)


################################################################################
###                              1. LOS DATOS                                ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8",
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
voto <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), colClasses = c(CVE_MUN = "character"))

# municipios sin sucursal de Bansefi en 2021T2
datos <- base %>%
  filter(bansefi == 0) %>%
  left_join(voto %>% select(CVE_MUN, voto_coal_fed_2021, margen_coal_fed_2021), by = "CVE_MUN") %>%
  mutate(log_pob        = log(POB_TOT),
         dec_pob        = factor(ntile(POB_TOT, 10)),
         coal_2021_10   = voto_coal_fed_2021 / 10,
         competido_2021 = as.numeric(abs(margen_coal_fed_2021) < 10))

head(datos[, c("recibio_bin", "IM_2020", "sin_banca_2019", "uyc", "log_pob")])
summary(datos[, c("recibio_bin", "IM_2020", "sin_banca_2019", "uyc", "log_pob")])

competencia <- datos %>% filter(!is.na(margen_coal_fed_2021))
alcalde     <- datos %>% filter(!is.na(morena_alcalde))

nrow(datos); nrow(competencia); nrow(alcalde)


################################################################################
###                    2. LOS MODELOS (POBLACIÓN EN LOG)                     ###
################################################################################

recmod1 <- lm(recibio_bin ~ IM_2020 + sin_banca_2019 + uyc + log_pob + factor(CVE_ENT),
              data = datos)
recmod2 <- lm(recibio_bin ~ competido_2021 + coal_2021_10 + IM_2020 + sin_banca_2019 + uyc +
                log_pob + factor(CVE_ENT), data = competencia)
recmod3 <- lm(recibio_bin ~ morena_alcalde_mayoria + IM_2020 + sin_banca_2019 + log_pob +
                factor(CVE_ENT), data = alcalde)


################################################################################
###                  3. LOS MODELOS (POBLACIÓN EN DECILES)                   ###
################################################################################

recmod1_dec <- lm(recibio_bin ~ IM_2020 + sin_banca_2019 + uyc + dec_pob + factor(CVE_ENT),
                  data = datos)
recmod2_dec <- lm(recibio_bin ~ competido_2021 + coal_2021_10 + IM_2020 + sin_banca_2019 + uyc +
                    dec_pob + factor(CVE_ENT), data = competencia)
recmod3_dec <- lm(recibio_bin ~ morena_alcalde_mayoria + IM_2020 + sin_banca_2019 + dec_pob +
                    factor(CVE_ENT), data = alcalde)


################################################################################
###                 4. MISMOS MODELOS SIN POBLACIÓN (PARA EL R²)             ###
################################################################################

recmod1_sin <- lm(recibio_bin ~ IM_2020 + sin_banca_2019 + uyc + factor(CVE_ENT), data = datos)
recmod2_sin <- lm(recibio_bin ~ competido_2021 + coal_2021_10 + IM_2020 + sin_banca_2019 + uyc +
                    factor(CVE_ENT), data = competencia)
recmod3_sin <- lm(recibio_bin ~ morena_alcalde_mayoria + IM_2020 + sin_banca_2019 +
                    factor(CVE_ENT), data = alcalde)


################################################################################
###        REF-R104 5. COEFICIENTES CON ERRORES AGRUPADOS POR ESTADO         ###
################################################################################

# Como en el libro, coeftest() con un estimador robusto de la varianza; aquí agrupado por
# estado (HC1). Con 32 estados usamos la t con 32 - 1 = 31 grados de libertad.
# Los coeficientes se multiplican por 100 para leerlos en puntos porcentuales (pp).

coeficientes <- function(modelo, datos_modelo, nombre, poblacion) {
  v      <- vcovCL(modelo, cluster = ~CVE_ENT, type = "HC1")
  gl     <- length(unique(datos_modelo$CVE_ENT)) - 1
  prueba <- coeftest(modelo, vcov. = v, df = gl)
  ic     <- coefci(modelo, vcov. = v, df = gl)
  filas  <- !grepl("Intercept|CVE_ENT|dec_pob", rownames(prueba))
  data.frame(modelo            = nombre,
             poblacion         = poblacion,
             termino           = rownames(prueba)[filas],
             coef_pp           = 100 * prueba[filas, 1],
             error_estandar_pp = 100 * prueba[filas, 2],
             ic95_inf_pp       = 100 * ic[filas, 1],
             ic95_sup_pp       = 100 * ic[filas, 2],
             p                 = prueba[filas, 4],
             row.names = NULL)
}

coeftest(recmod1, vcov. = vcovCL(recmod1, cluster = ~CVE_ENT, type = "HC1"), df = 31)

tab11 <- rbind(
  coeficientes(recmod1,     datos,       "N. Necesidad",   "log"),
  coeficientes(recmod1_dec, datos,       "N. Necesidad",   "deciles"),
  coeficientes(recmod2,     competencia, "C. Competencia", "log"),
  coeficientes(recmod2_dec, competencia, "C. Competencia", "deciles"),
  coeficientes(recmod3,     alcalde,     "A. Alcalde",     "log"),
  coeficientes(recmod3_dec, alcalde,     "A. Alcalde",     "deciles"))


################################################################################
###                        REF-R105 6. AJUSTE: N Y R²                        ###
################################################################################

tab11b <- data.frame(
  modelo           = rep(c("N. Necesidad", "C. Competencia", "A. Alcalde"), each = 2),
  poblacion        = rep(c("log", "deciles"), 3),
  n                = c(nobs(recmod1), nobs(recmod1_dec), nobs(recmod2), nobs(recmod2_dec),
                       nobs(recmod3), nobs(recmod3_dec)),
  r2               = c(summary(recmod1)$r.squared, summary(recmod1_dec)$r.squared,
                       summary(recmod2)$r.squared, summary(recmod2_dec)$r.squared,
                       summary(recmod3)$r.squared, summary(recmod3_dec)$r.squared),
  r2_sin_poblacion = rep(c(summary(recmod1_sin)$r.squared, summary(recmod2_sin)$r.squared,
                           summary(recmod3_sin)$r.squared), each = 2))


################################################################################
###                              7. GUARDAMOS                                ###
################################################################################

write.csv(tab11,  file.path(salida, "tab11_modelo_principal.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab11b, file.path(salida, "tab11b_ajuste_modelo.csv"),   row.names = FALSE, fileEncoding = "UTF-8")

print(tab11 %>% mutate(across(where(is.numeric), ~ round(.x, 2))))
print(tab11b %>% mutate(across(where(is.numeric), ~ round(.x, 3))))
