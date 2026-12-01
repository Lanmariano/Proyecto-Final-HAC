################################################################################
###                 17. ¿LLEGÓ MÁS A LOS MUNICIPIOS BISAGRA?                 ###
################################################################################

# Versión mínima (30-nov): solo lo que cita el reporte (sección 5.4).
#
# Pregunta: entre los municipios sin sucursal en 2021T2, ¿el Banco del Bienestar llegó
# más a los municipios DISPUTADOS ("bisagra") que a los bastiones de Morena o a los de
# oposición?
#
# Grupos (federal de diputados 2018 y 2021, coalición de Morena; umbral de 10 pp en el
# margen, exigido en LAS DOS elecciones):
#   bisagra     |margen| < 10 en las dos elecciones           <- grupo de interés
#   bastion     margen > +10 en las dos
#   oposicion   margen < -10 en las dos
#   inclinado   el resto (cerrado en una y holgado en otra, o cambió de lado). Referencia.
#
# Resultado: recibio_100 (0/100), los sin Bansefi con voto federal 2018 y 2021.
# Modelo: MCO con controles IM_2020, sin_banca_2019, log_pob y uyc; efectos fijos por estado;
# errores agrupados por estado (HC1 con ajuste por número de grupos); IC con t de Student y
# G - 1 grados de libertad. Se reportan los contrastes contra "inclinado" y los de
# bisagra - bastión y bisagra - oposición (el reporte cita bisagra - oposición).
#
# Asociación, no causalidad.
#
# Requiere: base_maestra_v2.csv (11) y voto_federal_morena.csv (14).
# Produce:  Output/tablas/tab22_llegada_bisagra.csv

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)

library(here)
here::i_am("Scripts/17_llegada_bisagra.R")
reporte <- here("Output", "tablas")
dir.create(reporte, showWarnings = FALSE, recursive = TRUE)


################################################################################
###                            1. DATOS Y GRUPOS                             ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
voto <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), encoding = "UTF-8", colClasses = c(CVE_MUN = "character"))
stopifnot(nrow(base) == 2469, !any(duplicated(voto$CVE_MUN)))

# Clasifica con dos márgenes (en pp) y un umbral.
clasificar <- function(m1, m2, u = 10) {
  g <- case_when(is.na(m1) | is.na(m2)     ~ NA_character_,
                 abs(m1) < u & abs(m2) < u ~ "bisagra",
                 m1 > u & m2 > u           ~ "bastion",
                 m1 < -u & m2 < -u         ~ "oposicion",
                 TRUE                      ~ "inclinado")
  factor(g, levels = c("inclinado", "bisagra", "bastion", "oposicion"))
}

datos <- base %>%
  filter(bansefi == 0) %>%
  left_join(voto %>% select(CVE_MUN, margen_coal_fed_2018, margen_coal_fed_2021), by = "CVE_MUN") %>%
  mutate(grupo = clasificar(margen_coal_fed_2018, margen_coal_fed_2021),
         recibio_100 = 100 * recibio_bin) %>%
  filter(!is.na(grupo))
cat("Municipios por grupo:\n"); print(table(datos$grupo))


################################################################################
###                          2. MODELO Y CONTRASTES                          ###
################################################################################

modelo <- lm(recibio_100 ~ grupo + IM_2020 + sin_banca_2019 + log_pob + uyc + factor(CVE_ENT),
             data = datos, na.action = na.fail)
V      <- sandwich::vcovCL(modelo, cluster = datos$CVE_ENT, type = "HC1", cadjust = TRUE)
g      <- length(unique(datos$CVE_ENT))
t_crit <- qt(0.975, df = g - 1)
b      <- coef(modelo)[colnames(V)]

# REF-R87 Cada contraste es un vector de pesos sobre los coeficientes.
pesos <- function(pos, neg = NULL) {
  x <- setNames(rep(0, length(b)), names(b))
  x[pos] <- 1
  if (!is.null(neg)) x[neg] <- -1
  x
}
contrastes <- list(
  "bisagra - inclinado"   = pesos("grupobisagra"),
  "bastion - inclinado"   = pesos("grupobastion"),
  "oposicion - inclinado" = pesos("grupooposicion"),
  "bisagra - bastion"     = pesos("grupobisagra", "grupobastion"),
  "bisagra - oposicion"   = pesos("grupobisagra", "grupooposicion"))

resultados <- bind_rows(lapply(names(contrastes), function(k) {
  x   <- contrastes[[k]]
  est <- sum(x * b)
  ee  <- sqrt(as.numeric(t(x) %*% V %*% x))
  data.frame(definicion = "Federal 2018 y 2021", respuesta = "recibio_100", contraste = k,
             coef = est, error_estandar = ee, ic95_inf = est - t_crit * ee,
             ic95_sup = est + t_crit * ee, p = 2 * pt(-abs(est / ee), df = g - 1),
             n = nobs(modelo), n_estados = g, n_bisagra = sum(datos$grupo == "bisagra"))
}))
print(resultados %>% mutate(across(where(is.numeric), ~ round(.x, 2))))


################################################################################
###                                3. GUARDAR                                ###
################################################################################

write.csv(resultados, file.path(reporte, "tab22_llegada_bisagra.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: tab22_llegada_bisagra.csv")
