################################################################################
###               16. REGRESIÓN LINEAL SIMPLE CONTRA MÚLTIPLE                ###
################################################################################

# REF-R86 Para cada relación principal compara:
#   Simple    y ~ x, sin controles ni efectos fijos (errores robustos HC1). Se reporta
#             también la correlación de Pearson r.
#   Múltiple  y ~ x + marginación + banca + log(población) + usos y costumbres (cuando
#             aplica) + efectos fijos por estado (errores agrupados por estado, HC1 con
#             ajuste, t con G - 1 grados de libertad), como en el resto de las tablas.
#   Deciles   igual que múltiple, pero la población entra como 10 deciles en lugar de su
#             logaritmo (prueba de forma funcional; con deciles, "sin banca" deja de ser
#             significativo).
#
# Relaciones (coeficientes en puntos porcentuales; recibió sucursal va de 0 a 100):
#   1  Recibió sucursal ~ sin banca comercial en 2019             (1,981 sin Bansefi)
#   2  Recibió sucursal ~ índice de marginación (+10 puntos = menos marginado)
#   3  Recibió sucursal ~ alcalde de Morena la mayor parte de la ventana  (1,557)
#   4  Recibió sucursal ~ voto federal coalición de Morena 2021 (+10 pp)
#   5  Recibió sucursal ~ municipio competido en la federal 2021 (margen < 10 pp)
#      (controla además el voto de la coalición 2021, como el modelo F4 del script 14)
#   6  Cambio en el voto de la coalición 2021->2024 ~ recibió sucursal (0/1)
#
# No modifica la base maestra. Guarda:
#   Output/tablas/tab19_simple_vs_multiple.csv
# (La figura de este cuadro la hace 21_figuras_finales.R: fig14.)
#
# Requiere: base_maestra_v2.csv (11), voto_federal_morena.csv (14) y
# voto_federal_2024.csv (15). Paquetes: sandwich.

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)

library(here)
here::i_am("Scripts/16_simple_vs_multiple.R")
reporte <- here("Output", "tablas")
dir.create(reporte, showWarnings = FALSE, recursive = TRUE)


################################################################################
###                                 1. DATOS                                 ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
v21 <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), colClasses = c(CVE_MUN = "character"))
v24 <- read.csv(here("Clean_Data", "voto_federal_2024.csv"), colClasses = c(CVE_MUN = "character"))

datos <- base %>%
  left_join(v21 %>% select(CVE_MUN, voto_coal_fed_2021, competido_2021), by = "CVE_MUN") %>%
  left_join(v24 %>% select(CVE_MUN, cambio_coal_2021_2024), by = "CVE_MUN") %>%
  filter(bansefi == 0) %>%
  mutate(recibio_100 = 100 * recibio_bin,       # para leer en puntos porcentuales
         im_10       = IM_2020 / 10,            # por cada 10 puntos del índice
         coal_2021_10 = voto_coal_fed_2021 / 10,
         dec_pob = factor(ntile(POB_TOT, 10)))     # población en deciles (prueba)
stopifnot(nrow(datos) == 1981)
principal <- datos %>% filter(!is.na(morena_alcalde))
stopifnot(nrow(principal) == 1557)


################################################################################
###                      2. FUNCIÓN: SIMPLE Y MÚLTIPLE                       ###
################################################################################

comparar <- function(id, etiqueta, muestra, y, x, controles) {
  muestra <- muestra[complete.cases(muestra[, c(y, x, controles)]), ]

  # Simple: y ~ x, errores robustos.
  simple <- lm(reformulate(x, response = y), data = muestra)
  v_s    <- sandwich::vcovHC(simple, type = "HC1")
  ee_s   <- sqrt(v_s[x, x])
  t_s    <- qt(0.975, df = nobs(simple) - 2)

  # Múltiple: con controles y efectos fijos por estado, errores agrupados por estado.
  multiple <- lm(reformulate(c(x, controles, "factor(CVE_ENT)"), response = y), data = muestra)
  v_m      <- sandwich::vcovCL(multiple, cluster = muestra$CVE_ENT, type = "HC1", cadjust = TRUE)
  ee_m     <- sqrt(v_m[x, x])
  t_m      <- qt(0.975, df = length(unique(muestra$CVE_ENT)) - 1)

  # Deciles: igual que múltiple, con la población en deciles en vez de log(población).
  ctrl_dec <- c(sub("^log_pob$", "dec_pob", controles))
  deciles  <- lm(reformulate(c(x, ctrl_dec, "factor(CVE_ENT)"), response = y), data = muestra)
  v_d      <- sandwich::vcovCL(deciles, cluster = muestra$CVE_ENT, type = "HC1", cadjust = TRUE)
  ee_d     <- sqrt(v_d[x, x])

  data.frame(
    relacion = id, etiqueta, resultado = y, variable = x, n = nrow(muestra),
    r_pearson = cor(muestra[[y]], muestra[[x]]),
    coef_simple = coef(simple)[[x]], ic95_inf_simple = coef(simple)[[x]] - t_s * ee_s,
    ic95_sup_simple = coef(simple)[[x]] + t_s * ee_s, r2_simple = summary(simple)$r.squared,
    coef_multiple = coef(multiple)[[x]], ic95_inf_multiple = coef(multiple)[[x]] - t_m * ee_m,
    ic95_sup_multiple = coef(multiple)[[x]] + t_m * ee_m, r2_multiple = summary(multiple)$r.squared,
    coef_deciles = coef(deciles)[[x]], ic95_inf_deciles = coef(deciles)[[x]] - t_m * ee_d,
    ic95_sup_deciles = coef(deciles)[[x]] + t_m * ee_d,
    row.names = NULL)
}

ctrl_necesidad <- c("im_10", "sin_banca_2019", "log_pob")
sin_x <- function(x) setdiff(c(ctrl_necesidad, "uyc"), x)

resultados <- bind_rows(
  comparar(1, "Sin banca comercial en 2019", datos, "recibio_100", "sin_banca_2019",
           sin_x("sin_banca_2019")),
  comparar(2, "Índice de marginación +10 puntos (= menos marginado)", datos, "recibio_100",
           "im_10", sin_x("im_10")),
  comparar(3, "Alcalde de Morena la mayor parte de la ventana", principal, "recibio_100",
           "morena_alcalde_mayoria", ctrl_necesidad),
  comparar(4, "Voto federal coalición de Morena 2021 (+10 pp)", datos, "recibio_100",
           "coal_2021_10", c(ctrl_necesidad, "uyc")),
  comparar(5, "Municipio competido en la federal 2021", datos, "recibio_100",
           "competido_2021", c("coal_2021_10", ctrl_necesidad, "uyc")),
  comparar(6, "Premio: recibió sucursal → cambio del voto 2021-2024", datos,
           "cambio_coal_2021_2024", "recibio_bin", c(ctrl_necesidad, "uyc"))
)

print(resultados %>% mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
        select(relacion, n, r_pearson, coef_simple, ic95_inf_simple, ic95_sup_simple,
               coef_multiple, ic95_inf_multiple, ic95_sup_multiple,
               coef_deciles, ic95_inf_deciles, ic95_sup_deciles))

write.csv(resultados, file.path(reporte, "tab19_simple_vs_multiple.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
