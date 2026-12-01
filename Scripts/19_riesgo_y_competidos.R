################################################################################
###      19. PANEL DE RIESGO: COMPETIDO X AÑO PREVIO, Y SENSIBILIDAD DE      ###
###                                COMPETIDOS                                ###
################################################################################

# Versión mínima (30-nov): solo lo que cita el reporte. No modifica la base ni los otros
# scripts.
#
# PARTE 1. Panel de riesgo (tiempo discreto): ¿la asociación con "competido" cambia en el
#   año previo a la elección?
#   Unidad: municipio x trimestre, de 2021T3 a 2024T1. Un municipio sin sucursal en
#   2021T2 está "en riesgo" desde 2021T3 hasta el trimestre en que recibe su primera
#   sucursal (inclusive). Los que nunca la reciben siguen en riesgo hasta 2024T1.
#   Resultado: llega = 100 en el trimestre de llegada, 0 en los trimestres previos.
#   Modelo lineal: llega ~ competido + competido x año previo + voto coalición 2021
#                  + IM_2020 + sin_banca_2019 + población + uyc
#                  + efectos fijos por trimestre + efectos fijos por estado.
#   Año previo = 2023T2-2024T1. El efecto principal del año previo lo absorben los efectos
#   fijos de trimestre. No se condiciona la muestra: entran todos los municipios mientras
#   no tengan sucursal (los 1,974 sin Bansefi con voto federal 2021).
#     I1  población en logaritmo
#     I2  población en deciles (prueba de forma funcional)
#
# PARTE 2. Sensibilidad de "municipio competido" (especificación F4 de la tabla 17:
#   recibió ~ voto coalición 2021 + competido + necesidad + uyc + efectos fijos por estado,
#   en los 1,981 sin Bansefi).
#     S1  Umbrales del margen: 5, 10 y 15 pp
#     S3  Wild cluster bootstrap-t por estado (pesos de Webb, 9,999 réplicas, hipótesis
#         nula impuesta): valor p alternativo al de la t con 31 grados de libertad
#     S4  Umbral de 10 pp con la población en deciles en lugar de su logaritmo
#   (Quitar un estado a la vez está en 18_figuras_extra.R, tab24.)
#
# Errores agrupados por estado (HC1 con ajuste), t con G - 1 grados de libertad.
#
# Guarda en Output/tablas/:
#   tab20_competido_anio_previo_panel.csv, tab21_sensibilidad_competidos.csv
#
# Requiere: base_maestra_v2.csv (11) y voto_federal_morena.csv (14). Paquete: sandwich.

################################################################################
###                           0. PAQUETES Y RUTAS                            ###
################################################################################

paquetes <- c("dplyr", "tidyr", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(tidyr)

library(here)
here::i_am("Scripts/19_riesgo_y_competidos.R")
reporte <- here("Output", "tablas")
dir.create(reporte, showWarnings = FALSE, recursive = TRUE)
set.seed(20261129)

trimestres <- c("2021Q3", "2021Q4", "2022Q1", "2022Q2", "2022Q3", "2022Q4", "2023Q1",
                "2023Q2", "2023Q3", "2023Q4", "2024Q1")


################################################################################
###                                 1. DATOS                                 ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
voto <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), colClasses = c(CVE_MUN = "character"))
stopifnot(nrow(base) == 2469)

sin_bansefi <- base %>%
  filter(bansefi == 0) %>%
  left_join(voto %>% select(CVE_MUN, voto_coal_fed_2021, margen_coal_fed_2021), by = "CVE_MUN") %>%
  mutate(dec_pob = factor(ntile(POB_TOT, 10)))                 # población en deciles
stopifnot(nrow(sin_bansefi) == 1981)


################################################################################
###              2. FUNCIÓN DE ESTIMACIÓN CON ERRORES AGRUPADOS              ###
################################################################################

estimar <- function(datos, y, terminos, interes, efectos) {
  datos  <- datos[complete.cases(datos[, c(y, terminos)]), ]
  modelo <- lm(reformulate(c(terminos, efectos), response = y), data = datos)
  vcov   <- sandwich::vcovCL(modelo, cluster = datos$CVE_ENT, type = "HC1", cadjust = TRUE)
  g      <- length(unique(datos$CVE_ENT))
  t_crit <- qt(0.975, df = g - 1)
  b  <- unname(coef(modelo)[interes])
  ee <- unname(sqrt(vcov[interes, interes]))
  list(modelo = modelo, datos = datos,
       fila = data.frame(variable = interes, coef = b, error_estandar = ee,
                         ic95_inf = b - t_crit * ee, ic95_sup = b + t_crit * ee,
                         p_t = 2 * pt(-abs(b / ee), df = g - 1),
                         n = nrow(datos), n_estados = g, gl = g - 1,
                         r2 = summary(modelo)$r.squared))
}


################################################################################
###       REF-R90 3. PARTE 1: PANEL DE RIESGO, COMPETIDO X AÑO PREVIO        ###
################################################################################

# Una fila por municipio y trimestre en riesgo.
riesgo <- sin_bansefi %>%
  select(CVE_MUN, CVE_ENT, llegada, IM_2020, sin_banca_2019, log_pob, dec_pob, uyc,
         voto_coal_fed_2021, margen_coal_fed_2021) %>%
  crossing(orden = seq_along(trimestres)) %>%
  mutate(trimestre = trimestres[orden],
         orden_llegada = match(llegada, trimestres)) %>%
  filter(is.na(orden_llegada) | orden <= orden_llegada) %>%      # sale después de llegar
  mutate(llega_100 = 100 * as.integer(!is.na(orden_llegada) & orden == orden_llegada),
         previo = as.integer(orden >= 8),                        # 2023T2-2024T1
         competido_2021 = as.integer(abs(margen_coal_fed_2021) < 10),
         coal_2021_10 = voto_coal_fed_2021 / 10) %>%
  filter(!is.na(competido_2021))

# Comprobación: cada municipio con llegada tiene a lo más un 100.
stopifnot(all(tapply(riesgo$llega_100, riesgo$CVE_MUN, sum) <= 100))
cat("Municipios:", length(unique(riesgo$CVE_MUN)), "| observaciones municipio-trimestre:",
    nrow(riesgo), "\n")

interaccion <- function(id, poblacion) {
  modelo <- lm(reformulate(c("competido_2021", "competido_2021:previo", "coal_2021_10",
                             "IM_2020", "sin_banca_2019", poblacion, "uyc",
                             "factor(trimestre)", "factor(CVE_ENT)"), response = "llega_100"),
               data = riesgo)
  vcov   <- sandwich::vcovCL(modelo, cluster = riesgo$CVE_ENT, type = "HC1", cadjust = TRUE)
  g      <- length(unique(riesgo$CVE_ENT))
  t_crit <- qt(0.975, df = g - 1)
  terminos <- c("competido_2021", "competido_2021:previo")
  b  <- coef(modelo)[terminos]
  ee <- sqrt(diag(vcov)[terminos])
  data.frame(modelo = id, poblacion,
             termino = c("Competido, antes del año previo (2021T3-2023T1)",
                         "Competido x año previo (2023T2-2024T1), adicional"),
             coef = unname(b), error_estandar = unname(ee),
             ic95_inf = unname(b - t_crit * ee), ic95_sup = unname(b + t_crit * ee),
             p = unname(2 * pt(-abs(b / ee), df = g - 1)),
             n_obs = nobs(modelo), municipios = length(unique(riesgo$CVE_MUN)), n_estados = g,
             prob_base_previo_no_competido = mean(riesgo$llega_100[riesgo$previo == 1 &
                                                                   riesgo$competido_2021 == 0]),
             unidad = "pp de probabilidad trimestral de llegada")
}

tab20 <- bind_rows(interaccion("I1", "log_pob"), interaccion("I2", "dec_pob"))
print(tab20 %>% mutate(across(where(is.numeric), ~ round(.x, 3))))
write.csv(tab20, file.path(reporte, "tab20_competido_anio_previo_panel.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")


################################################################################
###        REF-R91 4. PARTE 2: SENSIBILIDAD DE "MUNICIPIO COMPETIDO"         ###
################################################################################

datos_f4 <- sin_bansefi %>%
  mutate(recibio_100 = 100 * recibio_bin, coal_2021_10 = voto_coal_fed_2021 / 10)
necesidad    <- c("IM_2020", "sin_banca_2019", "log_pob")
controles_f4 <- c("coal_2021_10", necesidad, "uyc")

# S1. Umbrales.
s1 <- bind_rows(lapply(c(5, 10, 15), function(k) {
  d <- datos_f4 %>% mutate(competido = as.integer(abs(margen_coal_fed_2021) < k))
  r <- estimar(d, "recibio_100", c("competido", controles_f4), "competido", "factor(CVE_ENT)")
  cbind(prueba = "S1", descripcion = paste0("Umbral |margen| < ", k, " pp"),
        r$fila, municipios_competidos = sum(r$datos$competido))
}))

d10 <- datos_f4 %>% mutate(competido = as.integer(abs(margen_coal_fed_2021) < 10))

# S3. Wild cluster bootstrap-t con la hipótesis nula impuesta (WCR), pesos de Webb.
base10 <- estimar(d10, "recibio_100", c("competido", controles_f4), "competido",
                  "factor(CVE_ENT)")
d      <- base10$datos
t_obs  <- base10$fila$coef / base10$fila$error_estandar
X      <- model.matrix(reformulate(c("competido", controles_f4, "factor(CVE_ENT)")), data = d)
X0     <- X[, colnames(X) != "competido", drop = FALSE]          # modelo restringido
y      <- d$recibio_100
ajuste0   <- lm.fit(X0, y)
y0_hat    <- ajuste0$fitted.values
u0        <- ajuste0$residuals
grupos    <- d$CVE_ENT
g_niveles <- sort(unique(grupos))
pesos_webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
idx    <- match(grupos, g_niveles)
XtXi   <- solve(crossprod(X))
j      <- which(colnames(X) == "competido")
G <- length(g_niveles); N <- nrow(X); K <- ncol(X)
ajuste_cl <- (G / (G - 1)) * ((N - 1) / (N - K))
t_boot <- replicate(9999, {
  w  <- sample(pesos_webb, G, replace = TRUE)[idx]
  yb <- y0_hat + u0 * w
  b  <- XtXi %*% crossprod(X, yb)
  e  <- as.vector(yb - X %*% b)
  s  <- rowsum(X * e, grupos)                      # scores por estado
  v  <- ajuste_cl * (XtXi %*% crossprod(s) %*% XtXi)
  b[j] / sqrt(v[j, j])
})
p_wild <- mean(abs(t_boot) >= abs(t_obs))
s3 <- data.frame(prueba = "S3", descripcion = "Wild cluster bootstrap-t por estado (WCR, Webb, 9,999 réplicas), umbral 10 pp",
                 variable = "competido", coef = base10$fila$coef, t = t_obs,
                 p_t31 = base10$fila$p_t, p_wild = p_wild, n_estados = G)

# S4. Umbral de 10 pp con la población en deciles.
r4 <- estimar(d10, "recibio_100", c("competido", sub("^log_pob$", "dec_pob", controles_f4)),
              "competido", "factor(CVE_ENT)")
s4 <- cbind(prueba = "S4", descripcion = "Umbral |margen| < 10 pp, población en deciles",
            r4$fila, municipios_competidos = sum(r4$datos$competido))

print(s1 %>% mutate(across(where(is.numeric), ~ round(.x, 3))))
print(s3); print(s4)

tab21 <- bind_rows(s1 %>% mutate(across(everything(), as.character)),
                   s3 %>% mutate(across(everything(), as.character)),
                   s4 %>% mutate(across(everything(), as.character)))
write.csv(tab21, file.path(reporte, "tab21_sensibilidad_competidos.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
message("Listo: tab20_competido_anio_previo_panel.csv y tab21_sensibilidad_competidos.csv")
