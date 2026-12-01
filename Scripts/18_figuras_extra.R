################################################################################
###   18. FIGURAS EXTRA: ROBUSTEZ SIN UN ESTADO Y LLEGADA POR MARGEN 2021    ###
################################################################################

# Dos figuras propuestas en la lluvia de ideas del 30-nov:
#
#   P2  fig22_quitando_un_estado.png
#       Se estima 32 veces cada modelo, quitando un estado a la vez:
#         - Morena: modelo C (morena_alcalde_mayoria; muestra principal de 1,557;
#           controles IM_2020, sin_banca_2019, log_pob; efectos fijos por estado).
#         - Competido: modelo F4 (competido_2021 = |margen 2021| < 10 pp; los sin Bansefi
#           con voto; controles voto de la coalición 2021, IM_2020, sin_banca_2019,
#           log_pob y uyc; efectos fijos por estado).
#       Cada punto es un coeficiente; la banda es el IC de 95% del modelo con todos los estados.
#
#   P3  fig23_llegada_por_margen_2021.png
#       % de municipios sin Bansefi que recibió sucursal, por tramos de 10 pp del margen de
#       la coalición de Morena en la federal de diputados 2021. Sin controles (descriptivo),
#       con IC de Wilson y el número de municipios en cada tramo. En magenta, los tramos
#       "competidos" (|margen| < 10).
#
# Errores: agrupados por estado, HC1 con ajuste, t con G - 1 gl (igual que 16 y que el 14 de Razo, pendiente).
# Requiere: base_maestra_v2.csv (11) y voto_federal_morena.csv (14).
# Produce:  tab24_quitando_un_estado.csv, tab24b_llegada_por_margen.csv y las dos figuras
#           en Output/figuras/{documento,diapositivas}/.

################################################################################
###                       0. PAQUETES, RUTAS Y ESTILO                        ###
################################################################################

paquetes <- c("dplyr", "tidyr", "ggplot2", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(tidyr)
library(ggplot2)

library(here)
here::i_am("Scripts/18_figuras_extra.R")
reporte <- here("Output", "tablas")
salida  <- here("Output", "figuras")
dir.create(file.path(salida, "documento"), showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(salida, "diapositivas"), showWarnings = FALSE, recursive = TRUE)

magenta <- "#8B3261"; negro <- "#171129"; gris <- "#9A9AA6"

tema <- function(claro = FALSE) {
  txt  <- if (claro) "#F2F2F5" else negro
  txt2 <- if (claro) "#C9C9D3" else "#55536A"
  red  <- if (claro) "#FFFFFF33" else "#E6E6EA"
  theme_minimal(base_size = 12, base_family = "sans") +
    theme(plot.background  = element_rect(fill = if (claro) "transparent" else "white", colour = NA),
          panel.background = element_rect(fill = "transparent", colour = NA),
          legend.background = element_rect(fill = "transparent", colour = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = red, linewidth = 0.4),
          text = element_text(colour = txt), axis.text = element_text(colour = txt2),
          axis.title = element_text(colour = txt2),
          plot.title = element_text(colour = txt, face = "bold", size = 14),
          plot.subtitle = element_text(colour = txt2, size = 11),
          plot.caption = element_text(colour = txt2, hjust = 0, size = 8.5),
          legend.position = "none", plot.title.position = "plot", plot.caption.position = "plot")
}

guardar <- function(nombre, hacer, ancho = 9, alto = 5.5) {
  ggsave(file.path(salida, "documento", nombre), hacer(FALSE), width = ancho, height = alto,
         dpi = 300, bg = "white")
  ggsave(file.path(salida, "diapositivas", nombre), hacer(TRUE), width = ancho, height = alto,
         dpi = 300, bg = "transparent")
}

wilson <- function(si, n, z = 1.96) {
  p <- si / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  margen <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  data.frame(inf = 100 * (centro - margen), sup = 100 * (centro + margen))
}

estados <- c("01" = "Ags", "02" = "BC", "03" = "BCS", "04" = "Camp", "05" = "Coah", "06" = "Col",
             "07" = "Chis", "08" = "Chih", "09" = "CDMX", "10" = "Dgo", "11" = "Gto", "12" = "Gro",
             "13" = "Hgo", "14" = "Jal", "15" = "Méx", "16" = "Mich", "17" = "Mor", "18" = "Nay",
             "19" = "NL", "20" = "Oax", "21" = "Pue", "22" = "Qro", "23" = "QRoo", "24" = "SLP",
             "25" = "Sin", "26" = "Son", "27" = "Tab", "28" = "Tamps", "29" = "Tlax", "30" = "Ver",
             "31" = "Yuc", "32" = "Zac")


################################################################################
###                                 1. DATOS                                 ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
voto <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), encoding = "UTF-8", colClasses = c(CVE_MUN = "character"))
stopifnot(nrow(base) == 2469, !any(duplicated(voto$CVE_MUN)))

sin_bansefi <- base %>%
  filter(bansefi == 0) %>%
  left_join(voto %>% select(CVE_MUN, voto_coal_fed_2021, margen_coal_fed_2021), by = "CVE_MUN") %>%
  mutate(recibio_100 = 100 * recibio_bin,
         coal_2021_10 = voto_coal_fed_2021 / 10,
         competido_2021 = as.integer(abs(margen_coal_fed_2021) < 10))

datos_c <- sin_bansefi %>% filter(!is.na(morena_alcalde))
datos_f <- sin_bansefi %>% filter(!is.na(margen_coal_fed_2021))
stopifnot(nrow(datos_c) == 1557)


################################################################################
###                 REF-R88 2. P2: QUITAR UN ESTADO A LA VEZ                 ###
################################################################################

estimar <- function(datos, x, controles) {
  modelo <- lm(reformulate(c(x, controles, "factor(CVE_ENT)"), response = "recibio_100"),
               data = datos, na.action = na.fail)
  V  <- sandwich::vcovCL(modelo, cluster = datos$CVE_ENT, type = "HC1", cadjust = TRUE)
  g  <- length(unique(datos$CVE_ENT))
  ee <- sqrt(V[x, x])
  data.frame(coef = unname(coef(modelo)[x]), error_estandar = ee,
             ic95_inf = unname(coef(modelo)[x]) - qt(0.975, g - 1) * ee,
             ic95_sup = unname(coef(modelo)[x]) + qt(0.975, g - 1) * ee, n = nobs(modelo))
}

especificaciones <- list(
  morena    = list(datos = datos_c, x = "morena_alcalde_mayoria",
                   controles = c("IM_2020", "sin_banca_2019", "log_pob"),
                   etiqueta = "Alcalde de Morena la mayor parte de la ventana (modelo C)"),
  competido = list(datos = datos_f, x = "competido_2021",
                   controles = c("coal_2021_10", "IM_2020", "sin_banca_2019", "log_pob", "uyc"),
                   etiqueta = "Municipio competido en la federal 2021 (modelo F4)"))

tab24 <- bind_rows(lapply(names(especificaciones), function(k) {
  e <- especificaciones[[k]]
  completo <- estimar(e$datos, e$x, e$controles)
  sin_uno <- bind_rows(lapply(sort(unique(e$datos$CVE_ENT)), function(st)
    cbind(estado_quitado = st, estimar(filter(e$datos, CVE_ENT != st), e$x, e$controles))))
  bind_rows(cbind(estado_quitado = "ninguno", completo), sin_uno) %>%
    mutate(variable = k, etiqueta = e$etiqueta, .before = 1)
}))

resumen24 <- tab24 %>% filter(estado_quitado != "ninguno") %>%
  group_by(variable) %>%
  summarise(minimo = min(coef), estado_min = estados[estado_quitado[which.min(coef)]],
            maximo = max(coef), estado_max = estados[estado_quitado[which.max(coef)]],
            significativos_5pct = sum(ic95_inf > 0 | ic95_sup < 0), .groups = "drop")
print(tab24 %>% filter(estado_quitado == "ninguno") %>% select(variable, coef, ic95_inf, ic95_sup, n))
print(resumen24)

guardar("fig22_quitando_un_estado.png", function(claro) {
  completo <- tab24 %>% filter(estado_quitado == "ninguno") %>%
    mutate(fila = ifelse(variable == "morena", "Alcalde de Morena", "Municipio competido 2021"),
           y = ifelse(variable == "morena", 1, 2))
  puntos <- tab24 %>% filter(estado_quitado != "ninguno") %>%
    mutate(fila = ifelse(variable == "morena", "Alcalde de Morena", "Municipio competido 2021"),
           estado = estados[estado_quitado], y = ifelse(variable == "morena", 1, 2))
  extremos <- puntos %>% group_by(fila) %>% filter(coef == min(coef) | coef == max(coef)) %>% ungroup()
  colores <- c("Alcalde de Morena" = gris,
               "Municipio competido 2021" = if (claro) "#D27AA6" else magenta)
  set.seed(1)
  ggplot(puntos, aes(coef, y, colour = fila)) +
    geom_rect(data = completo, aes(xmin = ic95_inf, xmax = ic95_sup, ymin = y - 0.3,
                                   ymax = y + 0.3, fill = fila),
              inherit.aes = FALSE, alpha = 0.15) +
    geom_vline(xintercept = 0, colour = if (claro) "#C9C9D3" else "#55536A", linewidth = 0.4) +
    geom_point(position = position_jitter(height = 0.12, width = 0), size = 2.3, alpha = 0.85) +
    geom_text(data = extremos, aes(label = paste0("sin ", estado)), vjust = -1.6, size = 3,
              colour = if (claro) "#C9C9D3" else "#55536A") +
    geom_point(data = completo, shape = 124, size = 9, colour = if (claro) "#F2F2F5" else negro) +
    scale_colour_manual(values = colores) +
    scale_fill_manual(values = colores) +
    scale_y_continuous(breaks = 1:2, labels = c("Alcalde de Morena", "Municipio competido 2021"),
                       limits = c(0.6, 2.45)) +
    scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), x, " pp")) +
    labs(title = "Ningún estado cambia el resultado",
         subtitle = "Cada punto: el coeficiente estimado sin un estado (32 por fila). Raya: con todos los estados; banda: su IC de 95%",
         x = "Diferencia en la probabilidad de recibir sucursal", y = NULL,
         caption = paste0("Alcalde de Morena: modelo C, muestra principal (1,557). Competido: |margen de la coalición| < 10 pp en la federal 2021, ",
                          "modelo F4 (sin Bansefi).\nEfectos fijos por estado y errores agrupados por estado. ",
                          "Fuente: CNBV-BDIF; CONAPO; elecRetrns (Magar); cálculos propios.")) +
    tema(claro) + theme(axis.text.y = element_text(size = 12))
}, ancho = 10.5, alto = 4.8)


################################################################################
###            REF-R89 3. P3: LLEGADA POR TRAMOS DEL MARGEN 2021             ###
################################################################################

cortes <- c(-Inf, seq(-40, 60, by = 10), Inf)
nombres_tramo <- c("< -40", paste0(seq(-40, 50, 10), " a ", seq(-30, 60, 10)), "> 60")

tab24b <- datos_f %>%
  mutate(tramo = cut(margen_coal_fed_2021, breaks = cortes, labels = nombres_tramo, right = FALSE)) %>%
  group_by(tramo) %>%
  summarise(municipios = n(), recibieron = sum(recibio_bin), .groups = "drop") %>%
  mutate(pct_recibio = 100 * recibieron / municipios,
         competido = tramo %in% c("-10 a 0", "0 a 10")) %>%
  bind_cols(wilson(.$recibieron, .$municipios))
print(tab24b %>% mutate(across(where(is.numeric), ~ round(.x, 1))))

guardar("fig23_llegada_por_margen_2021.png", function(claro) {
  ggplot(tab24b, aes(tramo, pct_recibio, fill = competido)) +
    geom_col(width = 0.75) +
    geom_linerange(aes(ymin = inf, ymax = sup), colour = if (claro) "#C9C9D3" else "#55536A") +
    geom_text(aes(y = 3, label = paste0("n=", municipios)), size = 2.8,
              colour = "white", vjust = 0) +
    geom_vline(xintercept = 5.5, linetype = "dashed",
               colour = if (claro) "#C9C9D3" else "#55536A", linewidth = 0.4) +
    annotate("text", x = 5.4, y = 104, label = "Morena pierde", hjust = 1, size = 3.3,
             colour = if (claro) "#C9C9D3" else "#55536A") +
    annotate("text", x = 5.6, y = 104, label = "Morena gana", hjust = 0, size = 3.3,
             colour = if (claro) "#C9C9D3" else "#55536A") +
    scale_fill_manual(values = c(`TRUE` = if (claro) "#D27AA6" else magenta, `FALSE` = gris)) +
    scale_y_continuous(limits = c(0, 106), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%")) +
    labs(title = "Los municipios más disputados en 2021 fueron los que más sucursales recibieron",
         subtitle = "Municipios sin sucursal en 2021T2 que la recibieron en 2021T3-2024T1, por margen de la coalición de Morena (IC 95%)",
         x = "Margen de la coalición de Morena en la federal de diputados 2021 (pp)", y = NULL,
         caption = paste0("En magenta, los tramos competidos (|margen| < 10 pp). Descriptivo, sin controles. ",
                          "Coalición 2021: Morena + PT + PVEM.\nFuente: CNBV-BDIF; elecRetrns (Magar); cálculos propios.")) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 9))
}, ancho = 10.5, alto = 5.5)


################################################################################
###                                4. GUARDAR                                ###
################################################################################

write.csv(tab24,  file.path(reporte, "tab24_quitando_un_estado.csv"),  row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab24b, file.path(reporte, "tab24b_llegada_por_margen.csv"), row.names = FALSE, fileEncoding = "UTF-8")
message("Listo: tab24, tab24b, fig22 y fig23")
