################################################################################
###                        21. FIGURAS DEL DOCUMENTO                         ###
################################################################################

# Versión mínima (30-nov): solo las cuatro figuras que usa el reporte. Las demás
# (mapas, distancias, Morena por trimestre, coeficientes, curvas, paradoja, competidos)
# están en la versión completa del 15_figuras_finales.R de Razo (fuera de este proyecto).
#
# Cada figura se guarda en dos versiones, en Output/figuras/:
#   documento/figNN_*.png    300 dpi, fondo blanco, texto oscuro (para el documento)
#   diapositivas/figNN_*.png 300 dpi, fondo transparente, texto claro (para Canva)
#
#   fig01 sucursales por trimestre                       (Figura 1 del reporte)
#   fig02 llegadas por trimestre y elección de 2024      (Figura 4)
#   fig13 premio electoral 2024                          (Figura 7)
#   fig14 regresión simple contra múltiple               (Figura 2)
#   Añadido 30-nov:
#   fig28a escalera de especificaciones y fig28b llegada por decil (tab28, tab28b)
#   fig29 resumen de asociaciones, misma especificación (Figura 4 nueva; tab29)
#
# Paleta del proyecto: magenta = política / Morena; índigo = necesidad / marginación;
# azul = banca / acceso financiero; casi negro = texto; grises = resto o referencia.
#
# Requiere: base_maestra_v2.csv, voto_federal_morena.csv (14), validacion_2022T1.csv (12) y,
# en Output/tablas/, tab18 (15) y tab19 (16).


################################################################################
###                       0. PAQUETES, RUTAS Y ESTILO                        ###
################################################################################

# patchwork: solo para la fig29 (Figura 7 del reporte), que une en una imagen el panel A
# (asociaciones con la llegada) y el panel B (premio electoral 2024), con un título y una
# nota comunes. Las demás figuras son de un solo panel y no lo usan.
paquetes <- c("dplyr", "ggplot2", "sandwich", "patchwork")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(ggplot2)
library(patchwork)

library(here)
here::i_am("Scripts/21_figuras_finales.R")
reporte <- here("Output", "tablas")
salida  <- here("Output", "figuras")
dir.create(file.path(salida, "documento"), showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(salida, "diapositivas"), showWarnings = FALSE, recursive = TRUE)

magenta <- "#8B3261"; indigo <- "#545BA3"; azul <- "#044AAF"; negro <- "#171129"
gris <- "#9A9AA6"
fuente_cnbv <- "Fuente: CNBV-BDIF, procesada por Álvarez Flores, Barba e Islas (2026)"

# Tema único. `claro = TRUE` es la versión para diapositivas: fondo transparente y texto claro.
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
          text             = element_text(colour = txt),
          axis.text        = element_text(colour = txt2),
          axis.title       = element_text(colour = txt2),
          strip.text       = element_text(colour = txt, face = "bold"),
          plot.title       = element_text(colour = txt, face = "bold", size = 14),
          plot.subtitle    = element_text(colour = txt2, size = 11),
          plot.caption     = element_text(colour = txt2, hjust = 0, size = 8.5),
          legend.text      = element_text(colour = txt),
          legend.position  = "top", legend.justification = "left",
          plot.title.position = "plot", plot.caption.position = "plot")
}

# Las etiquetas de texto dentro de la gráfica usan este color según la versión.
color_texto <- function(claro) if (claro) "#F2F2F5" else negro

# Guarda las dos versiones. `hacer(claro)` debe devolver la gráfica.
guardar <- function(nombre, hacer, ancho = 9, alto = 5.5) {
  ggsave(file.path(salida, "documento", nombre), hacer(FALSE), width = ancho, height = alto,
         dpi = 300, bg = "white")
  ggsave(file.path(salida, "diapositivas", nombre), hacer(TRUE), width = ancho, height = alto,
         dpi = 300, bg = "transparent")
}



################################################################################
###                                 1. DATOS                                 ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
stopifnot(nrow(base) == 2469)
sin_bansefi <- base %>% filter(bansefi == 0)
stopifnot(nrow(sin_bansefi) == 1981)

trimestres <- c("2021Q3", "2021Q4", "2022Q1", "2022Q2", "2022Q3", "2022Q4", "2023Q1",
                "2023Q2", "2023Q3", "2023Q4", "2024Q1")
etiqueta_trim <- function(x) sub("Q", "T", x)



################################################################################
###                     fig01. SUCURSALES POR TRIMESTRE                      ###
################################################################################

serie <- read.csv(here("Clean_Data", "validacion_2022T1.csv")) %>%
  mutate(orden = row_number(), etiqueta = etiqueta_trim(periodo))
ini <- which(serie$periodo == "2021Q3"); fin <- which(serie$periodo == "2024Q1")
marcas <- serie %>% filter(periodo %in% c("2021Q2", "2024Q1"))

guardar("fig01_sucursales_trimestre.png", function(claro) {
  ggplot(serie, aes(orden, n_bienestar)) +
    annotate("rect", xmin = ini - 0.5, xmax = fin + 0.5, ymin = -Inf, ymax = Inf,
             fill = if (claro) "#FFFFFF14" else "#F1F1F4") +
    annotate("text", x = (ini + fin) / 2, y = 3550, label = "Ventana de llegada (2021T3–2024T1)",
             colour = if (claro) "#C9C9D3" else "#55536A", size = 3.5) +
    geom_line(colour = azul, linewidth = 1) +
    geom_point(data = marcas, colour = azul, size = 3) +
    geom_text(data = marcas, aes(label = format(n_bienestar, big.mark = ",")), vjust = -1,
              colour = color_texto(claro), size = 3.8) +
    scale_x_continuous(breaks = serie$orden[seq(1, nrow(serie), 2)],
                       labels = serie$etiqueta[seq(1, nrow(serie), 2)]) +
    scale_y_continuous(labels = function(x) format(x, big.mark = ","), limits = c(0, 3700)) +
    labs(title = "Sucursales del Banco del Bienestar por trimestre",
         subtitle = "De 539 sucursales en 2021T2 a 3,250 en 2024T1",
         x = NULL, y = "Número de sucursales",
         caption = paste0(fuente_cnbv, ". Banca de desarrollo menos Banjército.")) +
    tema(claro)
})


################################################################################
###           fig02. LLEGADAS POR TRIMESTRE Y LA ELECCIÓN DE 2024            ###
################################################################################

previo <- c("2023Q2", "2023Q3", "2023Q4", "2024Q1")
llegadas <- data.frame(trimestre = trimestres) %>%
  left_join(sin_bansefi %>% filter(!is.na(llegada)) %>% count(llegada, name = "n"),
            by = c("trimestre" = "llegada")) %>%
  mutate(n = coalesce(n, 0L), orden = row_number(),
         periodo = ifelse(trimestre %in% previo, "Últimos cuatro trimestres observados (2023T2–2024T1)",
                          "Trimestres anteriores"))
pct_previo <- 100 * sum(llegadas$n[llegadas$trimestre %in% previo]) / sum(llegadas$n)

guardar("fig02_llegadas_trimestre_eleccion.png", function(claro) {
  ggplot(llegadas, aes(orden, n, fill = periodo)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = n), vjust = -0.5, size = 3.4, colour = color_texto(claro)) +
    geom_vline(xintercept = length(trimestres) + 0.5, linetype = "dashed",
               colour = if (claro) "#C9C9D3" else "#55536A") +
    annotate("text", x = length(trimestres) + 1.2, y = max(llegadas$n) * 0.55,
             label = "Elección\nfederal\n2-jun-2024", size = 3.2,
             colour = if (claro) "#C9C9D3" else "#55536A") +
    scale_fill_manual(values = c("Trimestres anteriores" = gris,
                                 "Últimos cuatro trimestres observados (2023T2–2024T1)" = magenta),
                      name = NULL) +
    scale_x_continuous(breaks = llegadas$orden, labels = etiqueta_trim(llegadas$trimestre),
                       expand = expansion(add = c(0.6, 1.5))) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(title = sprintf("El %.1f%% de las primeras sucursales llegó en los últimos cuatro trimestres observados", pct_previo),
         subtitle = "Municipios que recibieron su primera sucursal en cada trimestre (repartido parejo sería el 36.4%)",
         x = NULL, y = "Municipios",
         caption = paste0("Municipios sin sucursal en 2021T2 que la recibieron (1,481); regla de persistencia. ",
                          fuente_cnbv, ".\nEl plan de expansión terminó en febrero de 2024; el ritmo también refleja la construcción.")) +
    tema(claro) + theme(panel.grid.major.x = element_blank(),
                        axis.text.x = element_text(angle = 45, hjust = 1),
                        plot.title = element_text(size = 13))
})


################################################################################
###                       fig13. PREMIO ELECTORAL 2024                       ###
################################################################################

t18 <- read.csv(file.path(reporte, "tab18_eleccion_2024.csv"))
premio <- t18 %>%
  filter(modelo %in% c("B1", "B2", "B3")) %>%
  mutate(across(c(coef, ic95_inf, ic95_sup), as.numeric),
         etiqueta = factor(c("Recibió sucursal", "Recibió sucursal,\ncontrolando el voto de 2021",
                             "Recibió sucursal,\nsin Oaxaca"),
                           levels = rev(c("Recibió sucursal", "Recibió sucursal,\ncontrolando el voto de 2021",
                                          "Recibió sucursal,\nsin Oaxaca"))))
media_cambio <- as.numeric(t18$media_resultado[t18$modelo == "B1"])

guardar("fig13_premio_electoral.png", function(claro) {
  ggplot(premio, aes(coef, etiqueta)) +
    geom_vline(xintercept = 0, colour = if (claro) "#C9C9D3" else "#55536A", linewidth = 0.5) +
    geom_errorbarh(aes(xmin = ic95_inf, xmax = ic95_sup), height = 0.15, colour = magenta, linewidth = 0.7) +
    geom_point(colour = magenta, size = 3.5) +
    geom_text(aes(label = sprintf("%+.1f", coef)), vjust = -1.1, size = 3.6, colour = color_texto(claro)) +
    scale_x_continuous(limits = c(-5, 5)) +
    labs(title = "No se observa un premio electoral por recibir sucursal",
         subtitle = sprintf("Diferencia en el cambio del voto por la coalición de Morena, 2021 a 2024\n(en estos municipios subió %.1f pp en promedio)", media_cambio),
         x = "Puntos porcentuales de voto (recibió menos nunca recibió)", y = NULL,
         caption = paste("Diputados federales 2021 y 2024 (elecRetrns, E. Magar). Municipios sin sucursal en 2021T2.",
                         "\nEfectos fijos por estado; errores agrupados por estado; IC del 95%. Controles: marginación, banca, log(población)",
                         "y usos y costumbres.")) +
    tema(claro) + theme(panel.grid.major.y = element_blank())
}, ancho = 9, alto = 5)


################################################################################
###                 fig14. REGRESIÓN SIMPLE CONTRA MÚLTIPLE                  ###
################################################################################

t19 <- read.csv(file.path(reporte, "tab19_simple_vs_multiple.csv"))
largo <- bind_rows(
  t19 %>% transmute(etiqueta, tipo = "Simple (sin controles)", coef = coef_simple,
                    inf = ic95_inf_simple, sup = ic95_sup_simple),
  t19 %>% transmute(etiqueta, tipo = "Múltiple (controles y efectos fijos por estado)",
                    coef = coef_multiple, inf = ic95_inf_multiple, sup = ic95_sup_multiple)) %>%
  mutate(etiqueta = factor(etiqueta, levels = rev(t19$etiqueta)),
         tipo = factor(tipo, levels = c("Simple (sin controles)",
                                        "Múltiple (controles y efectos fijos por estado)")))

guardar("fig14_simple_vs_multiple.png", function(claro) {
  ggplot(largo, aes(coef, etiqueta, colour = tipo)) +
    geom_vline(xintercept = 0, colour = if (claro) "#C9C9D3" else "#55536A", linewidth = 0.5) +
    geom_errorbarh(aes(xmin = inf, xmax = sup), height = 0.2, linewidth = 0.7,
                   position = position_dodge(width = 0.55)) +
    geom_point(size = 3, position = position_dodge(width = 0.55)) +
    geom_text(aes(x = sup, label = sprintf("%+.1f", coef), group = tipo), size = 3, hjust = -0.25,
              colour = color_texto(claro), position = position_dodge(width = 0.55), show.legend = FALSE) +
    scale_colour_manual(values = c(if (claro) "#C9C9D3" else gris, indigo), name = NULL) +
    guides(colour = guide_legend(reverse = TRUE)) +
    scale_x_continuous(expand = expansion(mult = c(0.03, 0.08))) +
    labs(title = "Regresión simple contra múltiple",
         subtitle = "Coeficientes en puntos porcentuales (pp), con IC del 95%",
         x = "Puntos porcentuales", y = NULL,
         caption = paste("Municipios sin sucursal en 2021T2 (1,981); la fila del alcalde usa la muestra de 1,557.",
                         "Simple: errores robustos. Múltiple: marginación, banca,\nlog(población), usos y costumbres",
                         "y efectos fijos por estado, con errores agrupados por estado. La última fila tiene como resultado",
                         "el cambio del voto 2021-2024.")) +
    tema(claro) + theme(panel.grid.major.y = element_blank())
}, ancho = 9.5, alto = 6.5)
################################################################################
###             fig28. FIGURA 3 DEL REPORTE: NECESIDAD Y TAMAÑO              ###
################################################################################

# Panel A (escalera). Para sin banca 2019 y para marginación (−IM/10, más necesidad = más
# alto), la regresión de recibió (0/100) en seis especificaciones; cada peldaño cambia UNA
# cosa respecto del anterior. Errores agrupados por estado en todas. El peldaño 4 es la
# columna "múltiple" de tab19 y el 6 la de "deciles".
# Panel B. % que recibió sucursal por decil de población, con y sin banca comercial en 2019
# (crudo, IC 95% normal). Abajo, cuántos municipios sin banca hay en cada decil. Los puntos
# con menos de 20 municipios en su grupo van huecos.
nec <- sin_bansefi %>%
  mutate(recibio_100 = 100 * recibio_bin, marg_10 = -IM_2020 / 10, log_pob2 = log_pob^2,
         dec_pob = factor(ntile(POB_TOT, 10)))
peldanos <- list(
  "1. Sin controles"                    = character(0),
  "2. + efectos fijos por estado"       = "factor(CVE_ENT)",
  "3. + otra necesidad y usos y costumbres" = c("otra", "uyc", "factor(CVE_ENT)"),
  "4. + log(población)"                 = c("otra", "uyc", "log_pob", "factor(CVE_ENT)"),
  "5. + log(población)²"                = c("otra", "uyc", "log_pob", "log_pob2", "factor(CVE_ENT)"),
  "6. deciles de población en vez del log" = c("otra", "uyc", "dec_pob", "factor(CVE_ENT)"))
variables28 <- c(sin_banca_2019 = "Sin banca comercial en 2019T4",
                 marg_10 = "Marginación 2020 (−IM / 10: 10 puntos más marginado)")
tab28 <- bind_rows(lapply(names(variables28), function(x) {
  otra <- setdiff(names(variables28), x)
  bind_rows(lapply(seq_along(peldanos), function(k) {
    terminos <- sub("^otra$", otra, peldanos[[k]])
    m  <- lm(reformulate(c(x, terminos), response = "recibio_100"), data = nec)
    v  <- sandwich::vcovCL(m, cluster = nec$CVE_ENT, type = "HC1", cadjust = TRUE)
    ee <- sqrt(v[x, x]); tc <- qt(0.975, length(unique(nec$CVE_ENT)) - 1)
    data.frame(variable = x, etiqueta = variables28[[x]], peldano = k, especificacion = names(peldanos)[k],
               coef = coef(m)[[x]], error_estandar = ee,
               ic95_inf = coef(m)[[x]] - tc * ee, ic95_sup = coef(m)[[x]] + tc * ee, n = nobs(m))
  }))
}))

por_decil <- nec %>%
  group_by(dec_pob, banca = ifelse(sin_banca_2019 == 1, "Sin banca", "Con banca")) %>%
  summarise(n = n(), p = mean(recibio_100), .groups = "drop") %>%
  mutate(ee = sqrt(p * (100 - p) / n), ic95_inf = pmax(0, p - 1.96 * ee), ic95_sup = pmin(100, p + 1.96 * ee),
         decil = as.integer(dec_pob), pocos = n < 20)
tab28b <- por_decil %>% select(decil, banca, n, pct_recibio = p, ic95_inf, ic95_sup)

paneles28 <- function(claro) {
  txt <- color_texto(claro)
  a <- ggplot(tab28, aes(x = coef, y = reorder(especificacion, -peldano))) +
    geom_vline(xintercept = 0, colour = gris, linewidth = 0.5) +
    geom_linerange(aes(xmin = ic95_inf, xmax = ic95_sup), colour = indigo, linewidth = 0.7) +
    geom_point(colour = indigo, size = 2.4) +
    geom_text(aes(label = sprintf("%+.1f", coef)), vjust = -0.8, size = 3, colour = txt) +
    facet_wrap(~ factor(etiqueta, levels = variables28), nrow = 1) +
    labs(title = "A. Coeficiente en pp de probabilidad de recibir sucursal, al agregar un control a la vez",
         x = "pp (IC 95%)", y = NULL) +
    tema(claro) + theme(panel.grid.major.y = element_blank(), plot.title = element_text(size = 12))
  conteo <- por_decil %>% group_by(decil) %>%
    summarise(sin = sum(n[banca == "Sin banca"]), con = sum(n[banca == "Con banca"]), .groups = "drop")
  etq_dec <- paste0(conteo$decil, c(" (chicos)", rep("", 8), " (grandes)"), "\n", conteo$sin, " / ", conteo$con)
  b <- ggplot(por_decil, aes(x = decil, y = p, colour = banca)) +
    annotate("rect", xmin = 0.5, xmax = 2.5, ymin = -Inf, ymax = Inf, fill = gris, alpha = 0.15) +
    annotate("text", x = 1.5, y = 100, label = "sin municipios\ncon banca", size = 3, colour = txt, vjust = 1) +
    geom_line(linewidth = 0.9) +
    geom_linerange(aes(ymin = ic95_inf, ymax = ic95_sup), linewidth = 0.6) +
    geom_point(aes(shape = pocos), size = 2.2, fill = if (claro) "transparent" else "white") +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
    scale_colour_manual(values = c("Con banca" = azul, "Sin banca" = indigo), name = NULL) +
    scale_x_continuous(breaks = 1:10, labels = etq_dec) +
    scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    labs(title = "B. % que recibió sucursal por decil de población, con y sin banca comercial",
         x = "Decil de población 2020 (abajo: municipios sin banca / con banca)", y = NULL) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.title = element_text(size = 12),
                        axis.text.x = element_text(size = 8.5), legend.position = c(0.85, 0.2),
                        legend.justification = c(0, 0))
  grande <- theme(plot.title = element_text(size = 14), plot.caption = element_text(size = 7.8))
  list(
    a = a + labs(title = "La diferencia entre municipios con y sin banca comercial desaparece al compararlos por tamaño",
                 subtitle = "Coeficiente en pp de probabilidad de recibir sucursal, al agregar un control a la vez (IC 95%)",
                 caption = paste0("Municipios sin sucursal en 2021T2 (n = 1,981); recibió = primera sucursal en 2021T3-2024T1. Modelos lineales de probabilidad; errores agrupados por estado (t, 31 gl).\n",
                                  "Otra necesidad = marginación (para sin banca) o sin banca (para marginación). Marginación = −IM 2020 / 10: positivo = más marginado.\n",
                                  "El peldaño 4 es el modelo con log de población del reporte; el 6, con deciles. Asociación, no causalidad.")) + grande,
    b = b + labs(title = "Llegada por decil de población, con y sin banca comercial",
                 subtitle = "% de municipios sin sucursal en 2021T2 que la recibieron en 2021T3-2024T1 (IC 95%)",
                 caption = paste0("Porcentajes crudos con IC 95%; puntos huecos = menos de 20 municipios en el grupo. En los deciles 1 y 2 no hay municipios con banca comercial,\n",
                                  "así que la comparación a igual tamaño solo es posible del decil 3 en adelante. Asociación, no causalidad.")) + grande)
}
guardar("fig28a_escalera_necesidad.png", function(claro) paneles28(claro)$a, ancho = 10.5, alto = 5.8)
guardar("fig28b_llegada_por_decil.png",  function(claro) paneles28(claro)$b, ancho = 10.5, alto = 5.5)

write.csv(tab28,  file.path(reporte, "tab28_escalera_necesidad.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab28b, file.path(reporte, "tab28b_llegada_por_decil.csv"), row.names = FALSE, fileEncoding = "UTF-8")


################################################################################
###    fig29. FIGURA 4 DEL REPORTE: RESUMEN DE ASOCIACIONES CON LA MISMA     ###
###                              ESPECIFICACIÓN                              ###
################################################################################

# Todas las filas salen de tab19 (13_simple_vs_multiple.R), columna de deciles: efectos fijos
# por estado, población en deciles, marginación, sin banca y usos y costumbres. Las variables
# continuas se reescalan a una desviación estándar (DE): marginación como −IM (más marginado)
# y voto de la coalición de Morena 2021. Panel B: otra variable dependiente (cambio del voto
# de la coalición 2021-2024).
t19 <- read.csv(file.path(reporte, "tab19_simple_vs_multiple.csv"), encoding = "UTF-8")
voto29 <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), colClasses = c(CVE_MUN = "character")) %>%
  semi_join(sin_bansefi, by = "CVE_MUN")
de_im   <- sd(sin_bansefi$IM_2020, na.rm = TRUE)
de_voto <- sd(voto29$voto_coal_fed_2021, na.rm = TRUE)
fila29 <- function(var, etiqueta, factor = 1) {
  r <- t19[t19$variable == var, ]
  lim <- sort(factor * c(r$ic95_inf_deciles, r$ic95_sup_deciles))
  data.frame(etiqueta, coef = factor * r$coef_deciles, ic95_inf = lim[1], ic95_sup = lim[2], n = r$n)
}
tab29 <- bind_rows(
  fila29("competido_2021", "Municipio competido en 2021 (referencia)") %>% mutate(panel = "A"),
  fila29("sin_banca_2019", "Sin banca comercial en 2019T4") %>% mutate(panel = "A"),
  fila29("im_10", sprintf("Marginación 2020, +1 DE (%.1f puntos del índice)", de_im), -de_im / 10) %>% mutate(panel = "A"),
  fila29("morena_alcalde_mayoria", "Alcalde de Morena la mayor parte de la ventana") %>% mutate(panel = "A"),
  fila29("coal_2021_10", sprintf("Voto coalición de Morena 2021, +1 DE (%.1f pp)", de_voto), de_voto / 10) %>% mutate(panel = "A"),
  fila29("recibio_bin", "Recibió sucursal (resultado: cambio del voto 2021-2024, pp)") %>% mutate(panel = "B"))
ref29 <- tab29$coef[1]

guardar("fig29_resumen_asociaciones.png", function(claro) {
  txt <- color_texto(claro)
  dibujar <- function(d, titulo, con_ref) {
    ggplot(d, aes(x = coef, y = factor(etiqueta, levels = rev(etiqueta)))) +
      geom_vline(xintercept = 0, colour = gris, linewidth = 0.5) +
      { if (con_ref) geom_vline(xintercept = ref29, colour = magenta, linetype = "dashed", linewidth = 0.5) } +
      geom_linerange(aes(xmin = ic95_inf, xmax = ic95_sup,
                         colour = grepl("competido", etiqueta)), linewidth = 0.8) +
      geom_point(aes(colour = grepl("competido", etiqueta)), size = 2.6) +
      geom_text(aes(label = sprintf("%+.1f", coef)), vjust = -0.9, size = 3, colour = txt) +
      scale_colour_manual(values = c(`TRUE` = magenta, `FALSE` = indigo), guide = "none") +
      scale_x_continuous(limits = c(-9, 12), breaks = seq(-8, 12, 4)) +
      labs(title = titulo, x = NULL, y = NULL) +
      tema(claro) + theme(panel.grid.major.y = element_blank(), plot.title = element_text(size = 12))
  }
  a <- dibujar(tab29 %>% filter(panel == "A"),
               "A. Asociación con recibir sucursal en 2021T3-2024T1 (pp de probabilidad, IC 95%)", TRUE)
  b <- dibujar(tab29 %>% filter(panel == "B"),
               "B. Premio electoral: asociación de recibir sucursal con el cambio del voto (pp de voto)", FALSE) +
    labs(x = "pp")
  (a / b) + patchwork::plot_layout(heights = c(5, 1.3)) +
    patchwork::plot_annotation(
      title = "Al comparar municipios de tamaño similar, solo la competencia electoral se asocia con la llegada",
      subtitle = "Misma especificación en todas las filas: efectos fijos por estado y población en deciles",
      caption = paste0("Modelos lineales de probabilidad (tab19, columna de deciles); controles: marginación, sin banca y usos y costumbres; errores agrupados por estado.\n",
                       "Línea punteada: la estimación de competido. Las variables continuas se expresan en una desviación estándar. Alcalde de Morena: muestra de 1,557 municipios con alcalde de partido;\n",
                       "el resto, 1,974-1,981. Asociación, no causalidad."),
      theme = tema(claro) + theme(plot.caption = element_text(size = 7.8)))
}, ancho = 10.5, alto = 6.8)

write.csv(tab29, file.path(reporte, "tab29_resumen_asociaciones.csv"), row.names = FALSE, fileEncoding = "UTF-8")

message("Listo: figuras 01, 02, 13, 14, 28 y 29 en dos versiones en ", salida)
