################################################################################
###    20. EL AÑO PREVIO A LA ELECCIÓN: COMPETIDOS, GRUPOS ELECTORALES Y     ###
###                                NECESIDAD                                 ###
################################################################################

# Año previo a la elección = los últimos cuatro trimestres de la ventana: 2023T2-2024T1
# (trim_llegada 8 a 11). Antes del año previo = 2021T3-2023T1 (trim_llegada 1 a 7).
# Las cifras son MUNICIPIOS que recibieron su primera sucursal, no sucursales.
#
# Parte 1. Municipio competido (|margen de la coalición de Morena 2021| < 10 pp), tres medidas:
#   A  Entre los que recibieron: ¿llegó en el año previo?               (orden de llegada)
#   B  Entre los que seguían sin sucursal al cierre de 2023T1: ¿la recibieron en el año previo?
#   C  Todos: ¿la recibieron antes del año previo?
#   Modelos: MCO, resultado 0/100, controles voto de la coalición 2021 (por 10 pp), IM_2020,
#   sin_banca_2019, log_pob y uyc; efectos fijos por estado; errores agrupados por estado
#   (HC1 con ajuste, t con G - 1 gl).
#   Ojo con B: está condicionada a no haber recibido antes de 2023T2.
#
# Parte 2. Grupo electoral (bastión / intermedio / oposición; federal 2018 y 2021, umbral
#   10 pp) x necesidad (k-means con marginación y banca, semilla fija; idéntico al del 17 de Razo,
#   así que A, B y C son idénticos): conteos del año previo (tab25c) y porcentajes
#   AJUSTADOS por estandarización.
#
# Versión mínima (30-nov): solo lo que cita el reporte.
#
# Asociación, no causalidad.
# Requiere: base_maestra_v2.csv (11) y voto_federal_morena.csv (14).
# Produce:  tab25_competido_anio_previo.csv, tab25c_anio_previo_grupo_necesidad.csv,
#           tab25e, tab25f, tab25g, tab25h y las figuras
#           Output/figuras/{documento,diapositivas}/fig24b_competido_dos_etapas_ajustada.png,
#           fig25b_anio_previo_grupo_necesidad_ajustada.png y
#           fig25c_periodo_completo_grupo_necesidad_ajustada.png
#           Añadido 30-nov (figuras 1 y 2 del reporte):
#           tab26_margen_continuo.csv y fig26_margen_continuo.png (sección 5b);
#           tab27_competido_por_trimestre.csv, tab27b_incidencia_acumulada.csv y
#           fig27a_competido_por_trimestre.png y fig27b_incidencia_acumulada.png (sección 5c). Requiere además tab20 (script 19).

################################################################################
###                       0. PAQUETES, RUTAS Y ESTILO                        ###
################################################################################

paquetes <- c("dplyr", "ggplot2", "sandwich")
faltan   <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(dplyr)
library(ggplot2)

library(here)
here::i_am("Scripts/20_competido_anio_previo.R")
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
          strip.text = element_text(colour = txt, face = "bold"),
          plot.title = element_text(colour = txt, face = "bold", size = 14),
          plot.subtitle = element_text(colour = txt2, size = 11),
          plot.caption = element_text(colour = txt2, hjust = 0, size = 8.5),
          legend.position = "top", legend.justification = "left",
          plot.title.position = "plot", plot.caption.position = "plot")
}

guardar <- function(nombre, hacer, ancho = 9, alto = 5.5) {
  ggsave(file.path(salida, "documento", nombre), hacer(FALSE), width = ancho, height = alto,
         dpi = 300, bg = "white")
  ggsave(file.path(salida, "diapositivas", nombre), hacer(TRUE), width = ancho, height = alto,
         dpi = 300, bg = "transparent")
}


################################################################################
###                       1. DATOS, GRUPOS Y NECESIDAD                       ###
################################################################################

base <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8", check.names = FALSE,
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
voto <- read.csv(here("Clean_Data", "voto_federal_morena.csv"), encoding = "UTF-8", colClasses = c(CVE_MUN = "character"))
stopifnot(nrow(base) == 2469, !any(duplicated(voto$CVE_MUN)))

datos <- base %>%
  filter(bansefi == 0) %>%
  left_join(voto %>% select(CVE_MUN, voto_coal_fed_2021, margen_coal_fed_2018, margen_coal_fed_2021),
            by = "CVE_MUN") %>%
  filter(!is.na(margen_coal_fed_2018), !is.na(margen_coal_fed_2021),
         !is.na(IM_2020), !is.na(suc_bm_pc_2019)) %>%
  mutate(coal_2021_10 = voto_coal_fed_2021 / 10,
         competido_2021 = as.integer(abs(margen_coal_fed_2021) < 10),
         grupo3 = factor(case_when(margen_coal_fed_2018 > 10 & margen_coal_fed_2021 > 10   ~ "bastion",
                                   margen_coal_fed_2018 < -10 & margen_coal_fed_2021 < -10 ~ "oposicion",
                                   TRUE ~ "intermedio"),
                         levels = c("bastion", "intermedio", "oposicion")),
         llego_antes  = recibio_bin == 1 & trim_llegada <= 7,     # 2021T3-2023T1
         llego_previo = recibio_bin == 1 & trim_llegada >= 8)     # 2023T2-2024T1
stopifnot(nrow(datos) == 1965)

# K-means: tres grupos de necesidad con marginación y banca (semilla fija; idéntico al de
# 17_bisagra_necesidad.R, que no va en la entrega mínima).
X <- scale(cbind(IM = datos$IM_2020, banca = log1p(datos$suc_bm_pc_2019)))
set.seed(20261130)
km <- kmeans(X, centers = 3, nstart = 50, iter.max = 100)
orden_im <- order(tapply(datos$IM_2020, km$cluster, mean))
datos$necesidad <- factor(c("A", "B", "C")[match(km$cluster, orden_im)], levels = c("A", "B", "C"))
stopifnot(all(table(datos$necesidad) == c(537, 971, 457)))


################################################################################
###               REF-R92 2. PARTE 1: COMPETIDO, TRES MEDIDAS                ###
################################################################################

estimar <- function(d, respuesta, medida, descripcion) {
  modelo <- lm(reformulate(c("competido_2021", "coal_2021_10", "IM_2020", "sin_banca_2019",
                             "log_pob", "uyc", "factor(CVE_ENT)"), response = respuesta),
               data = d, na.action = na.fail)
  V  <- sandwich::vcovCL(modelo, cluster = d$CVE_ENT, type = "HC1", cadjust = TRUE)
  g  <- length(unique(d$CVE_ENT)); t_crit <- qt(0.975, df = g - 1)
  b  <- unname(coef(modelo)["competido_2021"]); ee <- sqrt(V["competido_2021", "competido_2021"])
  data.frame(medida, descripcion,
             pct_competido = mean(d[[respuesta]][d$competido_2021 == 1]),
             pct_resto     = mean(d[[respuesta]][d$competido_2021 == 0]),
             n_competido = sum(d$competido_2021 == 1), n_resto = sum(d$competido_2021 == 0),
             r_pearson = cor(d[[respuesta]], d$competido_2021),
             coef_pp = b, error_estandar = ee, ic95_inf = b - t_crit * ee, ic95_sup = b + t_crit * ee,
             p = 2 * pt(-abs(b / ee), df = g - 1), n = nobs(modelo), n_estados = g)
}

tab25 <- bind_rows(
  estimar(datos %>% filter(recibio_bin == 1) %>% mutate(y = 100 * llego_previo), "y", "A",
          "Entre los que recibieron: llegó en el año previo (2023T2-2024T1)"),
  estimar(datos %>% filter(!llego_antes) %>% mutate(y = 100 * llego_previo), "y", "B",
          "Sin sucursal al cierre de 2023T1: la recibió en el año previo"),
  estimar(datos %>% mutate(y = 100 * llego_antes), "y", "C",
          "Todos: la recibió antes del año previo (2021T3-2023T1)"))
print(tab25 %>% mutate(across(where(is.numeric), ~ round(.x, 2))))


################################################################################
###       REF-R93 3. PARTE 2: CONTEOS POR GRUPO ELECTORAL Y NECESIDAD        ###
################################################################################

conteos <- function(x) {
  x %>% summarise(municipios = n(),
                  ya_tenian_2023T1 = sum(llego_antes),
                  sin_sucursal_2023T1 = sum(!llego_antes),
                  recibieron_anio_previo = sum(llego_previo),
                  nunca = sum(recibio_bin == 0), .groups = "drop") %>%
    mutate(pct_de_los_sin_sucursal = 100 * recibieron_anio_previo / sin_sucursal_2023T1)
}

tab25c <- datos %>% group_by(grupo = grupo3, necesidad) %>% conteos()

print(tab25c %>% mutate(across(where(is.numeric), ~ round(.x, 1))))
stopifnot(sum(tab25c$recibieron_anio_previo) == sum(datos$llego_previo))


nombres_nec <- c(A = "A: sin banca,\nmás marginado", B = "B: sin banca,\nmenos marginado",
                 C = "C: con banca\ncomercial")
nombres_gr  <- c(bastion = "Bastión de Morena", intermedio = "Intermedio", oposicion = "Oposición")


################################################################################
###     REF-R94 4. VERSIONES AJUSTADAS POR POBLACIÓN (FIGURAS 24b Y 25b)     ###
################################################################################

# Los porcentajes crudos se ajustan por población (y por los
# mismos controles de la Parte 1: marginación, banca, usos y costumbres y efectos fijos por
# estado). Los porcentajes ajustados se obtienen por estandarización: con el modelo
# estimado, se predice a TODOS los municipios de la muestra como si fueran del grupo g y se
# promedia. Así las barras comparan grupos con la misma población, marginación, banca y
# estado. Hallazgo (30-nov): la brecha cruda de los bastiones se explica sobre todo por su
# tamaño (los bastiones pendientes tienen 2-3 mil habitantes); la de la oposición en B no.

controles_aj <- c("log_pob", "IM_2020", "sin_banca_2019", "uyc", "factor(CVE_ENT)")

# Porcentaje ajustado de un grupo: predice a todos con ese valor y promedia.
ajustado <- function(modelo, d, variable, valor) {
  d2 <- d; d2[[variable]] <- valor
  mean(predict(modelo, newdata = d2))
}

# 24b: competido contra resto, en dos etapas.
etapas <- list(
  antes  = datos %>% mutate(y = 100 * llego_antes),
  previo = datos %>% filter(!llego_antes) %>% mutate(y = 100 * llego_previo))
tab25f <- bind_rows(lapply(names(etapas), function(e) {
  d <- etapas[[e]]
  m <- lm(reformulate(c("competido_2021", "coal_2021_10", controles_aj), response = "y"), data = d)
  data.frame(etapa = e, grupo = c("competido", "resto"),
             pct_ajustado = c(ajustado(m, d, "competido_2021", 1L), ajustado(m, d, "competido_2021", 0L)),
             pct_crudo = c(mean(d$y[d$competido_2021 == 1]), mean(d$y[d$competido_2021 == 0])))
})) %>% left_join(tab25 %>% transmute(etapa = c(A = NA, B = "previo", C = "antes")[medida],
                                      coef_pp, ic95_inf, ic95_sup, p) %>% filter(!is.na(etapa)),
                  by = "etapa")

# 25b: grupo electoral x necesidad entre los que seguían sin sucursal al cierre de 2023T1.
k <- datos %>% filter(!llego_antes) %>%
  mutate(y = 100 * llego_previo, grupo3 = relevel(grupo3, ref = "intermedio"),
         dec_pob = factor(ntile(POB_TOT, 10)))

contrastes_grupo <- function(pob) {
  ctrl <- c(pob, "IM_2020", "sin_banca_2019", "uyc", "factor(CVE_ENT)")
  m <- lm(reformulate(c("grupo3 * necesidad", ctrl), response = "y"), data = k)
  V <- sandwich::vcovCL(m, cluster = k$CVE_ENT, type = "HC1", cadjust = TRUE)
  b <- coef(m)[colnames(V)]; g <- length(unique(k$CVE_ENT)); t_crit <- qt(0.975, df = g - 1)
  filas <- list()
  for (n in c("A", "B", "C")) for (gr in c("bastion", "oposicion")) {
    x <- setNames(rep(0, length(b)), names(b))
    x[paste0("grupo3", gr)] <- 1
    inter <- paste0("grupo3", gr, ":necesidad", n)
    if (inter %in% names(x)) x[inter] <- 1
    est <- sum(x * b); ee <- sqrt(as.numeric(t(x) %*% V %*% x))
    filas[[length(filas) + 1]] <- data.frame(poblacion = pob, necesidad = n, grupo = gr,
      contraste = paste(gr, "- intermedio"), coef_pp = est, error_estandar = ee,
      ic95_inf = est - t_crit * ee, ic95_sup = est + t_crit * ee,
      p = 2 * pt(-abs(est / ee), df = g - 1), n = nobs(m), n_estados = g)
  }
  list(modelo = m, tabla = bind_rows(filas))
}
aj_log <- contrastes_grupo("log_pob")
aj_dec <- contrastes_grupo("dec_pob")
tab25e <- bind_rows(aj_log$tabla, aj_dec$tabla)

# Porcentajes ajustados (modelo con log de población) por grupo dentro de cada necesidad.
tab25g <- bind_rows(lapply(c("A", "B", "C"), function(n) {
  d <- k %>% filter(necesidad == n)
  bind_rows(lapply(levels(k$grupo3), function(gr) {
    d2 <- d %>% mutate(grupo3 = factor(gr, levels = levels(k$grupo3)))
    data.frame(necesidad = n, grupo = gr, pct_ajustado = mean(predict(aj_log$modelo, newdata = d2)))
  }))
})) %>%
  left_join(tab25c %>% transmute(necesidad = as.character(necesidad), grupo = as.character(grupo),
                                 pct_crudo = pct_de_los_sin_sucursal, sin_sucursal_2023T1,
                                 pob_mediana = NA_real_), by = c("necesidad", "grupo")) %>%
  left_join(k %>% group_by(necesidad = as.character(necesidad), grupo = as.character(grupo3)) %>%
              summarise(pob_mediana_grupo = median(POB_TOT), .groups = "drop"),
            by = c("necesidad", "grupo")) %>%
  select(-pob_mediana) %>%
  left_join(aj_log$tabla %>% select(necesidad, grupo, coef_pp, ic95_inf, ic95_sup, p),
            by = c("necesidad", "grupo"))
print(tab25e %>% mutate(across(where(is.numeric), ~ round(.x, 2))))
print(tab25g %>% mutate(across(where(is.numeric), ~ round(.x, 1))))

guardar("fig24b_competido_dos_etapas_ajustada.png", function(claro) {
  d <- tab25f %>%
    mutate(etapa = factor(ifelse(etapa == "antes", "Antes del año previo\n(2021T3-2023T1, todos)",
                                 "Año previo a la elección\n(2023T2-2024T1, los que seguían sin sucursal)"),
                          levels = c("Antes del año previo\n(2021T3-2023T1, todos)",
                                     "Año previo a la elección\n(2023T2-2024T1, los que seguían sin sucursal)")),
           grupo = ifelse(grupo == "competido", "Competido en 2021 (|margen| < 10 pp)", "Resto"))
  etiquetas <- d %>% distinct(etapa, coef_pp, ic95_inf, ic95_sup) %>%
    mutate(txt = sprintf("Diferencia: %+.1f pp (IC 95%%: %.1f a %.1f)", coef_pp, ic95_inf, ic95_sup))
  ggplot(d, aes(etapa, pct_ajustado, fill = grupo)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    geom_text(aes(label = sprintf("%.0f%%", pct_ajustado)), position = position_dodge(width = 0.75),
              vjust = -0.5, size = 3.6, colour = if (claro) "#F2F2F5" else negro) +
    geom_text(data = etiquetas, aes(etapa, 97, label = txt), inherit.aes = FALSE, size = 3.4,
              colour = if (claro) "#C9C9D3" else "#55536A") +
    scale_fill_manual(values = c("Competido en 2021 (|margen| < 10 pp)" = if (claro) "#D27AA6" else magenta,
                                 "Resto" = gris), name = NULL) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(title = "A igual población, la ventaja de los competidos creció en el año previo",
         subtitle = "% ajustado que recibió su primera sucursal en cada etapa",
         x = NULL, y = NULL,
         caption = paste0("Ajustado por población (log), voto de la coalición 2021, marginación 2020, banca 2019, usos y costumbres y efectos fijos por estado ",
                          "(estandarización).\nErrores agrupados por estado. La segunda etapa solo incluye municipios sin sucursal al cierre de 2023T1. ",
                          "Fuente: CNBV-BDIF; CONAPO; elecRetrns (Magar).")) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.caption = element_text(size = 7.8))
}, ancho = 10, alto = 5.5)

guardar("fig25b_anio_previo_grupo_necesidad_ajustada.png", function(claro) {
  colores <- c("Bastión de Morena" = if (claro) "#F2F2F5" else negro,
               "Intermedio" = if (claro) "#D27AA6" else magenta, "Oposición" = gris)
  d <- tab25g %>%
    mutate(nec = factor(nombres_nec[necesidad], levels = nombres_nec),
           gr = factor(nombres_gr[grupo], levels = nombres_gr),
           marca = case_when(is.na(p) ~ "", p < 0.05 ~ "*", p < 0.10 ~ "+", TRUE ~ ""),
           txt = paste0(sprintf("%.0f%%", pct_ajustado), marca))
  ggplot(d, aes(nec, pct_ajustado, fill = gr)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = txt), position = position_dodge(width = 0.8), vjust = -0.5, size = 3.4,
              colour = if (claro) "#F2F2F5" else negro) +
    scale_fill_manual(values = colores, name = NULL) +
    scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    labs(title = "A igual población, la oposición sin banca fue la que menos recibió en el año previo",
         subtitle = "% ajustado de municipios sin sucursal al cierre de 2023T1 que la recibieron en 2023T2-2024T1",
         x = NULL, y = NULL,
         caption = paste0("Ajustado por población (log), marginación 2020, banca 2019, usos y costumbres y efectos fijos por estado (estandarización). ",
                          "* p < 0.05, + p < 0.10 contra intermedio,\nerrores agrupados por estado. ",
                          "Bastión / oposición: la coalición de Morena ganó / perdió la federal de diputados por más de 10 pp en 2018 y en 2021. ",
                          "Necesidad: k-means (k = 3).")) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.caption = element_text(size = 7.8))
}, ancho = 10.5, alto = 5.5)

write.csv(tab25e, file.path(reporte, "tab25e_grupo_necesidad_ajustado_coef.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab25f, file.path(reporte, "tab25f_competido_ajustado.csv"),             row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab25g, file.path(reporte, "tab25g_grupo_necesidad_ajustado_pct.csv"),   row.names = FALSE, fileEncoding = "UTF-8")


################################################################################
###     REF-R95 5. IGUAL QUE 25b, PERO PARA TODO EL PERIODO DE EXPANSIÓN     ###
###                       (2021T3-2024T1) (FIGURA 25c)                       ###
################################################################################

# Muestra: los 1,965 sin Bansefi (no solo los que seguían sin sucursal en 2023T1).
# Resultado: recibió su primera sucursal en algún momento de 2021T3-2024T1 (0/100).
# Mismos controles y misma estandarización que 25b.

kt <- datos %>% mutate(y = 100 * recibio_bin, grupo3 = relevel(grupo3, ref = "intermedio"))
mt <- lm(reformulate(c("grupo3 * necesidad", "log_pob", "IM_2020", "sin_banca_2019", "uyc",
                       "factor(CVE_ENT)"), response = "y"), data = kt)
Vt <- sandwich::vcovCL(mt, cluster = kt$CVE_ENT, type = "HC1", cadjust = TRUE)
bt <- coef(mt)[colnames(Vt)]; gt <- length(unique(kt$CVE_ENT)); tct <- qt(0.975, df = gt - 1)

tab25h <- bind_rows(lapply(c("A", "B", "C"), function(n) {
  d <- kt %>% filter(necesidad == n)
  bind_rows(lapply(levels(kt$grupo3), function(gr) {
    d2 <- d %>% mutate(grupo3 = factor(gr, levels = levels(kt$grupo3)))
    fila <- data.frame(necesidad = n, grupo = gr,
                       municipios = sum(d$grupo3 == gr),
                       recibieron = sum(d$recibio_bin[d$grupo3 == gr]),
                       pct_crudo = mean(d$y[d$grupo3 == gr]),
                       pct_ajustado = mean(predict(mt, newdata = d2)),
                       coef_pp = NA_real_, ic95_inf = NA_real_, ic95_sup = NA_real_, p = NA_real_)
    if (gr != "intermedio") {
      x <- setNames(rep(0, length(bt)), names(bt))
      x[paste0("grupo3", gr)] <- 1
      inter <- paste0("grupo3", gr, ":necesidad", n)
      if (inter %in% names(x)) x[inter] <- 1
      est <- sum(x * bt); ee <- sqrt(as.numeric(t(x) %*% Vt %*% x))
      fila$coef_pp <- est; fila$ic95_inf <- est - tct * ee; fila$ic95_sup <- est + tct * ee
      fila$p <- 2 * pt(-abs(est / ee), df = gt - 1)
    }
    fila
  }))
}))
print(tab25h %>% mutate(across(where(is.numeric), ~ round(.x, 2))))

guardar("fig25c_periodo_completo_grupo_necesidad_ajustada.png", function(claro) {
  colores <- c("Bastión de Morena" = if (claro) "#F2F2F5" else negro,
               "Intermedio" = if (claro) "#D27AA6" else magenta, "Oposición" = gris)
  d <- tab25h %>%
    mutate(nec = factor(nombres_nec[necesidad], levels = nombres_nec),
           gr = factor(nombres_gr[grupo], levels = nombres_gr),
           marca = case_when(is.na(p) ~ "", p < 0.05 ~ "*", p < 0.10 ~ "+", TRUE ~ ""),
           txt = paste0(sprintf("%.0f%%", pct_ajustado), marca))
  ggplot(d, aes(nec, pct_ajustado, fill = gr)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = txt), position = position_dodge(width = 0.8), vjust = -0.5, size = 3.4,
              colour = if (claro) "#F2F2F5" else negro) +
    scale_fill_manual(values = colores, name = NULL) +
    scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    labs(title = "Todo el periodo de expansión: a igual población, ¿a quién le llegó el banco?",
         subtitle = "% ajustado de municipios sin sucursal en 2021T2 que la recibieron en 2021T3-2024T1",
         x = NULL, y = NULL,
         caption = paste0("Ajustado por población (log), marginación 2020, banca 2019, usos y costumbres y efectos fijos por estado (estandarización). ",
                          "* p < 0.05, + p < 0.10 contra intermedio,\nerrores agrupados por estado. ",
                          "Bastión / oposición: la coalición de Morena ganó / perdió la federal de diputados por más de 10 pp en 2018 y en 2021. ",
                          "Necesidad: k-means (k = 3).")) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.caption = element_text(size = 7.8))
}, ancho = 10.5, alto = 5.5)

write.csv(tab25h, file.path(reporte, "tab25h_periodo_completo_ajustado.csv"), row.names = FALSE, fileEncoding = "UTF-8")

################################################################################
###  REF-R96 5b. FIGURA 2 DEL REPORTE: LLEGADA SEGÚN EL MARGEN CONTINUO DE   ###
###                           2021 (fig26, tab26)                            ###
################################################################################

# Margen con signo: % de la coalición de Morena menos % del bloque rival más votado,
# diputados federales 2021 (positivo = ganó Morena). Intervalos de 5 pp; colas en <= -50 y
# >= +50 (colas). Regresión de recibió (0/100) en las indicadoras de intervalo (sin constante), log de
# población y efectos fijos por estado. Cada punto es el % ajustado por estandarización:
# coeficiente del intervalo + promedio del resto de la predicción. No es una regresión
# discontinua; son promedios ajustados por intervalo.
cortes   <- c(-Inf, seq(-50, 50, 5), Inf)
etq_int  <- c("< −50", paste0(seq(-50, 45, 5), " a ", seq(-45, 50, 5)), "≥ 50")
margen <- base %>%
  filter(bansefi == 0) %>%
  inner_join(voto %>% select(CVE_MUN, margen_coal_fed_2021), by = "CVE_MUN") %>%
  filter(!is.na(margen_coal_fed_2021)) %>%
  mutate(recibio_100 = 100 * recibio_bin,
         intervalo = cut(margen_coal_fed_2021, cortes, right = FALSE, labels = etq_int),
         centro = c(-52.5, seq(-47.5, 47.5, 5), 52.5)[as.integer(intervalo)])
stopifnot(nrow(margen) == 1974)

m26 <- lm(recibio_100 ~ 0 + intervalo + log_pob + factor(CVE_ENT), data = margen)
v26 <- sandwich::vcovCL(m26, cluster = margen$CVE_ENT, type = "HC1", cadjust = TRUE)
X26 <- model.matrix(m26)
es_int <- grepl("^intervalo", colnames(X26))
resto  <- colMeans(X26[, !es_int, drop = FALSE])
gl26   <- length(unique(margen$CVE_ENT)) - 1
tab26 <- bind_rows(lapply(which(es_int), function(j) {
  g <- setNames(rep(0, ncol(X26)), colnames(X26)); g[j] <- 1; g[!es_int] <- resto
  est <- sum(g * coef(m26)); ee <- sqrt(drop(t(g) %*% v26 %*% g))
  data.frame(intervalo = sub("^intervalo", "", colnames(X26)[j]), pct_ajustado = est, error_estandar = ee,
             ic95_inf = est - qt(0.975, gl26) * ee, ic95_sup = est + qt(0.975, gl26) * ee)
})) %>%
  left_join(margen %>% count(intervalo, centro, name = "municipios") %>%
              mutate(intervalo = as.character(intervalo)), by = "intervalo") %>%
  mutate(pct_crudo = as.numeric(tapply(margen$recibio_100, margen$intervalo, mean)[intervalo])) %>%
  select(intervalo, centro, municipios, pct_crudo, pct_ajustado, error_estandar, ic95_inf, ic95_sup)
media26 <- mean(margen$recibio_100)

guardar("fig26_margen_continuo.png", function(claro) {
  txt <- if (claro) "#F2F2F5" else negro
  esc <- 100 / max(tab26$municipios) * 0.25         # barras de conteo: hasta 25% del eje
  ggplot(tab26, aes(x = centro)) +
    annotate("rect", xmin = -10, xmax = 10, ymin = -Inf, ymax = Inf,
             fill = magenta, alpha = if (claro) 0.18 else 0.08) +
    geom_col(aes(y = municipios * esc), width = 4, fill = gris, alpha = 0.45) +
    geom_hline(yintercept = media26, colour = gris, linetype = "dashed", linewidth = 0.5) +
    geom_linerange(aes(ymin = ic95_inf, ymax = ic95_sup), colour = magenta, linewidth = 0.7) +
    geom_point(aes(y = pct_ajustado), colour = magenta, size = 2.4) +
    geom_text(aes(y = municipios * esc, label = municipios), vjust = -0.4, size = 2.5,
              colour = if (claro) "#C9C9D3" else "#55536A") +
    annotate("text", x = 0, y = 104, label = "competido (|margen| < 10 pp)", size = 3.2,
             colour = txt) +
    annotate("text", x = -55, y = media26, label = "promedio", vjust = -0.5, hjust = 0,
             size = 3, colour = gris) +
    scale_x_continuous(breaks = seq(-50, 50, 10), labels = function(x) ifelse(x > 0, paste0("+", x), x)) +
    scale_y_continuous(limits = c(0, 108), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    labs(title = "Llegada de la sucursal según el margen de Morena en la elección federal de 2021",
         subtitle = "% ajustado de municipios sin sucursal en 2021T2 que la recibieron en 2021T3-2024T1, por intervalo de 5 pp",
         x = "Margen de la coalición de Morena sobre el bloque rival, diputados federales 2021 (pp; negativo = perdió)",
         y = NULL,
         caption = paste0("Promedios ajustados por log de población y efectos fijos por estado (estandarización), IC 95% con errores agrupados por estado. ",
                          "Barras grises: número de municipios por intervalo.\n",
                          "Colas agrupadas en < −50 y ≥ +50 pp. No es una regresión discontinua. n = ", nrow(margen),
                          " municipios. Asociación, no causalidad.")) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.caption = element_text(size = 7.8))
}, ancho = 10.5, alto = 5.8)

write.csv(tab26, file.path(reporte, "tab26_margen_continuo.csv"), row.names = FALSE, fileEncoding = "UTF-8")


################################################################################
### REF-R97 5c. FIGURA 1 DEL REPORTE: MOMENTO DE LLEGADA, COMPETIDOS VS. NO  ###
###                        COMPETIDOS (fig27, tab27)                         ###
################################################################################

# Panel A. Panel municipio x trimestre en riesgo (2021T3-2024T1; el municipio sale al recibir
# su primera sucursal). llega (0/100) ~ competido x trimestre (11 coeficientes, sin efecto
# principal) + efectos fijos de trimestre y de estado + los controles del panel de tab20
# (voto de la coalición 2021, IM_2020, sin_banca_2019, log_pob, usos y costumbres). Cada
# punto es la diferencia competido - no competido en la probabilidad trimestral de llegada en
# ese trimestre del calendario. No es un estudio de eventos. Las líneas punteadas son las
# estimaciones agrupadas de tab20 (I1): antes del año previo y en el año previo.
# Panel B. % acumulado de municipios con sucursal al cierre de cada trimestre. Los no
# competidos se ponderan para tener la misma distribución por estado x decil de población que
# los competidos; los competidos en celdas sin no competidos se excluyen (se reporta cuántos).
trims <- c("2021Q3", "2021Q4", "2022Q1", "2022Q2", "2022Q3", "2022Q4", "2023Q1",
           "2023Q2", "2023Q3", "2023Q4", "2024Q1")
etq_trim <- sub("Q", "T", trims)
riesgo27_base <- base %>%
  filter(bansefi == 0) %>%
  mutate(dec_pob = ntile(POB_TOT, 10)) %>%                       # deciles entre los 1,981
  inner_join(voto %>% select(CVE_MUN, voto_coal_fed_2021, margen_coal_fed_2021), by = "CVE_MUN") %>%
  filter(!is.na(margen_coal_fed_2021)) %>%
  mutate(competido_2021 = as.integer(abs(margen_coal_fed_2021) < 10),
         coal_2021_10 = voto_coal_fed_2021 / 10,
         orden_llegada = match(llegada, trims))
stopifnot(nrow(riesgo27_base) == 1974)

riesgo27 <- merge(riesgo27_base, data.frame(orden = seq_along(trims)), by = NULL) %>%
  filter(is.na(orden_llegada) | orden <= orden_llegada) %>%
  mutate(trimestre = factor(etq_trim[orden], levels = etq_trim),
         llega_100 = 100 * as.integer(!is.na(orden_llegada) & orden == orden_llegada))
stopifnot(nrow(riesgo27) == 16351)

m27 <- lm(llega_100 ~ competido_2021:trimestre + coal_2021_10 + IM_2020 + sin_banca_2019 +
            log_pob + uyc + trimestre + factor(CVE_ENT), data = riesgo27)
v27 <- sandwich::vcovCL(m27, cluster = riesgo27$CVE_ENT, type = "HC1", cadjust = TRUE)
nom27 <- paste0("trimestre", etq_trim, ":competido_2021")
nom27 <- ifelse(nom27 %in% names(coef(m27)), nom27, paste0("competido_2021:trimestre", etq_trim))
t27 <- qt(0.975, length(unique(riesgo27$CVE_ENT)) - 1)
tab27 <- data.frame(trimestre = etq_trim, coef = coef(m27)[nom27], error_estandar = sqrt(diag(v27)[nom27])) %>%
  mutate(ic95_inf = coef - t27 * error_estandar, ic95_sup = coef + t27 * error_estandar) %>%
  left_join(riesgo27 %>% group_by(trimestre = as.character(trimestre)) %>%
              summarise(en_riesgo_competidos = sum(competido_2021 == 1),
                        en_riesgo_no_competidos = sum(competido_2021 == 0),
                        llegadas_competidos = sum(llega_100[competido_2021 == 1] > 0),
                        llegadas_no_competidos = sum(llega_100[competido_2021 == 0] > 0), .groups = "drop"),
            by = "trimestre")
rownames(tab27) <- NULL

# Panel B: incidencia acumulada, cruda y ponderada.
celdas <- riesgo27_base %>% group_by(CVE_ENT, dec_pob) %>%
  summarise(n_c = sum(competido_2021 == 1), n_n = sum(competido_2021 == 0), .groups = "drop")
pond <- riesgo27_base %>% left_join(celdas, by = c("CVE_ENT", "dec_pob")) %>%
  mutate(peso = case_when(competido_2021 == 1 & n_n > 0 ~ 1,
                          competido_2021 == 0 & n_c > 0 ~ n_c / n_n,
                          TRUE ~ 0))
excluidos27 <- sum(pond$competido_2021 == 1 & pond$peso == 0)
acum27 <- bind_rows(lapply(seq_along(trims), function(t) {
  pond %>% mutate(tiene = as.integer(!is.na(orden_llegada) & orden_llegada <= t)) %>%
    group_by(competido_2021) %>%
    summarise(pct_ponderado = 100 * weighted.mean(tiene, peso),
              pct_crudo = 100 * mean(tiene), .groups = "drop") %>%
    mutate(trimestre = etq_trim[t], orden = t)
})) %>% mutate(grupo = ifelse(competido_2021 == 1, "Competidos", "No competidos (ponderados)"))
tab27b <- acum27 %>% select(trimestre, grupo, pct_ponderado, pct_crudo)

pooled <- read.csv(file.path(reporte, "tab20_competido_anio_previo_panel.csv"), encoding = "UTF-8")
b_antes  <- pooled$coef[pooled$modelo == "I1"][1]
b_previo <- b_antes + pooled$coef[pooled$modelo == "I1"][2]

paneles27 <- function(claro) {
  txt2 <- if (claro) "#C9C9D3" else "#55536A"
  sombra <- if (claro) 0.18 else 0.08
  etq_x <- paste0(etq_trim, "\n", format(tab27$en_riesgo_competidos, big.mark = ","), " / ",
                  format(tab27$en_riesgo_no_competidos, big.mark = ","))
  a <- ggplot(tab27, aes(x = seq_along(trimestre))) +
    annotate("rect", xmin = 7.5, xmax = 11.5, ymin = -Inf, ymax = Inf, fill = magenta, alpha = sombra) +
    geom_hline(yintercept = 0, colour = gris, linewidth = 0.5) +
    annotate("segment", x = 7.6, xend = 11.4, y = b_previo, yend = b_previo,
             colour = if (claro) "#F2F2F5" else negro, linetype = "dashed", linewidth = 0.4) +
    annotate("segment", x = 0.6, xend = 7.4, y = b_antes, yend = b_antes,
             colour = if (claro) "#F2F2F5" else negro, linetype = "dashed", linewidth = 0.4) +
    geom_linerange(aes(ymin = ic95_inf, ymax = ic95_sup), colour = magenta, linewidth = 0.7) +
    geom_point(aes(y = coef), colour = magenta, size = 2.4) +
    annotate("text", x = 9.5, y = Inf, label = "año previo a la elección", vjust = 1.5, size = 3.2,
             colour = if (claro) "#F2F2F5" else negro) +
    scale_x_continuous(breaks = seq_along(etq_trim), labels = etq_x, expand = expansion(add = 0.4)) +
    labs(title = "A. Diferencia competido - no competido en la probabilidad trimestral de llegada",
         x = "Trimestre (abajo: municipios en riesgo, competidos / no competidos)", y = "pp") +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.title = element_text(size = 12),
                        axis.text.x = element_text(size = 8))
  b <- ggplot(acum27, aes(x = orden, y = pct_ponderado, colour = grupo)) +
    annotate("rect", xmin = 7.5, xmax = 11.5, ymin = -Inf, ymax = Inf, fill = magenta, alpha = sombra) +
    geom_line(linewidth = 1) + geom_point(size = 1.8) +
    geom_text(data = acum27 %>% filter(orden == max(orden)),
              aes(label = paste0(grupo, ": ", round(pct_ponderado), "%")), hjust = 0, nudge_x = 0.2, size = 3.2) +
    scale_colour_manual(values = c("Competidos" = magenta, "No competidos (ponderados)" = gris), guide = "none") +
    scale_x_continuous(breaks = seq_along(etq_trim), labels = etq_trim, expand = expansion(add = c(0.4, 3.6))) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    labs(title = "B. % acumulado de municipios con sucursal", x = NULL, y = NULL) +
    tema(claro) + theme(panel.grid.major.x = element_blank(), plot.title = element_text(size = 12),
                        axis.text.x = element_text(size = 8))
  grande <- theme(plot.title = element_text(size = 14), plot.caption = element_text(size = 7.8))
  list(
    a = a + labs(title = "Los municipios competidos recibieron más sucursales solo en el año previo a la elección",
                 subtitle = "Diferencia competido − no competido en la probabilidad trimestral de recibir la primera sucursal (pp, IC 95%)",
                 caption = paste0("Panel municipio x trimestre en riesgo (16,351 obs.; 1,974 municipios sin sucursal en 2021T2 con voto federal 2021). Competido = |margen de la coalición de Morena 2021| < 10 pp.\n",
                                  "Coeficientes de competido x trimestre con efectos fijos de trimestre y estado, voto de la coalición 2021, IM 2020, banca 2019, log de población y usos y costumbres;\n",
                                  "errores agrupados por estado. No es un estudio de eventos: es la diferencia en cada trimestre del calendario. Punteadas: estimaciones agrupadas (tab20),\n",
                                  sprintf("%+.1f", b_antes), " pp antes del año previo y ", sprintf("%+.1f", b_previo), " pp en el año previo. Asociación, no causalidad.")) + grande,
    b = b + labs(title = "Porcentaje acumulado de municipios con sucursal: competidos y no competidos",
                 subtitle = "Municipios sin sucursal en 2021T2 con voto federal 2021 (n = 1,974); no competidos ponderados por estado y decil de población",
                 caption = paste0("Competido = |margen de la coalición de Morena 2021| < 10 pp. Los no competidos se ponderan a la distribución de los competidos por estado x decil de población;\n",
                                  "se excluyen ", excluidos27, " competidos sin pareja en su celda. Sombreado: año previo a la elección (2023T2-2024T1). Asociación, no causalidad.")) + grande)
}
guardar("fig27a_competido_por_trimestre.png", function(claro) paneles27(claro)$a, ancho = 10.5, alto = 5.8)
guardar("fig27b_incidencia_acumulada.png",   function(claro) paneles27(claro)$b, ancho = 10.5, alto = 5.5)

write.csv(tab27,  file.path(reporte, "tab27_competido_por_trimestre.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab27b, file.path(reporte, "tab27b_incidencia_acumulada.csv"), row.names = FALSE, fileEncoding = "UTF-8")


################################################################################
###                                6. GUARDAR                                ###
################################################################################

write.csv(tab25,  file.path(reporte, "tab25_competido_anio_previo.csv"),         row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tab25c, file.path(reporte, "tab25c_anio_previo_grupo_necesidad.csv"),  row.names = FALSE, fileEncoding = "UTF-8")
message("Listo: tab25, tab25c y tab25e-h; figuras 24b, 25b y 25c")
