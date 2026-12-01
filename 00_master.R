if (!require ("pacman")) install.packages ("pacman", repos = "https://cloud.r-project.org")
pacman::p_load (here)
here::i_am("00_master.R")

################################################################################
###                   CORREMOS TODO EL PROYECTO, EN ORDEN                    ###
################################################################################

# Desde la raíz del proyecto: Rscript --vanilla 00_master.R (o Source en RStudio).
# Cada script corre en su propia sesión limpia de R (Rscript --vanilla): lee sus insumos de
# Raw_Data/ o Clean_Data/ y guarda sus salidas en Clean_Data/ u Output/, sin depender de
# objetos que haya dejado otro script. Raw_Data/ nunca se modifica.

################################################################################
###                   REVISAMOS LOS PAQUETES                                 ###
################################################################################

paquetes <- c("pacman", "here", "tidyverse", "dplyr", "tidyr", "stringr", # REVISAMOS QUE ESTEN
              "purrr", "sf", "writexl", "sandwich", "ggplot2",           # INSTALADOS LOS PAQUETES
              "patchwork", "lmtest")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]        # QUE USAN LOS SCRIPTS
if (length(faltan) > 0) install.packages(faltan, repos = "https://cloud.r-project.org")  # CRAN OFICIAL

################################################################################
###                   ORDEN DE LOS SCRIPTS                                   ###
################################################################################

pasos <- c(                                   # DE MENOS A MAS: CADA PASO USA LO QUE GUARDO EL ANTERIOR
  "Scripts/01_marginacion.R",                 # clean_base_marginacion (el molde: 2,469 municipios)
  "Scripts/02_bancos_trimestre.R",            # clean_base_bancos_bienestar (municipio x trimestre)
  "Scripts/03_bancos_municipio.R",            # Base_bancos_municipio (bansefi, llegada)
  "Scripts/04_electoral.R",                   # morena_wins (no guarda base; la usa CERTIFICAR)
  "Scripts/05_sucursales_llegada.R",          # sucursales_llegada
  "Scripts/06_morena_municipal.R",            # márgenes de Morena 2018-2024
  "Scripts/07_morena_poder_2021T2.R",         # morena_poder_2021T2
  "Scripts/08_base_maestra.R",                # base_maestra (v1)
  "Scripts/09_vecinos.R",                     # vecinos_distancias (el paso más lento: 1 a 3 minutos)
  "Scripts/10_morena_trimestral.R",           # morena_trimestral
  "Scripts/11_base_maestra_v2.R",             # base_maestra_v2 y su diccionario
  "Scripts/12_validacion_2022T1.R",           # validacion_2022T1
  "CERTIFICAR",                               # base_maestra_v2 = nuestros scripts 01 a 04
  "Scripts/13_tablas.R",                      # tab02, tab08, tab13, tab14, tab15
  "Scripts/14_voto_federal.R",                # voto_federal_morena, tab17
  "Scripts/15_eleccion_2024.R",               # voto_federal_2024, tab18
  "Scripts/16_simple_vs_multiple.R",          # tab19
  "Scripts/17_llegada_bisagra.R",             # tab22
  "Scripts/18_figuras_extra.R",               # tab24, tab24b, fig22, fig23
  "Scripts/19_riesgo_y_competidos.R",         # tab20, tab21
  "Scripts/20_competido_anio_previo.R",       # tab25 a tab27b, fig24b a fig27b (usa tab20)
  "Scripts/21_figuras_finales.R",             # fig01, fig02, fig13, fig14, fig28a, fig28b, fig29; tab28 a tab29
  "Scripts/22_modelo_principal.R"             # tab11, tab11b (modelo de la sección 4 completo)
)

################################################################################
###                   CERTIFICAMOS LA BASE CON NUESTROS SCRIPTS              ###
################################################################################

# Donde nuestros scripts (01 a 04) y los de Razo producen lo mismo, mandan los nuestros.
# Si la base que usan las tablas (base_maestra_v2) no coincide, se detiene todo lo que sigue.

certificar <- function() {
  v2 <- read.csv(here("Clean_Data", "base_maestra_v2.csv"), encoding = "UTF-8",
                 colClasses = c(CVE_MUN = "character", CVE_ENT = "character"))
  marg <- readRDS(here("Clean_Data", "clean_base_marginacion.rds"))      # 01
  trim <- readRDS(here("Clean_Data", "clean_base_bancos_bienestar.rds")) # 02
  banc <- readRDS(here("Clean_Data", "Base_bancos_municipio.rds"))       # 03
  entorno <- new.env()                                                   # 04 (no guarda base)
  invisible(capture.output(suppressMessages(suppressWarnings(
    sys.source(here("Scripts", "04_electoral.R"), envir = entorno)))))
  elec <- entorno$base_electoral
  t24 <- trim[trim$periodo == "2024Q1", ]
  igual <- function(x, y) sum(xor(is.na(x), is.na(y)) | (!is.na(x) & !is.na(y) & x != y))
  m <- function(d, clave) match(v2$CVE_MUN, d[[clave]])
  morena <- c(morena_true = 1, morena_false = 0, sin_partido = NA)[elec$morena_wins]
  pruebas <- c(
    "Universo: mismos 2,469 municipios que CONAPO (01)" =
      as.integer(!(nrow(v2) == 2469 && setequal(v2$CVE_MUN, marg$CVE_MUN))),
    "IM_2020 (01)" = igual(round(v2$IM_2020, 9), round(marg$IM_2020[m(marg, "CVE_MUN")], 9)),
    "POB_TOT (01)" = igual(v2$POB_TOT, marg$POB_TOT[m(marg, "CVE_MUN")]),
    "suc_2024T1 = suc_bienestar 2024Q1 (02)" = igual(v2$suc_2024T1, t24$suc_bienestar[m(t24, "cve_mun")]),
    "bansefi = bansefi_21Q2 (03)" = igual(v2$bansefi, as.integer(banc$bansefi_21Q2[m(banc, "cve_mun")])),
    "llegada = llegada_21Q3_24Q1 (03)" = igual(v2$llegada, banc$llegada_21Q3_24Q1[m(banc, "cve_mun")]),
    "suc_2021T2 = suc_21Q2 (03)" = igual(v2$suc_2021T2, banc$suc_21Q2[m(banc, "cve_mun")]),
    "morena_alcalde = morena_wins (04)" = igual(v2$morena_alcalde, morena[m(elec, "CVE_MUN")])
  )
  print(data.frame(prueba = names(pruebas), diferencias = unname(pruebas)), row.names = FALSE, right = FALSE)
  all(pruebas == 0)
}

################################################################################
###                   CORREMOS LOS PASOS                                     ###
################################################################################

dir.create(here("Clean_Data"), showWarnings = FALSE)                    # CREAMOS LAS CARPETAS DE SALIDA
dir.create(here("Output", "tablas"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("Output", "figuras"), showWarnings = FALSE, recursive = TRUE)

resumen <- data.frame(paso = character(), resultado = character(), segundos = numeric())
for (paso in pasos) {
  cat("\n==========", paso, "==========\n")
  inicio <- Sys.time()
  if (paso == "CERTIFICAR") {
    ok <- tryCatch(certificar(), error = function(e) { message(conditionMessage(e)); FALSE })
  } else {
    salida <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(here(paso))),
                      stdout = TRUE, stderr = TRUE, env = "LANG=en_US.UTF-8")   # UTF-8 PARA ACENTOS Y Ñ
    estado <- attr(salida, "status")
    ok <- is.null(estado) || estado == 0
    cat(tail(salida, if (ok) 6 else 30), sep = "\n")
  }
  resumen[nrow(resumen) + 1, ] <- list(paso, if (ok) "OK" else "ERROR",
                                        round(as.numeric(difftime(Sys.time(), inicio, units = "secs"))))
  if (!ok) break                              # SI UN PASO FALLA, NO SEGUIMOS CON DATOS VIEJOS
}

cat("\n\n#################### RESUMEN ####################\n")
print(resumen, row.names = FALSE, right = FALSE)
if (any(resumen$resultado != "OK") || nrow(resumen) < length(pasos)) {
  mensaje <- paste("NO TERMINÓ: se detuvo en", resumen$paso[nrow(resumen)])
  if (interactive()) stop(mensaje, call. = FALSE)   # EN RSTUDIO SE DETIENE SIN CERRAR LA SESION
  cat("\n", mensaje, "\n", sep = "")
  quit(status = 1)                                  # DESDE LA TERMINAL, SALE CON ERROR
}
cat("\nTODO CORRIÓ: ", nrow(resumen), " pasos.\n", sep = "")
