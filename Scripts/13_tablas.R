################################################################################
###                          13. TABLAS DEL REPORTE                          ###
################################################################################

# Desde la raíz del proyecto: Rscript Scripts/13_tablas.R (o Source en RStudio).
# Lee de Clean_Data/ y escribe en Output/tablas/ (rutas con here()).
# Opcional: Rscript Scripts/13_tablas.R "ruta/a/datos" "ruta/de/salida"
# Dependencia: sandwich (modelos).
#
# Versión mínima (30-nov): solo las tablas que cita el reporte:
#   tab02 (muestra), tab08 (modelo B), tab13 (modelo C), tab14 (robustez) y tab15
#   (validación del salto de 2022T1), más notas_tablas.csv.

if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
here::i_am("Scripts/13_tablas.R")
argumentos <- commandArgs(trailingOnly = TRUE)
if (length(argumentos) > 2L) stop("Uso: Rscript 13_tablas.R [carpeta_datos] [carpeta_de_salida]")
datos <- if (length(argumentos) >= 1L) argumentos[1L] else here::here("Clean_Data")
salida <- if (length(argumentos) == 2L) argumentos[2L] else here::here("Output", "tablas")
for (paquete in c("sandwich")) {
  if (!requireNamespace(paquete, quietly = TRUE)) {
    stop(sprintf('Instala el paquete con install.packages("%s").', paquete))
  }
}

leer <- function(nombre) {
  ruta <- file.path(datos, nombre)
  if (!file.exists(ruta)) stop("Falta el archivo ", ruta)
  encabezado <- names(read.csv(ruta, nrows = 0, encoding = "UTF-8", check.names = FALSE))
  clases <- c(CVE_MUN = "character", CVE_ENT = "character")
  read.csv(ruta, encoding = "UTF-8", check.names = FALSE, na.strings = c("", "NA"),
           colClasses = clases[intersect(names(clases), encabezado)])
}

maestra <- "base_maestra_v2.csv"
archivo_diccionario <- "diccionario_base_maestra_v2.csv"
archivo_validacion <- "validacion_2022T1.csv"
archivo_cambios <- "validacion_2022T1_municipios_distintos.csv"
diccionario <- leer(archivo_diccionario)
base <- leer(maestra)
if (!setequal(names(base), diccionario$variable)) stop("La base y el diccionario no coinciden.")
stopifnot(
  nrow(base) == 2469L, !anyNA(base$CVE_MUN), !anyDuplicated(base$CVE_MUN),
  all(grepl("^[0-9]{5}$", base$CVE_MUN)), all(substr(base$CVE_MUN, 1, 2) == base$CVE_ENT),
  all(base$bansefi %in% 0:1), all(is.na(base$recibio_bin[base$bansefi == 1])),
  all(base$POB_TOT > 0), all(base$q_marg %in% 1:5), all(base$q_banca %in% 0:5),
  all(base$sin_banca_2019 == as.integer(base$q_banca == 0))
)

# REF-R53 MUESTRAS: riesgo = sin Bansefi (1,981); principal = con alcalde de partido en 2021T2 (1,557); nunca (500)
riesgo <- base[base$bansefi == 0, ]
principal <- riesgo[!is.na(riesgo$morena_alcalde), ]
nunca <- riesgo[riesgo$recibio_bin == 0, ]
sin_alcalde <- riesgo[is.na(riesgo$morena_alcalde), ]
sin_eleccion <- grepl("sin elecci.n en la base", sin_alcalde$alc_motivo_na, ignore.case = TRUE)
concejos <- sin_alcalde$alc_status %in% c("appointed", "cancelled")
stopifnot(
  nrow(riesgo) == 1981L, nrow(principal) == 1557L, nrow(nunca) == 500L,
  all(riesgo$recibio_bin %in% 0:1), all(principal$morena_alcalde_mayoria %in% 0:1),
  all(sin_alcalde$uyc + as.integer(sin_eleccion) + as.integer(concejos) == 1)
)

tablas <- list()
notas <- list()
registrar <- function(archivo, titulo, tabla, fuente, muestra, n, nota = "") {
  tablas[[archivo]] <<- tabla
  notas[[archivo]] <<- data.frame(archivo, titulo, fuente, muestra, n, nota)
}

muestra_principal <- "Sin Bansefi y con alcalde de partido observado en 2021T2"

# REF-R54 Tabla 2. Construcción de la muestra.
flujo <- data.frame(
  etapa = c("Universo", "Con sucursal en 2021T2 (Bansefi)", "Sin Bansefi",
            "Sin alcalde de partido en 2021T2", "Usos y costumbres",
            "Sin elección en la base", "Concejo o elección cancelada",
            "Muestra principal", "Recibió sucursal", "Nunca recibió"),
  pertenece_a = c(NA, "Universo", "Universo", "Sin Bansefi", rep("Sin alcalde de partido en 2021T2", 3),
                  "Sin Bansefi", rep("Muestra principal", 2)),
  n = c(nrow(base), sum(base$bansefi == 1), nrow(riesgo), nrow(sin_alcalde),
        sum(sin_alcalde$uyc), sum(sin_eleccion), sum(concejos), nrow(principal),
        sum(principal$recibio_bin == 1), sum(principal$recibio_bin == 0))
)
registrar("tab02_muestra.csv", "Construcción de la muestra", flujo, maestra,
          "Universo municipal CONAPO 2020", nrow(base))

# REF-R57 Modelos lineales con inferencia agrupada por estado.
politica <- "morena_alcalde_mayoria"
necesidad <- c("IM_2020", "sin_banca_2019")
terminos_b <- c(necesidad, "log_pob")
terminos_c <- c(politica, terminos_b)

ajustar <- function(muestra, terminos, interes = terminos, efectos_estado = TRUE, ponderar = FALSE) {
  muestra <- muestra[complete.cases(muestra[, c("recibio_bin", terminos, "CVE_ENT", "POB_TOT")]), ]
  regresores <- c(terminos, if (efectos_estado) "factor(CVE_ENT)")
  formula <- reformulate(regresores, "recibio_bin")
  muestra$peso_modelo <- if (ponderar) muestra$POB_TOT else 1
  modelo <- lm(formula, data = muestra, weights = peso_modelo, na.action = na.fail)
  if (anyNA(coef(modelo)[interes])) stop("Coeficiente no identificado: ", paste(interes, collapse = ", "))
  n_estados <- length(unique(muestra$CVE_ENT))
  gl <- n_estados - 1L
  vcov <- sandwich::vcovCL(modelo, cluster = muestra$CVE_ENT, type = "HC1", cadjust = TRUE)
  estimacion <- coef(modelo)[interes]
  ee <- sqrt(diag(vcov)[interes])
  margen <- qt(0.975, gl) * ee
  data.frame(variable = interes, coef_pp = 100 * estimacion, error_estandar_pp = 100 * ee,
             ic95_inf_pp = 100 * (estimacion - margen), ic95_sup_pp = 100 * (estimacion + margen),
             n = nobs(modelo), n_estados, r2 = summary(modelo)$r.squared,
             efectos_fijos_estado = efectos_estado, row.names = NULL)
}

nota_modelos <- paste("Modelo lineal de probabilidad. Errores HC1 agrupados por estado con ajuste",
                     "por número de grupos. IC con t de Student y G−1 grados de libertad.",
                     "IM_2020 más alto = menor marginación.")
# REF-R58 MODELO B (tab08): necesidad, en la muestra principal
modelo_b <- ajustar(principal, terminos_b)
registrar("tab08_modelo_b.csv", "Modelo B: necesidad", modelo_b, maestra,
          muestra_principal, modelo_b$n[1], nota_modelos)

diferencia_minima <- function(ee_pp, gl, potencia = 0.8) {
  critico <- qt(0.975, gl)
  potencia_menos_meta <- function(parametro) {
    pt(-critico, gl, ncp = parametro) + pt(critico, gl, ncp = parametro, lower.tail = FALSE) - potencia
  }
  uniroot(potencia_menos_meta, c(0, 10))$root * ee_pp
}
# REF-R61 MODELO C (tab13): necesidad y Morena, en la muestra principal
modelo_c <- ajustar(principal, terminos_c)
stopifnot(all(c(modelo_b$n, modelo_c$n) == nrow(principal)))
modelo_c$diferencia_minima_detectable_pp <- vapply(seq_len(nrow(modelo_c)), function(i) {
  diferencia_minima(modelo_c$error_estandar_pp[i], modelo_c$n_estados[i] - 1L)
}, numeric(1))
registrar("tab13_modelo_c.csv", "Modelo C: necesidad y Morena", modelo_c, maestra,
          muestra_principal, modelo_c$n[1],
          paste(nota_modelos, "Diferencia mínima detectable aproximada con el EE agrupado estimado,",
                "prueba bilateral al 5%, potencia del 80% y G−1 grados de libertad."))

# REF-R62 Tabla 14. En R10 solo se actualizan las llegadas que difieren entre series.
cambios <- leer(archivo_cambios)
posicion <- match(cambios$CVE_MUN, base$CVE_MUN)
stopifnot(nrow(cambios) == 14L, !anyDuplicated(cambios$CVE_MUN), !anyNA(posicion),
          all(base$bansefi[posicion] == 0),
          all(ifelse(is.na(base$llegada[posicion]), "nunca", base$llegada[posicion]) == cambios$llegada_serie_usada),
          all(grepl("^(nunca|2021Q[34]|202[23]Q[1-4]|2024Q1)$", cambios$llegada_serie_obs)))
alternativa <- base
alternativa$recibio_bin[posicion] <- as.integer(cambios$llegada_serie_obs != "nunca")
principal_alternativa <- alternativa[match(principal$CVE_MUN, alternativa$CVE_MUN), ]
stopifnot(nrow(alternativa) == nrow(base), sum(alternativa$recibio_bin == 0, na.rm = TRUE) == nrow(nunca))

prueba <- function(id, especificacion, muestra = principal, terminos = terminos_c,
                   interes = politica, efectos_estado = TRUE, ponderar = FALSE) {
  cbind(prueba = id, especificacion,
        ajustar(muestra, terminos, interes, efectos_estado, ponderar))
}
robustez <- rbind(
  prueba("R1a", "Alcalde de Morena en 2021T2", terminos = c("morena_alcalde", terminos_b),
         interes = "morena_alcalde"),
  prueba("R1b", "Proporción de la ventana con alcalde de Morena",
         terminos = c("prop_morena_alcalde", terminos_b), interes = "prop_morena_alcalde"),
  prueba("R1c", "Morena ganó la elección municipal de 2021",
         terminos = c("morena_gana_2021", terminos_b), interes = "morena_gana_2021"),
  prueba("R2a", "Proporción de la ventana con alcalde de Morena sin coalición",
         terminos = c("prop_morena_alcalde_sola", terminos_b), interes = "prop_morena_alcalde_sola"),
  prueba("R2b", "Proporción de la ventana con alcalde de Morena, PT o PVEM",
         terminos = c("prop_morena_alcalde_aliados", terminos_b), interes = "prop_morena_alcalde_aliados"),
  prueba("R3", "Proporción de la ventana con gobernador de Morena",
         terminos = c("prop_morena_gobernador", terminos_b), interes = "prop_morena_gobernador",
         efectos_estado = FALSE),
  prueba("R4", "Sin Oaxaca", muestra = principal[principal$oaxaca == 0, ]),
  prueba("R5", "Sucursales comerciales por 10 mil adultos en vez del indicador binario",
         terminos = c(politica, "IM_2020", "suc_bm_pc_2019", "log_pob")),
  prueba("R6", "Excluye las observaciones marcadas en revisar",
         muestra = principal[is.na(principal$revisar), ]),
  prueba("R7", "Ponderado por población total 2020", ponderar = TRUE),
  prueba("R8a", "Modelo B en todos los municipios sin Bansefi: marginación",
         muestra = riesgo, terminos = terminos_b, interes = "IM_2020"),
  prueba("R8b", "Modelo B en todos los municipios sin Bansefi: sin banca",
         muestra = riesgo, terminos = terminos_b, interes = "sin_banca_2019"),
  # REF-R63 La cercanía se mide en 2021T2, antes de la expansión. Las versiones de 2024T1 valen 0
  # justo en los municipios que recibieron sucursal, así que dependen del resultado.
  prueba("R9a", "Control adicional: vecino con sucursal en 2021T2",
         terminos = c(terminos_c, "vecino_con_suc_2021T2")),
  prueba("R9b", "Control adicional: distancia a la red de sucursales de 2021T2",
         terminos = c(terminos_c, "dist_suc_2021T2_km")),
  prueba("R10", "Llegada con la serie alternativa", muestra = principal_alternativa)
)
registrar("tab14_robustez.csv", "Robustez de los modelos", robustez,
          paste(maestra, archivo_cambios, sep = " / "), "Muestra principal salvo los cambios indicados",
          nrow(principal),
          paste(nota_modelos, "Cada fila indica su n. Las proporciones se interpretan para un cambio de 0 a 1.",
                "R9 usa medidas de cercanía de 2021T2, antes de la expansión.",
                "En R10 dos de los 14 cambios de fecha modifican el resultado binario en la base completa."))

# REF-R64 Tabla 15. Validación del salto de 2022T1.
validacion <- leer(archivo_validacion)
periodos <- c("2021Q3", "2021Q4", paste0("2022Q", 1:4), "2023Q1")
validacion <- validacion[match(periodos, validacion$periodo),
                          c("periodo", "n_bienestar", "n_bienestar_obs", "dif_abs_bansefi",
                            "dif_abs_sin_bansefi", "llegadas_persistencia",
                            "llegadas_primera_aparicion", "llegadas_serie_obs")]
stopifnot(identical(validacion$periodo, periodos))
validacion$periodo <- sub("Q", "T", validacion$periodo, fixed = TRUE)
names(validacion)[1:3] <- c("trimestre", "sucursales_serie_principal", "sucursales_serie_alternativa")
registrar("tab15_validacion_2022T1.csv", "Validación del salto de 2022T1", validacion,
          archivo_validacion, "Totales del universo. Llegadas en municipios sin Bansefi", nrow(base),
          paste("2021T3–2023T1. Las diferencias suman las diferencias absolutas de sucursales",
                "por municipio en cada estrato. La población en riesgo es de 1,981 municipios."))

dir.create(salida, recursive = TRUE, showWarnings = FALSE)
for (archivo in names(tablas)) {
  write.csv(tablas[[archivo]], file.path(salida, archivo), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
write.csv(do.call(rbind, unname(notas)), file.path(salida, "notas_tablas.csv"),
          row.names = FALSE, na = "", fileEncoding = "UTF-8")
message("Se generaron ", length(tablas), " tablas y un archivo de notas en ", normalizePath(salida))
