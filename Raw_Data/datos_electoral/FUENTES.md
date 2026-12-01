# Fuentes electorales (descargadas 27-nov-2026)
- diputados_federales/: INE, Sistema de Consulta de la Estadística de las Elecciones (SICEE), Diputaciones Federales MR 2018/2021/2024, nivel municipal (_NAL_MUN). Clave INE (ID_ESTADO, ID_MUNICIPIO), NO INEGI. 2018 y 2021 en latin1; 2024 en UTF-8. 2021 trae filas ID_MUNICIPIO=0 (quitar). ZIP originales en ~/Downloads.
- magar/aymu1989-on.incumbents.csv: Magar, E. (repo emagar/elecRetrns). Ganador por municipio y año de elección. NO trae fecha de toma de posesión.
- magar/aymu1970-on.coalAgg.csv: Magar (elecRetrns). Votos municipales con fecha de elección (date, AAAAMMDD) y status.
- magar/tablaEquivalenciasSeccionalesDesde1994.csv: Magar (emagar/mxDistritos). Puente sección -> inegi / ife2018 / ife2021 / ife2024.
- magar/new-mun-parents-1989on.csv: Magar (emagar/elecRetrns, ancillary/). Municipio nuevo -> municipio padre.

## Regla "alcalde en funciones en 2021T2" (abr-jun 2021)
Ganador de la última elección municipal con fecha (coalAgg$date) < 2021-01-01. Entre nov-2020 y may-2021 no hubo elecciones municipales; los ganadores de jun-2021 tomaron posesión de sep-2021 a ene-2022 (fuentes de prensa por estado, ver cuaderno). Hidalgo oct-2020 cuenta (tomaron posesión 15-dic-2020).
Prueba 27-nov: 2,463/2,469 municipios CONAPO con elección previa; 6 sin dato (3 Morelos, 1 BC, 1 Campeche, 1 Chiapas: municipios nuevos). status: 2,428 ok, 19 extra, 9 missing, 4 cancelled, 1 appointed. 411 con elección "1992" = usos y costumbres de Oaxaca -> NA.

## Agregado 29-nov (desde la entrega de Razo, 3_Insumos)
- magar/goed1961-on_github.csv: Magar, E. (emagar/elecRetrns). Elecciones de gobernador por estado; versión de GitHub del 24-nov-2026. La usa 02_morena_poder_2021T2.R (gobernador en funciones en 2021T2).
- base_maestra_Razo.{csv,rds}: NO es dato crudo. Es la base maestra de Razo (2,469 x 34), idéntica a Parte_Razo/Entrega_Razo_2026-11-29/2_Resultados/D_bases_unidas/base_maestra.*. Está aquí solo porque Scripts/Cleanup_base_electoral.R (línea 21) la lee de esta ruta; pasará a Clean_Data/base_maestra.* cuando se cambie esa línea.
