# Arquitectura y funcionamiento del sistema

**Proyecto:** Banco del Bienestar: llegada de sucursales, marginación y Morena (2021T2 a 2024T1).
**Curso:** Herramientas de Análisis Cuantitativo (Adrián Lucardi), ITAM, otoño 2026.
**Autores del código:** Lan (scripts 01 a 04) y Rodrigo Razo (scripts 05 a 22).

Esta carpeta es autónoma: tiene los datos crudos, todo el código y lo necesario para regenerar
cada base limpia, tabla y figura desde cero, sin depender de ninguna otra carpeta.

---

## 1. Cómo correr todo

**Requisitos:** R 4.6 o posterior (probado con R 4.6.1 en macOS 26.6.2) y conexión a internet
solo la primera vez, si falta algún paquete.

Desde la Terminal, parado en la raíz de esta carpeta:

```bash
Rscript --vanilla 00_master.R
```

O desde RStudio: abrir `lucardi_conapo_MASTER.Rproj`, abrir `00_master.R` y presionar **Source**.

Al terminar debe aparecer una tabla `RESUMEN` con los 23 pasos en `OK` y el mensaje
`TODO CORRIÓ: 23 pasos.` La corrida completa tarda entre un minuto y medio y cuatro minutos,
según la máquina; el paso más lento es `09_vecinos.R` (geometría de los polígonos municipales).

Si un paso falla, `00_master.R` se detiene en ese paso y muestra las últimas 30 líneas del error.
No sigue con los siguientes, para que ninguna tabla se construya con datos viejos.

---

## 2. Estructura de carpetas

```
lucardi_conapo_MASTER/
├── 00_master.R                            Orquestador: corre todo, en orden
├── lucardi_conapo_MASTER.Rproj            Proyecto de RStudio (define la raíz para here())
├── ARQUITECTURA_Y_FUNCIONAMIENTO_SISTEMA.md   Este documento
├── Cross_Reference_Master.xlsx            Mapa de scripts, bases, variables y afirmaciones
├── Scripts/                               01 a 22, uno por etapa
├── Raw_Data/                              Datos crudos (solo lectura)
│   ├── datos_marginacion/                 CONAPO 2020 y su diccionario
│   ├── datos_sucursales_bienestar/        Sucursales del Banco del Bienestar (CNBV) y su LEEME.md
│   ├── datos_electoral/                   Elecciones (Magar: ayuntamientos, gobernadores, elecRetrns)
│   └── datos_geo/                         Polígonos municipales INEGI 2020
├── Clean_Data/                            Bases intermedias (las genera el código)
├── Output/
│   ├── tablas/                            Tablas finales (csv)
│   └── figuras/{documento,diapositivas}/  Figuras finales (png), en dos tamaños
└── old_folder_shit/                       Archivo de la carpeta de trabajo anterior (ver abajo)
```

`old_folder_shit/` (solo en la copia de trabajo; la versión de entrega no la incluye) guarda lo que había en la carpeta de trabajo anterior y no está arriba:
documentos y PDFs de apoyo (`Docs/`), notas, versiones anteriores de scripts y salidas, fuentes
originales que el pipeline no usa, y el historial de git en un solo archivo
(`historial_git_lucardi_conapo.bundle`; se recupera con
`git clone historial_git_lucardi_conapo.bundle`). **Ningún paso de `00_master.R` lee nada de esa
carpeta**: es solo archivo.

**Reglas de la estructura:**

- **`Raw_Data/` nunca se modifica.** Sus archivos y carpetas están protegidos contra escritura
  (`chmod a-w`). Ningún script escribe ahí.
- **`Clean_Data/` y `Output/` se pueden borrar sin perder nada.** `00_master.R` las vuelve a crear
  y las llena de nuevo.
- **Todas las rutas son relativas a la raíz del proyecto** con `here::here()`. Cada script declara
  su lugar con `here::i_am("Scripts/NN_nombre.R")`, así que corre igual en cualquier computadora y
  en cualquier carpeta, sin `setwd()`.

---

## 3. Secuencia de ejecución

`00_master.R` corre cada script en **su propia sesión limpia de R** (`Rscript --vanilla`). Un script
no ve los objetos de otro: solo lo que el anterior guardó en `Clean_Data/`. Esto garantiza que
ninguna tabla dependa de algo que quedó en la memoria de RStudio.

| Paso | Script | Qué hace | Lee | Guarda |
|---|---|---|---|---|
| 01 | `01_marginacion.R` | Limpia la marginación CONAPO 2020: el molde de 2,469 municipios. | `marginacion_2020.csv` | `clean_base_marginacion` (csv, rds) |
| 02 | `02_bancos_trimestre.R` | Panel de sucursales del Banco del Bienestar por municipio y trimestre. | `sucursales_bienestar_obs.csv`, 01 | `clean_base_bancos_bienestar` (csv, rds) |
| 03 | `03_bancos_municipio.R` | Una fila por municipio: Bansefi en 2021T2, trimestre de llegada y sucursales. | 02 | `Base_bancos_municipio` (csv, rds) |
| 04 | `04_electoral.R` | Morena en el ayuntamiento al corte (`morena_wins`); valida contra la base congelada de Razo. | `aymu1970-on.coalAgg.csv`, `base_maestra_Razo.rds`, 01 | nada (lo usa CERTIFICAR) |
| 05 | `05_sucursales_llegada.R` | Estrato Bansefi y llegada por municipio (regla persistente y regla de primera aparición). | `sucursales_bienestar.csv`, 01 | `sucursales_llegada.csv` |
| 06 | `06_morena_municipal.R` | Victoria y margen de Morena en ayuntamientos 2018, 2021 y 2024. | `aymu1970-on.coalAgg.csv`, 01 | `morena_ayuntamientos_2018_2024` (ancho, largo) |
| 07 | `07_morena_poder_2021T2.R` | Alcalde y gobernador de Morena en funciones en 2021T2. | Magar (ayuntamientos, gobernadores), 01 | `morena_poder_2021T2.csv`, `calendario_alcaldes_2021T2.csv` |
| 08 | `08_base_maestra.R` | Base maestra v1: une marginación, sucursales, banca 2019 y Morena. | 01, 05, 06, 07, `panel_municipio_uso.csv`, `crosswalk_municipios.csv` | `base_maestra` (csv, rds) y dos revisiones de calidad |
| 09 | `09_vecinos.R` | Municipios vecinos y distancia a la sucursal más cercana. | `municipios_inegi_2020.gpkg`, `babien.csv`, 05 | `vecinos_distancias.csv`, `vecinos_resumen_nunca.csv` |
| 10 | `10_morena_trimestral.R` | Quién gobernaba (alcalde y gobernador) en cada trimestre, 2021T2 a 2024T1. | Magar, 01, 05, 07 | `morena_trimestral.csv` y su versión `.xlsx` |
| 11 | `11_base_maestra_v2.R` | Base maestra v2 (84 columnas) y su diccionario. | 08, 09, 10, Magar | `base_maestra_v2` (csv, rds), `diccionario_base_maestra_v2.csv` |
| 12 | `12_validacion_2022T1.R` | Validación del salto de 2022T1 contra la serie observada. | `sucursales_bienestar_obs.csv`, 05 | `validacion_2022T1` (dos csv) |
| — | **CERTIFICAR** | Compara la base v2 con los scripts 01 a 04 (ver sección 4). | 01, 02, 03, 04, 11 | nada |
| 13 | `13_tablas.R` | Tablas del reporte: muestra, modelos B y C, robustez y validación. | 11, 12 | `tab02`, `tab08`, `tab13`, `tab14`, `tab15`, `notas_tablas.csv` |
| 14 | `14_voto_federal.R` | Voto federal por Morena 2018 y 2021 y prueba política. | elecRetrns (dip2018, dip2021), 11 | `voto_federal_morena.csv`, `tab17` |
| 15 | `15_eleccion_2024.R` | Elección 2024: llegadas previas y cambio del voto. | elecRetrns (dip2024), 11, 14 | `voto_federal_2024.csv`, `tab18` |
| 16 | `16_simple_vs_multiple.R` | Regresión simple contra múltiple, y con población en deciles (el modelo de competido controla además el voto de la coalición 2021). | 11, 14, 15 | `tab19` |
| 17 | `17_llegada_bisagra.R` | Llegada a municipios bisagra frente a bastiones y oposición. | 11, 14 | `tab22` |
| 18 | `18_figuras_extra.R` | Robustez quitando un estado a la vez y llegada por tramos del margen 2021. | 11, 14 | `tab24`, `tab24b`, `fig22`, `fig23` |
| 19 | `19_riesgo_y_competidos.R` | Panel de riesgo (municipio x trimestre): competido x año previo a la elección; sensibilidad de "municipio competido" (umbrales, wild bootstrap, deciles). | 11, 14 | `tab20`, `tab21` |
| 20 | `20_competido_anio_previo.R` | El año previo a la elección: competidos, grupos electorales y necesidad; margen continuo; llegada por trimestre. | 11, 14, 19 (`tab20`) | `tab25` a `tab27b`; `fig24b` a `fig27b` |
| 21 | `21_figuras_finales.R` | Figuras del documento: sucursales y llegadas por trimestre, premio electoral, simple contra múltiple, escalera de necesidad, resumen de asociaciones. | 11, 12, 14, 15 (`tab18`), 16 (`tab19`) | `fig01`, `fig02`, `fig13`, `fig14`, `fig28a`, `fig28b`, `fig29`; `tab28`, `tab28b`, `tab29` |
| 22 | `22_modelo_principal.R` | Modelo principal de la sección 4 con todos sus coeficientes (necesidad, competencia y alcalde; población en logaritmo y en deciles), errores agrupados por estado. | 11, 14 | `tab11`, `tab11b` |

Los números de la columna **Lee** se refieren a la salida del script con ese número. La lista
completa de archivos, con dimensiones, llave y codificación, está en la pestaña
`02_Bases_y_Salidas` del Excel.

**Agregar un script.** Se copia a `Scripts/` con el siguiente número libre, se cambian sus rutas a
`here()` (con `here::i_am("Scripts/NN_nombre.R")`) y se agrega su línea al vector `pasos` de
`00_master.R`, después de los scripts cuyas salidas lee.

---

## 4. CERTIFICAR: la base contra nuestros scripts

Donde los scripts 01 a 04 y los de Razo calculan lo mismo, mandan los 01 a 04. Antes de construir
cualquier tabla, `00_master.R` compara la base que usan todas las tablas (`base_maestra_v2.csv`)
con lo que producen 01 a 04, en ocho pruebas:

| Prueba | Compara | Contra |
|---|---|---|
| Universo | Los 2,469 municipios de la base | CONAPO (01) |
| IM_2020 | Índice de marginación | 01 |
| POB_TOT | Población total | 01 |
| suc_2024T1 | Sucursales en 2024T1 | `suc_bienestar` de 2024Q1 (02) |
| bansefi | Municipio con Bansefi en 2021T2 | `bansefi_21Q2` (03) |
| llegada | Trimestre de llegada | `llegada_21Q3_24Q1` (03) |
| suc_2021T2 | Sucursales en 2021T2 | `suc_21Q2` (03) |
| morena_alcalde | Alcalde de Morena en 2021T2 | `morena_wins` (04) |

Cada prueba cuenta las diferencias, celda por celda (dos NA cuentan como iguales). Si alguna da
más de 0, la corrida se detiene antes del paso 13.

---

## 5. Paquetes de R

`00_master.R` revisa al inicio que estén instalados y, si falta alguno, lo instala.

| Paquete | Versión probada | Para qué |
|---|---|---|
| pacman | 0.5.1 | Instala y carga paquetes (`p_load`) |
| here | 1.0.2 | Rutas relativas a la raíz del proyecto |
| tidyverse | 2.0.0 | readr, dplyr, tidyr, stringr y ggplot2 en los scripts 01 a 04 |
| dplyr | 1.2.1 | Filtrar, unir y resumir tablas |
| tidyr | 1.3.2 | Reacomodar tablas (`pivot_*`, `complete`) |
| stringr | 1.6.0 | Limpieza de texto y claves |
| purrr | 1.2.2 | Aplicar una función a cada elemento (`map`) |
| sf | 1.1.2 | Polígonos municipales: vecinos y distancias |
| writexl | 2.0.1 | Exportar `morena_trimestral` a Excel |
| sandwich | 3.1.3 | Errores estándar agrupados por estado (`vcovCL`, HC1) |
| ggplot2 | 4.0.3 | Figuras |
| patchwork | 1.3.2 | Une los dos paneles de `fig29` en una imagen (solo `21_figuras_finales.R`) |
| lmtest | 0.9.40 | Pruebas e intervalos de los coeficientes con el estimador agrupado (`coeftest`, `coefci`; solo `22_modelo_principal.R`) |

`sf` necesita las bibliotecas GDAL, GEOS y PROJ. En macOS vienen dentro del binario de CRAN, así
que `install.packages("sf")` basta.

---

## 6. Sistema de referencias cruzadas

### 6.1 Cómo funciona

El sistema une cuatro cosas: **afirmación del reporte → línea de código → cifra o figura → fuente**.

- **En el código**, cada afirmación del reporte tiene una etiqueta en un comentario, encima o al
  lado de la línea que la produce: `# REF-M07 ...`, `# REF-R42 ...`. La letra dice de qué bloque
  viene: **M** marginación (01), **B** bancos por trimestre (02), **V** bancos por municipio (03),
  **E** electoral (04) y **R** scripts de Razo (05 a 22). Cada etiqueta vigente aparece una sola
  vez en todo el proyecto.
- **En el Excel**, la pestaña `04_Referencias_REF` tiene una fila por etiqueta: qué afirma, por
  qué, en qué script está, qué salida produce, la cifra y la fuente en APA.
- **En el documento**, la misma etiqueta va junto al párrafo o cifra que respalda. Para revisar una
  afirmación: se busca su etiqueta en el Excel y luego en `Scripts/` (en RStudio,
  *Find in Files*), y se llega a la línea exacta.

Para agregar una afirmación nueva: se usa el siguiente número libre de su letra, se pone el
comentario en el script y se agrega la fila en el Excel. Las etiquetas eliminadas no se reusan.

### 6.2 Las pestañas de `Cross_Reference_Master.xlsx`

Cada fila tiene un ID con prefijo, y las pestañas se citan entre sí con esos IDs:
**SCR-** script, **DAT-** archivo de datos, **OUT-** salida final, **VAR-** variable,
**REF-** afirmación, **MOD-** módulo de la fusión.

| Pestaña | Una fila por | Para qué sirve |
|---|---|---|
| `00_Resumen` | concepto | Datos del proyecto y conteos con fórmulas (COUNTA, COUNTIF, SUM). Las filas "Comprobación" y "Errores en la corrida" deben dar 0. |
| `01_Flujo_Scripts` | script (SCR-) | Orden de ejecución, propósito, entradas y salidas (DAT-, OUT-), paquetes, origen del código, etiquetas REF que contiene y resultado de la última corrida. |
| `02_Bases_y_Salidas` | archivo (DAT-, OUT-) | Categoría (insumo crudo, intermedio, salida final), ruta, formato, codificación, script que lo produce, scripts que lo leen, llave primaria y dimensiones. |
| `03_CrossRef_Vars` | variable (VAR-) | Variables de las bases municipales: archivo donde nace, tipo en R, rol (llave, insumo, construida, de modelo, resultado), script que la crea, scripts que la usan, origen y descripción. |
| `04_Referencias_REF` | etiqueta (REF-) | El sistema de la sección 6.1. La columna `estado` dice si está vigente (`etiquetada`, `verificada`) o `eliminada`; la columna `nota` explica cada cambio. |
| `05_Auditoria_Fusion` | módulo (MOD-) | Registro de cómo se armó esta carpeta: qué se conservó de los scripts de Lan, qué se tomó de Razo, qué se descartó y por qué. Las rutas de las columnas "Fuente_Original" son las de la carpeta de trabajo anterior: son historia, no hacen falta para correr nada. |
| `06_Paquetes_R` | paquete | Versión probada, cómo se carga y qué scripts lo usan. |

**Cómo leerlo en la práctica:**

- *¿De dónde sale esta tabla?* `02_Bases_y_Salidas` → busca el archivo (OUT-) → `Script_Productor`.
- *¿Qué pasa si cambio este script?* `01_Flujo_Scripts` → sus `Outputs_IDs` → en
  `02_Bases_y_Salidas`, `Scripts_Consumidores` de cada uno.
- *¿Qué es esta columna?* `03_CrossRef_Vars` → filtra por `Nombre_Variable`.
- *¿Esta cifra del reporte está respaldada?* `04_Referencias_REF` → filtra por la etiqueta o por
  `cifra`.

El Excel describe la carpeta tal como está. Si se agrega o cambia un script, hay que actualizar
también sus filas.

---

## 7. Reproducibilidad

- **Sesión limpia:** cada script corre con `Rscript --vanilla`, sin `.RData` ni `.Rhistory`.
- **Acentos:** `00_master.R` corre cada script con `LANG=en_US.UTF-8`, y todos los archivos de
  texto están en UTF-8. La corrida también se probó sin `LANG`.
- **Mismo resultado:** dos corridas desde cero dan archivos idénticos, byte por byte. La excepción
  son los `.xlsx`, que guardan la fecha en sus metadatos.
- **Azar fijo:** tres pasos usan números aleatorios y cada uno fija su semilla:
  `18_figuras_extra.R` (desplazamiento de los puntos de fig22, `set.seed(1)`),
  `19_riesgo_y_competidos.R` (wild bootstrap, `set.seed(20261129)`) y
  `20_competido_anio_previo.R` (k-means de necesidad, `set.seed(20261130)`). Correr dos veces da
  archivos idénticos.
- **Sin internet:** `06` y `07` traen la URL de las bases de Magar en GitHub, pero solo descargan
  si el archivo no está en `Raw_Data/`. Como sí está, la corrida no usa internet. La única
  excepción es la primera corrida en una computadora a la que le falte algún paquete: `00_master.R`
  lo instala desde CRAN (`cloud.r-project.org`).

---

## 8. Límites conocidos

- La muestra principal es de 1,557 municipios y la especificación principal es sin ponderar.
- `21_figuras_finales.R` muestra un aviso de ggplot2 4.0 (`geom_errorbarh()` está en desuso). No
  es un error: la figura se genera igual.
