# Datos del Banco del Bienestar y del sistema financiero municipal

Copia para compartir del proyecto de Andrés Álvarez Flores, Fernando Barba y Luis Islas (ITAM), preparada el 22 de noviembre de 2026. Código: https://github.com/Andresaf03/banco-bienestar-evaluacion

## Para empezar

- Para estudiar aperturas del Banco del Bienestar: `csv/sucursales_bienestar.csv` y `csv/sucursales_bienestar_obs.csv`.
- Para trabajar con una base municipal ya armada: `csv/panel_municipio_trim.csv` (2019T1–2025T4). Incluye resultados financieros y covariables; también conserva los agregados auxiliares de IMSS y remesas usados en el proyecto.
- Para cuentas, crédito y uso: `csv/panel_municipio_uso.csv` y los archivos del Portafolio.
- Para ubicación de sucursales: `csv/babien.csv` y el directorio original en `data/manual/babien/` (foto de 2026T1; no contiene fechas de apertura).
- Para toda la BDIF: `csv/cnbv_bdif_YYYY.csv`, dividido por año. El Parquet completo tiene 5,984,196 filas, demasiado para una hoja de Excel.
- Los archivos oficiales originales están intactos en `data/raw/`; los Parquet preservan los tipos de datos. Los CSV son UTF-8 con BOM.

## Cómo leerlos

En Excel, usar Datos → Desde texto/CSV y asignar tipo **Texto** a las claves municipales y de institución antes de importar, para conservar los ceros iniciales. El archivo del modelo Portafolio tiene más de un millón de filas: usar Python/R/Power Query, no una sola hoja.

Python, desde la carpeta descomprimida (requiere pandas y pyarrow):

```python
import pandas as pd
panel = pd.read_parquet('data/processed/panel_municipio_trim.parquet')
sucursales = pd.read_csv('csv/sucursales_bienestar.csv', dtype={'cve_mun': str})
```

R:

```r
panel <- arrow::read_parquet('data/processed/panel_municipio_trim.parquet')
sucursales <- read.csv('csv/sucursales_bienestar.csv', colClasses=c(cve_mun='character'))
```

## Advertencias de interpretación

- La BDIF no identifica al Banco del Bienestar por sí solo: banca de desarrollo incluye Banjército. `sucursales_bienestar` lo resta con la red observada hasta 2021 y la extrapola después; revisar `fuente_banjercito` y la bandera de sospechosos. La versión `obs` añade la comprobación con el modelo del Portafolio desde 2022.
- `cve_mun` es texto de cinco dígitos. Los archivos limpios conservan claves vigentes; los paneles usan límites municipales constantes. Para combinar ambas escalas consultar `crosswalk_municipios`.
- `periodo` usa YYYYQn. En los paneles y series municipales incluidos, `t=1` es 2019Q1 (los datos anteriores tienen t negativo o cero). `G=0` significa sin apertura dentro de la ventana de construcción; no implica que el municipio nunca abrirá.
- Los paneles contienen 2,456 municipios. La muestra principal se obtiene después de excluir heredados, fechas sospechosas y cohortes pequeñas, y restringir a 2019Q1–2024Q4: no estimar con todas las filas sin estos filtros.
- `_pc` en las variables financieras es por 10 mil adultos y usa población fija de 2022Q4. Las covariables y las series auxiliares conservan las unidades de sus diccionarios.
- Captación y crédito por sector solo tienen cobertura comparable desde 2022Q4. Un faltante anterior no es cero. Se cuentan contratos, no saldos ni personas únicas.
- `panel_municipio_uso` permite distinguir municipios con Banjército mediante `con_banjercito`; no llamar Banco del Bienestar a toda la banca de desarrollo.
- Este paquete contiene datos públicos agregados y ubicación pública de sucursales; no incluye expedientes de clientes ni padrones nominales de beneficiarios.

## Procedencia e integridad

`MANIFEST_FUENTES.csv` conserva URL, fecha de descarga, tamaño y SHA-256 de los archivos oficiales incluidos; sus hashes se comprobaron al empaquetar. `CATALOGO.csv` resume las bases procesadas. `SHA256SUMS.txt` permite verificar cada archivo del paquete. Los datos procesados son derivados del proyecto, no productos oficiales nuevos. No se descargaron ni actualizaron datos en esta preparación.

Citar a CNBV y Banco del Bienestar como fuentes originales, la fecha/corte utilizado y al proyecto por las transformaciones. Cada fuente conserva sus términos de uso; este paquete no cambia sus licencias. No incluye DENUE ni los demás microdatos del proyecto y no es una réplica completa de toda la investigación.
