# argentina-estadisticas-vitales
analisis anual de las estadisticas vitales de argentina desde 2022

# Esperanza de vida y fecundidad en Argentina, 2022-2025

Código en R para estimar, con las estadísticas vitales de la DEIS (Ministerio de Salud):

- tablas de vida abreviadas y esperanza de vida al nacer (e0) y a los 65 años, por sexo y año;
- la tasa global de fecundidad (TGF) y las tasas específicas por edad;
- la descomposición de los cambios de e0 entre años por grupo de edad y por causa de muerte (Arriaga, 1984);
- la descomposición del cambio de la TGF por edad de la madre.

**Son estimaciones propias, no cifras oficiales.** Usan datos de la DEIS y del INDEC, pero el cálculo no es de esos organismos.

## Cómo correrlo

Requiere R (≥ 4.1). El cálculo usa solo R base; las figuras usan `ggplot2` y `ragg`.

```r
install.packages(c("ggplot2", "ragg"))
```

Desde la carpeta del proyecto:

```sh
Rscript main.R                    # intenta descargar de la DEIS lo que falte
SKIP_DOWNLOAD=1 Rscript main.R    # usa solo los archivos ya incluidos
```

`main.R` corre, en orden:

| Script | Qué hace |
|---|---|
| `run_all.R` | Tablas de vida, e0, e65, TGF y edad media a la maternidad para cada año con datos |
| `analysis_changes.R` | Cambios año a año: Arriaga por grupo de edad y cambio de la TGF por edad |
| `analysis_causes.R` | Arriaga por causa de muerte y por edad × causa; defunciones y tasas estandarizadas por causa |
| `figuras.R` | Figuras del informe (etiquetas en español) |

Las figuras usan la tipografía Inter; si no está instalada, cambiá `fuente` al principio de `figuras.R`.

## Estructura

```
R/                      funciones
  00_config.R           años, carpetas, nombres de archivos y opciones
  01_download.R         descarga de archivos de la DEIS e INDEC
  02_read_deis.R        lectura de los CSV de la DEIS y de las tablas transcriptas
  03_population.R       población (denominadores)
  04_lifetable.R        tabla de vida abreviada
  05_tfr.R              tasas de fecundidad por edad y TGF
  06_decompose.R        Arriaga por edad; cambio de nacimientos (tasa vs. estructura)
  07_causes.R           grupos de causas (CIE-10) y Arriaga por causa
data/raw/deis/          CSV de defunciones y nacimientos de la DEIS (2018-2024)
data/manual/            tablas transcriptas de los anuarios de la DEIS y de las proyecciones del INDEC
data/benchmarks/        e0 publicada por el INDEC, para comparar
output/                 resultados (CSV) y figuras
```

## Datos

- **Defunciones y nacimientos 2018-2024:** bases de la DEIS (`defweb*.csv`, `nacweb*.csv`, `datos_sobre_*_2024_1.csv`), con sus diccionarios (`descdef1.xlsx`, `descnac.xlsx`).
- **2025:** todavía no hay base en CSV, así que las tablas vienen del anuario *Estadísticas vitales. Información básica. Argentina, año 2025* (Serie 5 N.º 69): Cuadros 2, 13, 21, 21A, 21B y 23, transcriptos en `data/manual/`.
- **Población:** proyecciones del INDEC con base en el censo 2022 (2022-2040), al 1 de julio, por sexo y edad simple, transcriptas en `data/manual/population_*.csv`. Se usan los mismos denominadores para los cuatro años. Por eso las tasas de 2022 y 2023 no coinciden con las publicadas en esos anuarios de la DEIS, que usaban proyecciones con base en el censo 2010.

Cada tabla transcripta se verificó contra los totales publicados; los controles están descriptos en `data/manual/README.md`. Para 2022-2024, las tablas transcriptas coinciden celda por celda con los CSV de la DEIS.

## Métodos

- **Tabla de vida:** abreviada, con a0 y a1-4 de Coale-Demeny y ax = n/2 en el resto. El grupo abierto 85+ se reparte en grupos quinquenales hasta 100+ con una pendiente de Gompertz ajustada entre 60 y 84 años, conservando el total de 85+.
- **Mortalidad infantil:** q0 = defunciones de menores de 1 año / nacimientos, como la tasa de mortalidad infantil de la DEIS.
- **Edad y sexo desconocidos:** se reparten proporcionalmente.
- **TGF:** 5 × suma de las tasas quinquenales 15-49. Los nacimientos de madres menores de 15 se suman a 15-19, y los de 45 y más a 45-49.
- **Descomposición de e0:** Arriaga (1984) por grupo de edad. Por causa, la contribución de cada edad se reparte entre causas en proporción al cambio de las tasas específicas por causa. Las contribuciones suman exactamente el cambio de e0 (el script lo verifica).
- **Causas:** grupos de la "lista de mortalidad según causas seleccionadas" de la DEIS (Anexo 2 del anuario, Cuadro 23), definidos con códigos CIE-10 de 3 caracteres en `R/07_causes.R`. Aplicada a los datos de 2023, la clasificación reproduce todos los totales del Cuadro 23 del anuario 2023. La única diferencia es una muerte por agresión (código Y87.1, que necesita el cuarto dígito).
- **Proporción de causas por edad:** se calcula sobre 0, 1-9, 10-14, …, 75-79 y 80+, porque los CSV hasta 2023 no desagregan más. Usar 80-84 y 85+ por separado, donde se puede (2024-2025), cambia cada causa en menos de 0,003 años.

## Actualizar con un año nuevo

1. Agregar el año a `years` en `R/00_config.R`.
2. Si la DEIS publicó la base CSV, agregar los nombres de archivo en `deaths_files` y `births_files` y ponerlos en `data/raw/deis/`. Si no, transcribir los cuadros del anuario en `data/manual/`, con el mismo formato que los archivos de 2025 (`deaths_`, `births_`, `births_sex_`, `causes_`).
3. Agregar la población del año en `data/manual/population_AÑO.csv`.
4. Correr `Rscript main.R`.

## Atención a esto: 

- Los datos de 2025 son provisorios: no todas las jurisdicciones enviaron su información a tiempo.
- Muchas defunciones respiratorias y circulatorias tienen códigos poco específicos (neumonía sin especificar J18, insuficiencia respiratoria J96, insuficiencia cardíaca I50), y las mal definidas (R00-R99) aumentaron en 2024. Parte de los cambios por causa puede reflejar la calidad de la certificación.
- Desde 2024 la DEIS codifica con la CIE-10 versión 2019.

## Referencias

- Arriaga, E. E. (1984). Measuring and explaining the change in life expectancies. *Demography*, 21(1), 83-96.
- Preston, S. H., Heuveline, P. y Guillot, M. (2001). *Demography: Measuring and Modeling Population Processes*. Blackwell.
- DEIS. *Estadísticas vitales. Información básica. Argentina*, años 2022 a 2025 (Serie 5).
- INDEC (2025). *Proyecciones de población de la República Argentina 2022-2040*. Análisis Demográfico N.º 40.

## Licencia

Código bajo licencia MIT (ver `LICENSE`). Los datos de `data/raw/deis/` son de la DEIS (Ministerio de Salud de la Nación) y los de población del INDEC; rigen las condiciones de uso de esos organismos.
