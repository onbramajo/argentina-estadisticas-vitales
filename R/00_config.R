# =============================================================
# 00_config.R
# Settings for the whole project. Edit this file each year.
# =============================================================

# Years to process. Add the new year here when DEIS releases it.
years <- 2005:2025

# Folders (relative to the project folder)
dir_raw    <- "data/raw"       # downloaded files, never edited by hand
dir_manual <- "data/manual"    # tables typed in by hand from PDFs
dir_out    <- "output"         # results

# Radix of the life table
radix <- 100000

# Split the open age group of deaths (e.g. 80+) up to 100+ using a
# Gompertz slope (see R/04_lifetable.R). FALSE = classic 1/m for the open group.
split_open_age <- TRUE

# Infant mortality: compute q0 as infant deaths / births (as DEIS does for
# the infant mortality rate) instead of infant deaths / population aged 0.
# Projected population at age 0 can be far from real births when fertility
# changes fast (2025: INDEC projected 444,076 aged 0, births were 401,245).
q0_from_births <- TRUE

# Should deaths of people living abroad / unknown residence be kept?
# DEIS keeps them in the national total, so TRUE reproduces DEIS counts.
keep_nonresidents <- TRUE

# -------------------------------------------------------------
# Where the files live online
# -------------------------------------------------------------
# DEIS deaths and births: one CSV per year.
# The file names are not regular, so they are listed one by one.
# When DEIS posts a new year, add one line to each list.
# Source pages:
#   https://www.argentina.gob.ar/salud/deis/datos/defunciones
#   https://www.argentina.gob.ar/salud/deis/datos/nacidosvivos
base_deis <- "https://www.argentina.gob.ar/sites/default/files/2021/03/"

deaths_files <- c(
  "2005" = "defweb05.csv",   "2006" = "defweb06.csv",
  "2007" = "defweb07.csv",   "2008" = "defweb08.csv",
  "2009" = "defweb09.csv",   "2010" = "defweb10.csv",
  "2011" = "defweb11.csv",   "2012" = "defweb12.csv",
  "2013" = "defweb13.csv",   "2014" = "defweb14.csv",
  "2015" = "defweb15.csv",   "2016" = "defweb16.csv",
  "2017" = "defweb17.csv",   "2018" = "defweb18.csv",
  "2019" = "defweb19.csv",   "2020" = "defweb20_0.csv",
  "2021" = "defweb21_0.csv", "2022" = "defweb22_0_1.csv",
  "2023" = "defweb23.csv",   "2024" = "datos_sobre_defunciones_2024_1.csv"
  # "2025" = "???.csv"   <- add when DEIS posts it
)

births_files <- c(
  "2005" = "nacweb05.csv",   "2006" = "nacweb06.csv",
  "2007" = "nacweb07.csv",   "2008" = "nacweb08.csv",
  "2009" = "nacweb09.csv",   "2010" = "nacweb10.csv",
  "2011" = "nacweb11.csv",   "2012" = "nacweb12.csv",
  "2013" = "nacweb13.csv",   "2014" = "nacweb14.csv",
  "2015" = "nacweb15.csv",   "2016" = "nacweb16.csv",
  "2017" = "nacweb17.csv",   "2018" = "nacweb18.csv",
  "2019" = "nacweb19.csv",   "2020" = "nacweb20_0.csv",
  "2021" = "nacweb21_0.csv", "2022" = "nacweb22_0_1.csv",
  "2023" = "nacweb23.csv",   "2024" = "datos_sobre_nacidos_vivos_2024_1.csv"
  # "2025" = "???.csv"   <- add when DEIS posts it
)

# Description files (variable codes)
other_deis_files <- c("descdef1.xlsx", "descnac.xlsx")

# 2025 yearbook (until the 2025 CSVs are posted, 2025 is read from
# tables typed in from this PDF, see data/manual/)
anuario_2025_url <- "https://www.argentina.gob.ar/sites/default/files/anuario_estadisticas_vitales_2025_16122026.pdf"

# INDEC population estimates (1 July), by sex and age.
#   2022 onward: based on the 2022 census (published Oct 2025)
#   2010-2021:   based on the 2010 census (published 2013)
base_indec <- "https://www.indec.gob.ar/ftp/cuadros/poblacion/"
pop_files <- c(
  pop_2022_2040   = "proyecciones_nacionales_2022_2040_base.csv",
  pop_2022_2040x  = "proyecciones_nacionales_2022_2040_c1_c2.xlsx",
  indic_2022_2040 = "proyecciones_nacionales_2022_2040_c3_6.xlsx",
  pop_2010_2040   = "c2_proyecciones_nac_2010_2040.xls"
)
