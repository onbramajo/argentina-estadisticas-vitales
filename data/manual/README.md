# Tables typed in by hand

Used only for years whose DEIS CSV is not yet online. When DEIS posts the CSV,
add it to `R/00_config.R` and the CSV is used instead (these files are then ignored).

## 2025 — source: DEIS, *Estadísticas vitales. Información básica. Argentina – Año 2025*
(Serie 5 Nº 69, published 16 Dec 2026)

- `births_2025.csv`: Cuadro 2 (p. 40), national row. Sum = 401,245 = published total.
- `deaths_2025.csv`: Cuadros 21, 21A, 21B (pp. 61–63), national rows.
  - Males 180,190 (913 age unknown), females 174,304 (349 age unknown).
  - Unknown sex = Cuadro 21 minus 21A minus 21B (16 deaths, 8 of them also age unknown).
  - Grand total 354,510 = published total. Every age group checked: 21A + 21B + unknown sex = 21.
  - National total includes deaths of residents abroad ("Otros países", 225) and
    unknown residence (1,669), as DEIS does.

## 2022-2024 (same tables, earlier yearbooks)
Sources: DEIS yearbooks Serie 5 Nº 66 (2022), Nº 67 (2023), Nº 68 (2024); Cuadros 2, 13, 21, 21A, 21B.
Every table checked: age groups add to the published totals, and males + females + unknown sex
= both sexes, age group by age group.

| Year | Births | Deaths | Men | Women | Age unknown (both sexes) |
|---|---|---|---|---|---|
| 2022 | 495,295 | 397,115 | 199,456 | 197,633 | 999 |
| 2023 | 460,902 | 353,428 | 178,883 | 174,490 | 1,424 |
| 2024 | 413,135 | 376,405 | 188,750 | 187,599 | 1,417 |
| 2025 | 401,245 | 354,510 | 180,190 | 174,304 | 1,270 |

## Population 2022-2025
`population_<year>.csv`: INDEC (Oct 2025), *Estimaciones y proyecciones de población, por sexo y edad.
Total del país. Años 2022-2040*, Cuadros 2.2 (men) and 2.3 (women), single ages 0-99 and 100+.
Each sex and year adds exactly to INDEC's published total. One value was misread and corrected
using that check plus the cohort diagonal (men, 2023, age 52: 242,365).
The same 2022-census series is used for all four years, so the denominators are consistent.
Note: DEIS's own 2022 and 2023 yearbooks used the older 2010-census projections, so their
published rates for those two years differ from ours.

## causes_2025.csv (cause of death, 2025)
Source: DEIS yearbook 2025 (Serie 5 Nº 69), Cuadro 23 "Defunciones por grupo de edad y
sexo, según grupo de causas seleccionadas", pp. 70-72 (Varones) and 73-75 (Mujeres).
One row per DEIS row and sex; columns are the yearbook age groups (a0 = under 1,
a85 = 85+, unk = age not stated). Rows typed: todas, A, the 18 numbered chapters
(g01..g18), B (ill-defined), and sub-rows sepsis, covid, ihd, hf (insuficiencia
cardíaca), cerebro, pneu, traffic, othtransport, suicide, homicide, undetermined.

Checks run (all passed):
- every row: sum of age cells = the row's total column
- g01 + ... + g18 = A in every age column; A + B = todas in every age column
- todas = Cuadros 21A/21B (deaths_2025.csv) in every age group, both sexes
- male + female = both-sexes table (p. 67) for every row; the gap is the 16 deaths of
  unknown sex (10 of them ill-defined)

## Cause mapping check (CSV years)
The ICD-10 -> DEIS group mapping in R/07_causes.R (from Anexo 2 of the yearbook),
applied to the 2023 CSV, reproduces every total of the 2023 yearbook Cuadro 23
(Serie 5 Nº 67, pp. 69-73): all 18 chapters, B, sepsis, COVID-19, ischaemic heart
disease, heart failure, cerebrovascular, pneumonia/influenza and suicide. The only
difference is homicide (1,424 vs 1,425): one Y87.1 death needs the 4th ICD digit,
which the CSV does not have.

## DEIS CSVs vs the hand-typed yearbook tables (2022-2024)
The CSVs uploaded in December 2026 (data/raw/deis/) match deaths_2022-2024.csv and
births_*_2022-2024.csv in every sex x age cell at the CSV's age detail (2022-2023 CSVs
only have 1-9 and 80+; the yearbook tables have 1-4, 5-9, 80-84, 85+, so the pipeline
keeps using the yearbook tables for deaths when both exist).
