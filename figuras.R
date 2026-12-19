# =============================================================
# figuras.R
# Figuras del informe (etiquetas en espanol).
# Correr despues de run_all.R, analysis_changes.R y analysis_causes.R.
#
#   fig_a_esperanza_vida.png        e0 por sexo y año
#   fig_b_descomp_edad.png          cambio en e0 por grupo de edad
#   fig_c_descomp_causa.png         cambio en e0 por causa
#   fig_d_descomp_edad_causa.png    cambio en e0 por edad y causa
#   fig_e1_tgf.png                  tasa global de fecundidad por año
#   fig_e2_tgf_descomp_edad.png     cambio en la TGF por edad de la madre
# =============================================================

source("R/00_config.R")
library(ggplot2)

fuente <- "Inter"      # instalada en el sistema; cambiar por "Arial" u otra si no existe
dir_fig <- dir_out

# ---- tema y colores comunes ----
tema <- theme_minimal(base_size = 17, base_family = fuente) +
  theme(plot.title = element_text(face = "bold", size = 21),
        plot.subtitle = element_text(colour = "grey35", size = 15, margin = margin(b = 10)),
        plot.caption = element_text(colour = "grey45", size = 11.5, hjust = 0),
        strip.text = element_text(face = "bold", size = 17),
        panel.grid.minor = element_blank(),
        legend.position = "top", legend.title = element_blank(),
        legend.text = element_text(size = 15),
        plot.title.position = "plot", plot.caption.position = "plot")

col_sexo    <- c("Mujeres" = "#C8443F", "Ambos sexos" = "#2B2B2B", "Hombres" = "#3B6FB6")
col_periodo <- c("2022-2023" = "#BDBDBD", "2023-2024" = "#3B6FB6", "2024-2025" = "#C8443F")
fuente_txt  <- "Fuente: elaboración propia con datos de DEIS (Ministerio de Salud) e INDEC (proyecciones base censo 2022)."

guardar <- function(p, nombre, ancho = 12, alto = 7.5) {
  ggsave(file.path(dir_fig, nombre), p, width = ancho, height = alto, dpi = 300,
         device = ragg::agg_png, bg = "white")
}
sexo_es <- c(male = "Hombres", female = "Mujeres", both = "Ambos sexos")
periodo_lab <- function(p) sub("-", "-", p)

# ---- a) esperanza de vida por sexo ----
s <- read.csv(file.path(dir_out, "summary_by_year.csv"))
a <- rbind(data.frame(year = s$year, sexo = "Mujeres",     e0 = s$e0_female),
           data.frame(year = s$year, sexo = "Ambos sexos", e0 = s$e0_both),
           data.frame(year = s$year, sexo = "Hombres",     e0 = s$e0_male))
a$sexo <- factor(a$sexo, levels = names(col_sexo))
ult <- a[a$year == max(a$year), ]
pa <- ggplot(a, aes(year, e0, colour = sexo)) +
  geom_line(linewidth = 1.6) +
  geom_point(size = 4) +
  geom_text(aes(label = formatC(e0, format = "f", digits = 2)), vjust = -1.1,
            size = 6, fontface = "bold", family = fuente, show.legend = FALSE) +
  geom_text(data = ult, aes(label = sexo), hjust = -0.35, size = 6, fontface = "bold",
            family = fuente, show.legend = FALSE) +
  scale_colour_manual(values = col_sexo) +
  scale_x_continuous(breaks = s$year, expand = expansion(add = c(0.25, 0.75))) +
  scale_y_continuous(limits = c(floor(min(a$e0)) - 0.5, ceiling(max(a$e0)) + 0.8),
                     breaks = seq(70, 90, 1)) +
  labs(title = "Esperanza de vida al nacer según sexo. Argentina, 2022-2025",
       x = NULL, y = "Años", caption = fuente_txt) +
  tema + theme(legend.position = "none", panel.grid.major.x = element_blank())
guardar(pa, "fig_a_esperanza_vida.png", 12, 7.5)

# ---- b) descomposición por edad ----
b <- read.csv(file.path(dir_out, "arriaga_by_age.csv"))
b <- b[b$sex %in% c("male", "female"), ]
b$sexo <- factor(sexo_es[b$sex], levels = c("Hombres", "Mujeres"))
b$group <- factor(b$group, levels = c("0", "1-14", "15-39", "40-59", "60-74", "75-84", "85+"))
tot_b <- aggregate(contribution ~ sexo + period, data = b, sum)
tot_b$lab <- paste0(tot_b$period, ": ", sprintf("%+.2f", tot_b$contribution), " años")
# totales en el título de cada panel: "Hombres: +1.30 | -0.29 | +0.67"
etq_b <- sapply(levels(b$sexo), function(x)
  paste0(x, ":  ", paste(sprintf("%+.2f", tot_b$contribution[tot_b$sexo == x]), collapse = "  |  ")))
b$panel <- factor(etq_b[as.character(b$sexo)], levels = etq_b)
pb <- ggplot(b, aes(group, contribution, fill = period)) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_col(position = position_dodge(width = 0.82), width = 0.78) +
  facet_wrap(~ panel) +
  scale_fill_manual(values = col_periodo) +
  labs(title = "Contribución de cada grupo de edad al cambio en la esperanza de vida al nacer (e0)",
       subtitle = "En cada panel, cambio total en años: 2022-23 | 2023-24 | 2024-25",
       x = "Grupo de edad", y = "Contribución (años)", caption = fuente_txt) +
  tema + theme(panel.grid.major.x = element_blank())
guardar(pb, "fig_b_descomp_edad.png", 14, 7.5)

# ---- c) descomposición por causa ----
causa_es <- c(
  "COVID-19" = "COVID-19", "Sepsis" = "Septicemia", "Other infectious" = "Otras infecciosas",
  "Neoplasms" = "Tumores", "Diabetes, nutritional, metabolic" = "Diabetes, nutricionales y metabólicas",
  "Nervous, mental, Alzheimer" = "Nerviosas, mentales y Alzheimer",
  "Ischaemic heart disease" = "Cardiopatía isquémica", "Heart failure" = "Insuficiencia cardíaca",
  "Cerebrovascular" = "Cerebrovasculares", "Other circulatory" = "Otras circulatorias",
  "Pneumonia and influenza" = "Neumonía e influenza", "Other respiratory" = "Otras respiratorias",
  "Digestive and liver" = "Digestivas y del hígado", "Urinary" = "Sistema urinario",
  "Maternal, perinatal, congenital" = "Maternas, perinatales y congénitas",
  "External causes" = "Causas externas", "Other defined causes" = "Otras causas definidas",
  "Ill-defined (R00-R99)" = "Mal definidas (R00-R99)")
cc <- read.csv(file.path(dir_out, "arriaga_by_cause.csv"))
cc <- cc[cc$sex %in% c("male", "female"), ]
cc$sexo <- factor(sexo_es[cc$sex], levels = c("Hombres", "Mujeres"))
cc$causa <- factor(causa_es[cc$cause], levels = rev(causa_es))
cc$period <- factor(cc$period, levels = rev(names(col_periodo)))   # 2022-23 abajo, como en la versión anterior
pc <- ggplot(cc, aes(contribution, causa, fill = period)) +
  geom_vline(xintercept = 0, colour = "grey30") +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  facet_wrap(~ sexo) +
  scale_fill_manual(values = col_periodo, breaks = names(col_periodo)) +
  labs(title = "Contribución de cada causa de muerte al cambio en la esperanza de vida al nacer (e0)",
       subtitle = "Contribución en años",
       x = "Contribución (años)", y = NULL,
       caption = paste0(fuente_txt, "\nGrupos de causas según la lista de causas seleccionadas de la DEIS (CIE-10).")) +
  tema + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 14.5))
guardar(pc, "fig_c_descomp_causa.png", 15, 10)

# ---- d) descomposición por edad y causa ----
causa_amplia <- c(
  "COVID-19" = "COVID-19", "Sepsis" = "Infecciosas (incl. septicemia)",
  "Other infectious" = "Infecciosas (incl. septicemia)", "Neoplasms" = "Tumores",
  "Ischaemic heart disease" = "Circulatorias", "Heart failure" = "Circulatorias",
  "Cerebrovascular" = "Circulatorias", "Other circulatory" = "Circulatorias",
  "Pneumonia and influenza" = "Respiratorias", "Other respiratory" = "Respiratorias",
  "External causes" = "Causas externas", "Ill-defined (R00-R99)" = "Mal definidas",
  "Diabetes, nutritional, metabolic" = "Otras causas", "Nervous, mental, Alzheimer" = "Otras causas",
  "Digestive and liver" = "Otras causas", "Urinary" = "Otras causas",
  "Maternal, perinatal, congenital" = "Otras causas", "Other defined causes" = "Otras causas")
col_causa <- c("COVID-19" = "#8C8C8C", "Respiratorias" = "#3B6FB6", "Circulatorias" = "#C8443F",
               "Tumores" = "#7B5EA7", "Infecciosas (incl. septicemia)" = "#E69F00",
               "Causas externas" = "#009E73", "Otras causas" = "#D8C47A", "Mal definidas" = "#7FC4E8")
d <- read.csv(file.path(dir_out, "arriaga_by_cause_age.csv"))
d <- d[d$sex %in% c("male", "female"), ]
d$causa <- causa_amplia[d$cause]
d <- aggregate(contribution ~ sex + period + age_group + causa, data = d, sum)
d$sexo <- factor(sexo_es[d$sex], levels = c("Hombres", "Mujeres"))
d$causa <- factor(d$causa, levels = names(col_causa))
d$age_group <- factor(d$age_group, levels = c("0", "1-14", "15-39", "40-59", "60-74", "75-84", "85+"))
tot_d <- aggregate(contribution ~ sexo + period + age_group, data = d, sum)
pd <- ggplot(d, aes(age_group, contribution)) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_col(aes(fill = causa), width = 0.75) +
  geom_point(data = tot_d, shape = 23, size = 3.2, fill = "white", colour = "black", stroke = 1) +
  facet_grid(sexo ~ period) +
  scale_fill_manual(values = col_causa) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = "Contribución por edad y causa al cambio en la esperanza de vida al nacer (e0)",
       subtitle = "Barras: contribución de cada grupo de causas. Rombo: cambio total en ese grupo de edad (años)",
       x = "Grupo de edad", y = "Contribución (años)", caption = fuente_txt) +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 13),
               panel.spacing = unit(1.2, "lines"))
guardar(pd, "fig_d_descomp_edad_causa.png", 16, 10)

# ---- e1) tasa global de fecundidad ----
e1 <- data.frame(year = s$year, tgf = s$tfr, nac = s$births)
pe1 <- ggplot(e1, aes(year, tgf)) +
  geom_line(linewidth = 1.6, colour = "#7B5EA7") +
  geom_point(size = 4, colour = "#7B5EA7") +
  geom_text(aes(label = formatC(tgf, format = "f", digits = 2)), vjust = -1.2, size = 6.5,
            fontface = "bold", family = fuente, colour = "#7B5EA7") +
  geom_text(aes(y = 1.04, label = paste0(formatC(nac, format = "d", big.mark = ".", decimal.mark = ","), "\nnacimientos")),
            size = 4.8, family = fuente, colour = "grey35", lineheight = 0.9) +
  scale_x_continuous(breaks = e1$year, expand = expansion(add = 0.35)) +
  scale_y_continuous(limits = c(1, 1.6), breaks = seq(1, 1.6, 0.1)) +
  labs(title = "Tasa global de fecundidad. Argentina, 2022-2025",
       subtitle = "Hijos por mujer",
       x = NULL, y = NULL, caption = fuente_txt) +
  tema + theme(panel.grid.major.x = element_blank())
guardar(pe1, "fig_e1_tgf.png", 12, 7)

# ---- e2) cambio en la TGF por edad de la madre ----
e2 <- read.csv(file.path(dir_out, "asfr_change.csv"))
e2$edad <- factor(paste0(e2$age, "-", e2$age + 4), levels = paste0(sort(unique(e2$age)), "-", sort(unique(e2$age)) + 4))
tot_e <- aggregate(tfr_contribution ~ period, data = e2, sum)
sub_e <- paste0("Cambio total de la TGF: ",
                paste0(tot_e$period, " ", sprintf("%+.3f", tot_e$tfr_contribution), collapse = ";  "))
pe2 <- ggplot(e2, aes(edad, tfr_contribution, fill = period)) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_col(position = position_dodge(width = 0.82), width = 0.78) +
  scale_fill_manual(values = col_periodo) +
  labs(title = "Contribución de cada grupo de edad al cambio en la tasa global de fecundidad",
       subtitle = sub_e, x = "Edad de la madre", y = "Contribución (hijos por mujer)",
       caption = paste0(fuente_txt, "\nNacimientos de madres menores de 15 incluidos en 15-19 y de 45 y más en 45-49.")) +
  tema + theme(panel.grid.major.x = element_blank())
guardar(pe2, "fig_e2_tgf_descomp_edad.png", 13, 7.5)

cat("Figuras guardadas en", dir_fig, "\n")
