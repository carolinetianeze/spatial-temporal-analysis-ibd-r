# ==== 0. SETUP: PACKAGES AND WORKING DIRECTORY ====

# Uncomment to install missing packages
# Note: ebbr is not on CRAN — install from GitHub with:
#   devtools::install_github("dgrtwo/ebbr")
# install.packages(c("conflicted", "tidyverse", "openxlsx", 
#                    "geobr", "tmap", "sf", "spdep", "rgeoda",
#                    "epiDisplay", "ggpubr", "lmtest", "prais"))

library(conflicted)   # must be loaded FIRST to intercept conflicts
library(tidyverse)
library(openxlsx)
library(ebbr)
library(geobr)
library(tmap)
library(sf)
library(spdep)
library(rgeoda)
library(epiDisplay)   # loads MASS, which would mask dplyr::select and dplyr::filter
library(ggpubr)
library(lmtest)       # lrtest() conflicts with epiDisplay::lrtest()
library(prais)

# ── Resolve package conflicts ─────────────────────────────────────────────────
# epiDisplay loads MASS  → MASS::select  masks dplyr::select
#                        → MASS::filter  masks dplyr::filter
# epiDisplay             → epiDisplay::alpha  masks ggplot2::alpha
# epiDisplay             → epiDisplay::lrtest masks lmtest::lrtest
conflict_prefer("select", "dplyr",    quiet = TRUE)
conflict_prefer("filter", "dplyr",    quiet = TRUE)
conflict_prefer("alpha",  "ggplot2",  quiet = TRUE)
conflict_prefer("lrtest", "lmtest",   quiet = TRUE)

# Output folder – all figures and tables are saved here
RESULTS_DIR <- "Results"
if (!dir.exists(RESULTS_DIR)) dir.create(RESULTS_DIR, recursive = TRUE)

# ==== 1. HELPER FUNCTIONS ====

# Adds a region column based on the Brazilian state abbreviation (UF)
add_region <- function(df) {
  df %>%
    mutate(region = case_when(
      UF %in% c("AC", "AP", "AM", "PA", "RO", "RR", "TO")             ~ "North",
      UF %in% c("AL", "BA", "CE", "MA", "PB", "PE", "PI", "RN", "SE") ~ "Northeast",
      UF %in% c("DF", "GO", "MT", "MS")                                ~ "Central-West",
      UF %in% c("ES", "MG", "RJ", "SP")                                ~ "Southeast",
      UF %in% c("PR", "RS", "SC")                                       ~ "South",
      TRUE ~ NA_character_
    ))
}

# Calculates the Annual Percent Change (APC) and 95% CI from a Prais-Winsten
# model. Returns a tibble with group, apc, lci, and uci.
calculate_apc <- function(model, group = "") {
  coef_val <- coef(model)["ano"]
  se_val   <- summary(model)$coefficients["ano", "Std. Error"]
  t_crit   <- qt(0.975, df = model$df.residual)
  
  apc <- round((exp(coef_val) - 1) * 100, 2)
  lci <- round((exp(coef_val - t_crit * se_val) - 1) * 100, 2)
  uci <- round((exp(coef_val + t_crit * se_val) - 1) * 100, 2)
  
  cat(sprintf("%-20s APC: %6.2f%%  95%%CI: [%6.2f%%, %6.2f%%]\n",
              group, apc, lci, uci))
  
  invisible(tibble(group = group, apc = apc, lci = lci, uci = uci))
}

# ATC classification lookup tables
atc_biologics <- tribble(
  ~medicamento,     ~atc_1, ~atc_2, ~atc_3,  ~atc_4,  ~atc_5,
  "ADALIMUMABE",    "L",    "L04",  "L04A",  "L04AB", "L04AB04",
  "CERTOLIZUMABE",  "L",    "L04",  "L04A",  "L04AB", "L04AB05",
  "INFLIXIMABE",    "L",    "L04",  "L04A",  "L04AB", "L04AB02",
  "VEDOLIZUMABE",   "L",    "L04",  "L04A",  "L04AA", "L04AA33"
)

atc_conventional <- tribble(
  ~medicamento,      ~atc_1, ~atc_2, ~atc_3,  ~atc_4,  ~atc_5,
  "AZATIOPRINA",     "L",    "L04",  "L04A",  "L04AX", "L04AX01",
  "CICLOSPORINA",    "L",    "L04",  "L04A",  "L04AD", "L04AD01",
  "MESALAZINA",      "A",    "A07",  "A07E",  "A07EC", "A07EC02",
  "METOTREXATO",     "L",    "L04",  "L04A",  "L04AX", "L04AX03",
  "SULFASSALAZINA",  "A",    "A07",  "A07E",  "A07EC", "A07EC01"
)

# Annual denominators: total IBD prescriptions in SUS per year
annual_denominators <- tibble(
  ano   = 2008:2022,
  total = c(169182, 179554, 213899, 251082, 271413,
            296164, 346300, 368827, 377762, 399288,
            455573, 476046, 585429, 589360, 535203)
)

# Annual denominators by age group
# Note: data values ("Criancas", "Adultos", "Idosos") must match the raw dataset
age_denominators <- tribble(
  ~ano,  ~idade_cat,   ~total,
  2008, "Criancas",   6191,   2009, "Criancas",   5885,   2010, "Criancas",   6742,
  2011, "Criancas",   7812,   2012, "Criancas",   8170,   2013, "Criancas",   8591,
  2014, "Criancas",  10085,   2015, "Criancas",  10568,   2016, "Criancas",  10751,
  2017, "Criancas",  11607,   2018, "Criancas",  13091,   2019, "Criancas",  14134,
  2020, "Criancas",  17054,   2021, "Criancas",  18333,   2022, "Criancas",  17087,
  2008, "Adultos",  146541,   2009, "Adultos",  155600,   2010, "Adultos",  185364,
  2011, "Adultos",  216504,   2012, "Adultos",  232723,   2013, "Adultos",  253212,
  2014, "Adultos",  293953,   2015, "Adultos",  311794,   2016, "Adultos",  318520,
  2017, "Adultos",  334838,   2018, "Adultos",  378200,   2019, "Adultos",  391416,
  2020, "Adultos",  478475,   2021, "Adultos",  479252,   2022, "Adultos",  428667,
  2008, "Idosos",   16450,    2009, "Idosos",   18069,    2010, "Idosos",   21793,
  2011, "Idosos",   26766,    2012, "Idosos",   30520,    2013, "Idosos",   34361,
  2014, "Idosos",   42262,    2015, "Idosos",   46465,    2016, "Idosos",   48491,
  2017, "Idosos",   52843,    2018, "Idosos",   64282,    2019, "Idosos",   70496,
  2020, "Idosos",   89900,    2021, "Idosos",   91775,    2022, "Idosos",   89449
)

# Annual denominators by sex
sex_denominators <- tribble(
  ~ano,  ~sexo_cat,      ~total,
  2008, "Masculino",  68617,   2009, "Masculino",  72565,   2010, "Masculino",  86971,
  2011, "Masculino", 102874,   2012, "Masculino", 112248,   2013, "Masculino", 122051,
  2014, "Masculino", 143569,   2015, "Masculino", 153065,   2016, "Masculino", 157706,
  2017, "Masculino", 168325,   2018, "Masculino", 191040,   2019, "Masculino", 198518,
  2020, "Masculino", 244225,   2021, "Masculino", 244874,   2022, "Masculino", 221514,
  2008, "Feminino",  100565,   2009, "Feminino",  106989,   2010, "Feminino",  126928,
  2011, "Feminino",  148208,   2012, "Feminino",  159165,   2013, "Feminino",  174113,
  2014, "Feminino",  202731,   2015, "Feminino",  215762,   2016, "Feminino",  220056,
  2017, "Feminino",  230963,   2018, "Feminino",  264533,   2019, "Feminino",  277528,
  2020, "Feminino",  341204,   2021, "Feminino",  344486,   2022, "Feminino",  313689
)

# Annual denominators by IBD type
ibd_denominators <- tribble(
  ~ano,  ~tipo_dii,                   ~total,
  2008, "Doenca de Crohn",   85252,   2009, "Doenca de Crohn",   82131,
  2010, "Doenca de Crohn",   97331,   2011, "Doenca de Crohn",  112408,
  2012, "Doenca de Crohn",  120641,   2013, "Doenca de Crohn",  129405,
  2014, "Doenca de Crohn",  147724,   2015, "Doenca de Crohn",  157728,
  2016, "Doenca de Crohn",  161404,   2017, "Doenca de Crohn",  171630,
  2018, "Doenca de Crohn",  190182,   2019, "Doenca de Crohn",  192281,
  2020, "Doenca de Crohn",  230372,   2021, "Doenca de Crohn",  227103,
  2022, "Doenca de Crohn",  193582,
  2008, "Retocolite ulcerativa",   83930,   2009, "Retocolite ulcerativa",   97423,
  2010, "Retocolite ulcerativa",  116568,   2011, "Retocolite ulcerativa",  138674,
  2012, "Retocolite ulcerativa",  150772,   2013, "Retocolite ulcerativa",  166759,
  2014, "Retocolite ulcerativa",  198576,   2015, "Retocolite ulcerativa",  211099,
  2016, "Retocolite ulcerativa",  216358,   2017, "Retocolite ulcerativa",  227658,
  2018, "Retocolite ulcerativa",  265391,   2019, "Retocolite ulcerativa",  283765,
  2020, "Retocolite ulcerativa",  355057,   2021, "Retocolite ulcerativa",  362257,
  2022, "Retocolite ulcerativa",  341621
)

# Annual denominators by race
race_denominators <- tribble(
  ~ano,  ~raca_cat,     ~total,
  2008, "Nao negra",  26935,   2009, "Nao negra",  28316,   2010, "Nao negra",  24819,
  2011, "Nao negra",  29766,   2012, "Nao negra",  44910,   2013, "Nao negra",  57035,
  2014, "Nao negra",  74691,   2015, "Nao negra",  64801,   2016, "Nao negra",  57441,
  2017, "Nao negra",  67116,   2018, "Nao negra",  77830,   2019, "Nao negra",  98822,
  2020, "Nao negra", 110532,   2021, "Nao negra", 111985,   2022, "Nao negra", 154152,
  2008, "Negra",    3305,      2009, "Negra",    3967,      2010, "Negra",    8940,
  2011, "Negra",   10647,      2012, "Negra",   12331,      2013, "Negra",   15682,
  2014, "Negra",   19451,      2015, "Negra",   35893,      2016, "Negra",   51759,
  2017, "Negra",   58818,      2018, "Negra",   70768,      2019, "Negra",   88619,
  2020, "Negra",  100542,      2021, "Negra",  101400,      2022, "Negra",  126081
)

# ==== 2. DATA LOADING AND PREPARATION ====

# Load the preprocessed IBD dataset
load("path/to/your/bancos.RData")

# Add the English region column (derived from state abbreviation UF)
dii_final <- dii_final %>% add_region()

# Quick check
cat("Prescriptions per year:\n")
print(table(dii_final$ano))

# ==== 3. DATASET CREATION ====

# Shared APAC columns for both biologics and conventional datasets
apac_columns <- c(
  "AP_CNSPCN", "AP_UFMUN", "AP_MUNPCN", "AP_UFNACIO", "AP_CEPPCN",
  "AP_UFDIF",  "AP_MNDIF",  "AP_AUTORIZ", "AP_CMP",    "AP_PRIPAL",
  "AP_TPATEN", "AP_TPAPAC", "AP_MOTSAI",  "AP_OBITO",  "AP_ENCERR",
  "AP_PERMAN", "AP_ALTA",   "AP_TRANSF",  "AP_APACANT","AP_NUIDADE",
  "AP_SEXO",   "AP_RACACOR","AP_CIDPRI",  "AP_ETNIA",  "AM_PESO",
  "AM_ALTURA", "AM_TRANSPL","AM_QTDTRAN", "AM_GESTANT",
  "UF", "cid", "idade", "idade_cat", "idade_cat2", "sexo_cat",
  "raca", "raca_cat", "medicamento", "dosagem", "via",
  "med_cat", "tipo_dii", "data", "ano", "mes"
)

# 3.1 Biological drugs dataset
biologics <- dii_final %>%
  filter(biologico == "Sim") %>%
  select(all_of(apac_columns)) %>%
  left_join(atc_biologics, by = "medicamento") %>%
  add_region()

# 3.2 Conventional drugs dataset
conventional <- dii_final %>%
  filter(biologico == "Nao") %>%
  select(all_of(apac_columns)) %>%
  left_join(atc_conventional, by = "medicamento") %>%
  add_region()

# ==== 4. DESCRIPTIVE AND TEMPORAL ANALYSES ====

# ── 4.1 Overall biologic prescription rate ───────────────────────────────────

biologics_total <- biologics %>%
  group_by(ano) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(annual_denominators, by = "ano") %>%
  mutate(rate = round((total_bio / total) * 100, 2))

# Line chart
plot_total <- biologics_total %>%
  ggplot(aes(x = ano, y = rate)) +
  geom_line(color = "darkorchid4", lwd = 0.5) +
  geom_point(shape = 15, color = "darkorchid4") +
  geom_text(aes(label = round(rate, 1)), vjust = -1, size = 3) +
  theme_bw() +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

plot_total

# Figure 1
ggsave(plot = plot_total, filename = file.path(RESULTS_DIR, "Figure_1.jpeg"),
       width = 30, height = 20, units = "cm")

# Export
write.xlsx(biologics_total, file.path(RESULTS_DIR, "biologics_total.xlsx"))

# ── 4.2 By drug ───────────────────────────────────────────────────────────────

biologics_drug <- biologics %>%
  group_by(ano, medicamento) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(annual_denominators, by = "ano") %>%
  mutate(rate = (total_bio / total) * 100)

# Line chart
plot_drug <- biologics_drug %>%
  ggplot(aes(x = ano, y = rate, colour = medicamento)) +
  geom_line(lwd = 0.5) +
  geom_point(shape = 15) +
  geom_text(aes(label = round(rate, 1)), vjust = -1, size = 3) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

plot_drug

# Figure 2
figure_2 <- ggarrange(
  plot_total + ggtitle("(a)") + theme(plot.title = element_text(face = "bold")),
  plot_drug  + ggtitle("(b)") + theme(plot.title = element_text(face = "bold")),
  nrow = 2, ncol = 1, labels = NULL, legend = "none"
)
ggsave(plot = figure_2, filename = file.path(RESULTS_DIR, "Figure_2.jpeg"),
       width = 20, height = 25, units = "cm")

# Export
write.xlsx(biologics_drug, file.path(RESULTS_DIR, "drug.xlsx"))

# ── 4.3 By age group ──────────────────────────────────────────────────────────

biologics_age <- biologics %>%
  group_by(ano, idade_cat) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(age_denominators, by = c("ano", "idade_cat")) %>%
  mutate(rate = (total_bio / total) * 100)

# Overall age-group chart
plot_age <- biologics_age %>%
  ggplot(aes(x = ano, y = rate, colour = idade_cat)) +
  geom_line(lwd = 0.5) +
  geom_point(shape = 15) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Children", "Adults", "Older adults")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 2)) +
  labs(x = "", y = "%")

plot_age

# Figure 3
ggsave(plot = plot_age, filename = file.path(RESULTS_DIR, "Figure_3.jpeg"),
       width = 25, height = 20, units = "cm")

# By drug within each age group
biologics_age_drug <- biologics %>%
  group_by(ano, idade_cat, medicamento) %>%
  summarise(total_bio_drug = n(), .groups = "drop") %>%
  left_join(biologics_age, by = c("ano", "idade_cat")) %>%
  mutate(rate_drug = (total_bio_drug / total) * 100)

plot_age_children <- biologics_age_drug %>%
  filter(idade_cat == "Criancas") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(palette = "Set1",
                      labels = c("Adalimumab", "Infliximab")) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

plot_age_adults <- biologics_age_drug %>%
  filter(idade_cat == "Adultos") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

plot_age_elderly <- biologics_age_drug %>%
  filter(idade_cat == "Idosos") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 0.5)) +
  labs(x = "", y = "%")

# Figure 4
figure_4 <- ggarrange(
  plot_age_children + ggtitle("(a)") + theme(plot.title = element_text(face = "bold")),
  ggarrange(
    plot_age_adults  + ggtitle("(b)") + theme(plot.title = element_text(face = "bold")),
    plot_age_elderly + ggtitle("(c)") + theme(plot.title = element_text(face = "bold")),
    ncol = 2, labels = NULL
  ),
  nrow = 2
)
ggsave(plot = figure_4, filename = file.path(RESULTS_DIR, "Figure_4.jpeg"),
       width = 30, height = 25, units = "cm")

# Export
write.xlsx(biologics_age, file.path(RESULTS_DIR, "age.xlsx"))
write.xlsx(biologics_age_drug %>% filter(idade_cat == "Criancas"), file.path(RESULTS_DIR, "age_drug_children.xlsx"))
write.xlsx(biologics_age_drug %>% filter(idade_cat == "Adultos"),  file.path(RESULTS_DIR, "age_drug_adults.xlsx"))
write.xlsx(biologics_age_drug %>% filter(idade_cat == "Idosos"),   file.path(RESULTS_DIR, "age_drug_elderly.xlsx"))

# ── 4.4 By sex ────────────────────────────────────────────────────────────────

biologics_sex <- biologics %>%
  group_by(ano, sexo_cat) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(sex_denominators, by = c("ano", "sexo_cat")) %>%
  mutate(rate = (total_bio / total) * 100)

# Overall sex chart
plot_sex <- biologics_sex %>%
  ggplot(aes(x = ano, y = rate, colour = sexo_cat)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(palette = "Set1", labels = c("Male", "Female")) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 2)) +
  labs(x = "", y = "%")

plot_sex

# Figure 5
ggsave(plot = plot_sex, filename = file.path(RESULTS_DIR, "Figure_5.jpeg"),
       width = 25, height = 15, units = "cm")

# By drug within each sex
biologics_sex_drug <- biologics %>%
  group_by(ano, sexo_cat, medicamento) %>%
  summarise(total_bio_drug = n(), .groups = "drop") %>%
  left_join(biologics_sex, by = c("ano", "sexo_cat")) %>%
  mutate(rate_drug = (total_bio_drug / total) * 100)

plot_sex_female <- biologics_sex_drug %>%
  filter(sexo_cat == "Feminino") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 0.5)) +
  labs(x = "", y = "%")

plot_sex_male <- biologics_sex_drug %>%
  filter(sexo_cat == "Masculino") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 0.5)) +
  labs(x = "", y = "%")

# Figure 6
figure_6 <- ggarrange(
  plot_sex_female + ggtitle("(a)") + theme(plot.title = element_text(face = "bold")),
  plot_sex_male   + ggtitle("(b)") + theme(plot.title = element_text(face = "bold")),
  ncol = 1, nrow = 2, labels = NULL
)
ggsave(plot = figure_6, filename = file.path(RESULTS_DIR, "Figure_6.jpeg"),
       width = 20, height = 25, units = "cm")

# Export
write.xlsx(biologics_sex, file.path(RESULTS_DIR, "sex.xlsx"))
write.xlsx(biologics_sex_drug %>% filter(sexo_cat == "Feminino"),  file.path(RESULTS_DIR, "sex_drug_female.xlsx"))
write.xlsx(biologics_sex_drug %>% filter(sexo_cat == "Masculino"), file.path(RESULTS_DIR, "sex_drug_male.xlsx"))

# ── 4.5 By IBD type ───────────────────────────────────────────────────────────

cat("\nPrescriptions by IBD type and year:\n")
print(table(dii_final$tipo_dii, dii_final$ano, useNA = "always"))

biologics_ibd <- biologics %>%
  group_by(ano, tipo_dii) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(ibd_denominators, by = c("ano", "tipo_dii")) %>%
  mutate(rate = (total_bio / total) * 100)

# Overall IBD type chart
plot_ibd <- biologics_ibd %>%
  ggplot(aes(x = ano, y = rate, colour = tipo_dii)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Crohn disease", "Ulcerative colitis")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 100, by = 2)) +
  labs(x = "", y = "%")

plot_ibd

# Figure 7
ggsave(plot = plot_ibd, filename = file.path(RESULTS_DIR, "Figure_7.jpeg"),
       width = 25, height = 15, units = "cm")

# By drug within each IBD type
biologics_ibd_drug <- biologics %>%
  group_by(ano, tipo_dii, medicamento) %>%
  summarise(total_bio_drug = n(), .groups = "drop") %>%
  left_join(biologics_ibd, by = c("ano", "tipo_dii")) %>%
  mutate(rate_drug = (total_bio_drug / total) * 100)

plot_crohn <- biologics_ibd_drug %>%
  filter(tipo_dii == "Doenca de Crohn") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

plot_colitis <- biologics_ibd_drug %>%
  filter(tipo_dii == "Retocolite ulcerativa") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 0.25)) +
  labs(x = "", y = "%")

# Figure 8
figure_8 <- ggarrange(
  plot_crohn   + ggtitle("(a)") + theme(plot.title = element_text(face = "bold")),
  plot_colitis + ggtitle("(b)") + theme(plot.title = element_text(face = "bold")),
  ncol = 1, nrow = 2, labels = NULL
)
ggsave(plot = figure_8, filename = file.path(RESULTS_DIR, "Figure_8.jpeg"),
       width = 20, height = 25, units = "cm")

# Export
write.xlsx(biologics_ibd, file.path(RESULTS_DIR, "ibd_type.xlsx"))
write.xlsx(biologics_ibd_drug %>% filter(tipo_dii == "Doenca de Crohn"),       file.path(RESULTS_DIR, "ibd_drug_crohn.xlsx"))
write.xlsx(biologics_ibd_drug %>% filter(tipo_dii == "Retocolite ulcerativa"), file.path(RESULTS_DIR, "ibd_drug_colitis.xlsx"))

# ── 4.6 By race ───────────────────────────────────────────────────────────────

cat("\nPrescriptions by race and year:\n")
print(table(dii_final$raca_cat, dii_final$ano, useNA = "always"))

biologics_race <- biologics %>%
  group_by(ano, raca_cat) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(race_denominators, by = c("ano", "raca_cat")) %>%
  mutate(rate = (total_bio / total) * 100) %>%
  filter(!is.na(rate))

# Overall race chart
plot_race <- biologics_race %>%
  ggplot(aes(x = ano, y = rate, colour = raca_cat)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(palette = "Set1", labels = c("Non-black", "Black")) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 100, by = 1)) +
  labs(x = "", y = "%")

plot_race

# Figure 9
ggsave(plot = plot_race, filename = file.path(RESULTS_DIR, "Figure_9.jpeg"),
       width = 25, height = 15, units = "cm")

# By drug within each race group
biologics_race_drug <- biologics %>%
  group_by(ano, raca_cat, medicamento) %>%
  summarise(total_bio_drug = n(), .groups = "drop") %>%
  left_join(biologics_race, by = c("ano", "raca_cat")) %>%
  mutate(rate_drug = (total_bio_drug / total) * 100)

plot_race_nonblack <- biologics_race_drug %>%
  filter(raca_cat == "Nao negra") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

plot_race_black <- biologics_race_drug %>%
  filter(raca_cat == "Negra") %>%
  ggplot(aes(x = ano, y = rate_drug, colour = medicamento)) +
  geom_line(lwd = 0.5) + geom_point(shape = 15) +
  geom_text(aes(label = round(rate_drug, 1)), vjust = -1, size = 3, show.legend = FALSE) +
  scale_colour_brewer(
    palette = "Set1",
    labels  = c("Adalimumab", "Certolizumab pegol", "Infliximab", "Vedolizumab")
  ) +
  theme_bw() +
  theme(legend.position = "bottom", legend.title = element_blank()) +
  scale_x_continuous(breaks = seq(2008, 2022, by = 1)) +
  scale_y_continuous(breaks = seq(0, 50, by = 1)) +
  labs(x = "", y = "%")

# Figure 10
figure_10 <- ggarrange(
  plot_race_nonblack + ggtitle("(a)") + theme(plot.title = element_text(face = "bold")),
  plot_race_black    + ggtitle("(b)") + theme(plot.title = element_text(face = "bold")),
  ncol = 1, nrow = 2, labels = NULL
)
ggsave(plot = figure_10, filename = file.path(RESULTS_DIR, "Figure_10.jpeg"),
       width = 20, height = 25, units = "cm")

# Export
write.xlsx(biologics_race, file.path(RESULTS_DIR, "race.xlsx"))
write.xlsx(biologics_race_drug %>% filter(raca_cat == "Nao negra"), file.path(RESULTS_DIR, "race_drug_nonblack.xlsx"))
write.xlsx(biologics_race_drug %>% filter(raca_cat == "Negra"),     file.path(RESULTS_DIR, "race_drug_black.xlsx"))

# ── 4.7 Temporal analysis: Prais-Winsten regression ───────────────────────────

# 4.7.1 Brazil overall
model_overall <- lm(log(rate) ~ ano, data = biologics_total)
summary(model_overall)

# Durbin-Watson test: p < 0.05 indicates residual autocorrelation
# H0: residuals are not correlated; H1: residuals are autocorrelated
dwtest(model_overall)
# If p < 0.05 → proceed with Prais-Winsten regression

model_pw <- prais_winsten(log(rate) ~ ano,
                          data  = biologics_total,
                          index = "ano")
summary(model_pw)
cat("\nBrazil overall:\n")
calculate_apc(model_pw, group = "Brazil")

# 4.7.2 By age group
cat("\nAge group:\n")
results_age <- map_dfr(
  c("Criancas", "Adultos", "Idosos"),
  function(cat) {
    data <- biologics_age %>% filter(idade_cat == cat)
    model <- prais_winsten(log(rate) ~ ano, data = data, index = "ano")
    calculate_apc(model, group = cat)
  }
)
print(results_age)

# 4.7.3 By sex
cat("\nSex:\n")
results_sex <- map_dfr(
  c("Feminino", "Masculino"),
  function(cat) {
    data <- biologics_sex %>% filter(sexo_cat == cat)
    model <- prais_winsten(log(rate) ~ ano, data = data, index = "ano")
    calculate_apc(model, group = cat)
  }
)
print(results_sex)

# 4.7.4 By race
cat("\nRace:\n")
results_race <- map_dfr(
  c("Negra", "Nao negra"),
  function(cat) {
    data <- biologics_race %>% filter(raca_cat == cat)
    model <- prais_winsten(log(rate) ~ ano, data = data, index = "ano")
    calculate_apc(model, group = cat)
  }
)
print(results_race)

# 4.7.5 By IBD type
cat("\nIBD type:\n")
results_ibd <- map_dfr(
  c("Doenca de Crohn", "Retocolite ulcerativa"),
  function(cat) {
    data <- biologics_ibd %>% filter(tipo_dii == cat)
    model <- prais_winsten(log(rate) ~ ano, data = data, index = "ano")
    calculate_apc(model, group = cat)
  }
)
print(results_ibd)

# 4.7.6 By region
# Denominator: total IBD prescriptions per region per year
totals_by_region <- as.data.frame(table(dii_final$region, dii_final$ano)) %>%
  rename(region = Var1, ano = Var2, total = Freq) %>%
  mutate(ano = as.numeric(as.character(ano)))   # convert factor → numeric

biologics_region <- biologics %>%
  group_by(ano, region) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(totals_by_region, by = c("ano", "region")) %>%
  mutate(rate = (total_bio / total) * 100)

write.xlsx(biologics_region, file.path(RESULTS_DIR, "biologics_region.xlsx"))

cat("\nRegion:\n")
results_region <- map_dfr(
  c("North", "Northeast", "Central-West", "Southeast", "South"),
  function(reg) {
    data <- biologics_region %>% filter(region == reg)
    model <- prais_winsten(log(rate) ~ ano, data = data, index = "ano")
    calculate_apc(model, group = reg)
  }
)
print(results_region)
write.xlsx(results_region, file.path(RESULTS_DIR, "results_region_prais.xlsx"))

# 4.7.7 By state (UF)
totals_by_uf <- as.data.frame(table(dii_final$UF, dii_final$ano)) %>%
  rename(UF = Var1, ano = Var2, total = Freq) %>%
  mutate(ano = as.numeric(as.character(ano)))   # convert factor → numeric

biologics_uf <- biologics %>%
  group_by(ano, UF) %>%
  summarise(total_bio = n(), .groups = "drop") %>%
  left_join(totals_by_uf, by = c("ano", "UF")) %>%
  mutate(rate = (total_bio / total) * 100)

write.xlsx(biologics_uf, file.path(RESULTS_DIR, "biologics_uf.xlsx"))

cat("\nState (UF):\n")
results_uf <- map_dfr(
  sort(unique(biologics_uf$UF)),
  function(uf) {
    data <- biologics_uf %>% filter(UF == uf)
    # tryCatch protects against states with insufficient data for the model
    model <- tryCatch(
      prais_winsten(log(rate) ~ ano, data = data, index = "ano"),
      error = function(e) {
        warning(paste("Model failed for state:", uf, "-", e$message))
        return(NULL)
      }
    )
    if (is.null(model)) return(tibble(group = uf, apc = NA, lci = NA, uci = NA))
    calculate_apc(model, group = uf)
  }
)
print(results_uf)
write.xlsx(results_uf, file.path(RESULTS_DIR, "results_uf_prais.xlsx"))

# ── 4.8 Period analyses ───────────────────────────────────────────────────────

# Brazil overall (mean rates per period)
cat("\nMean prescription rates by period (Brazil overall):\n")
cat(sprintf("  Period 1 (2008-2012): %.2f%%\n",
            mean(biologics_total$rate[biologics_total$ano %in% 2008:2012])))
cat(sprintf("  Period 2 (2013-2017): %.2f%%\n",
            mean(biologics_total$rate[biologics_total$ano %in% 2013:2017])))
cat(sprintf("  Period 3 (2018-2022): %.2f%%\n",
            mean(biologics_total$rate[biologics_total$ano %in% 2018:2022])))

# Helper: summarise data for a given period
period_summary <- function(data, group_var, period_label) {
  data %>%
    group_by({{ group_var }}) %>%
    summarise(
      total     = sum(total,     na.rm = TRUE),
      total_bio = sum(total_bio, na.rm = TRUE),
      .groups   = "drop"
    ) %>%
    mutate(rate   = (total_bio / total) * 100,
           period = period_label)
}

# By region
bio_region_p1 <- biologics_region %>%
  filter(ano %in% 2008:2012) %>% period_summary(region, "2008-2012")
bio_region_p2 <- biologics_region %>%
  filter(ano %in% 2013:2017) %>% period_summary(region, "2013-2017")
bio_region_p3 <- biologics_region %>%
  filter(ano %in% 2018:2022) %>% period_summary(region, "2018-2022")

write.xlsx(bio_region_p1, file.path(RESULTS_DIR, "biologics_region_p1.xlsx"))
write.xlsx(bio_region_p2, file.path(RESULTS_DIR, "biologics_region_p2.xlsx"))
write.xlsx(bio_region_p3, file.path(RESULTS_DIR, "biologics_region_p3.xlsx"))

# By state (UF)
bio_uf_p1 <- biologics_uf %>%
  filter(ano %in% 2008:2012) %>% period_summary(UF, "2008-2012")
bio_uf_p2 <- biologics_uf %>%
  filter(ano %in% 2013:2017) %>% period_summary(UF, "2013-2017")
bio_uf_p3 <- biologics_uf %>%
  filter(ano %in% 2018:2022) %>% period_summary(UF, "2018-2022")

write.xlsx(bio_uf_p1, file.path(RESULTS_DIR, "biologics_uf_p1.xlsx"))
write.xlsx(bio_uf_p2, file.path(RESULTS_DIR, "biologics_uf_p2.xlsx"))
write.xlsx(bio_uf_p3, file.path(RESULTS_DIR, "biologics_uf_p3.xlsx"))

# ==== 5. SPATIAL ANALYSES ====
# Note: analyses are conducted at the state (UF) level. The municipality
# shapefile is used to retrieve the polygons; each municipality inherits its
# state's estimated rate. Spatial autocorrelation (Moran's I and LISA) is
# computed after deduplication to one polygon per state.

# Load Brazil shapefiles (geobr)
brazil_2010 <- read_municipality(code_muni = "all", year = 2010) %>%
  mutate(AP_MUNPCN = substr(code_muni, 1, 6)) %>%
  rename(UF = abbrev_state)   # FIXED: correct dplyr rename syntax

brazil_2015 <- read_municipality(code_muni = "all", year = 2015) %>%
  mutate(AP_MUNPCN = substr(code_muni, 1, 6)) %>%
  rename(UF = abbrev_state)

brazil_2020 <- read_municipality(code_muni = "all", year = 2020) %>%
  mutate(AP_MUNPCN = substr(code_muni, 1, 6)) %>%
  rename(UF = abbrev_state)

states  <- read_state(code_state = "all")
regions <- read_region(year = 2015)

# State shapefile with UF column – used for choropleth (rate) maps.
# Choropleth maps colour at the state level; LISA maps use municipality shapefiles.
states_uf <- states %>% rename(UF = abbrev_state)

# LISA colour palette – order matches rgeoda cluster codes:
#   0 Not Significant, 1 High-High, 2 Low-Low, 3 Low-High,
#   4 High-Low, 5 Undefined, 6 Isolated
LISA_COLORS <- c("white", "red", "darkblue", "lightblue", "pink", "gray60", "gray40")

# Helper: build a choropleth map of prescription rates  (tmap v4 syntax).
# data_sf  – state-level sf (states_uf joined with EB rates).
# rate_col – pre-classified factor column (eb_rate_class) produced by cut();
#            breaks and labels are defined per period in the data preparation step.
map_rate <- function(data_sf, rate_col, plot_title) {
  tm_shape(data_sf) +
    tm_fill(rate_col,
            fill.scale  = tm_scale_categorical(values = "YlOrBr", value.na = "white"),
            fill.legend = tm_legend(title = "Prescription (%)")) +
    tm_shape(states)  + tm_borders(lwd = 0.5, col = "gray") +
    tm_shape(regions) + tm_borders(lwd = 0.5, col = "black") +
    tm_layout(
      legend.outside    = FALSE,
      legend.position   = c("left", "bottom"),
      legend.text.size  = 0.5,
      legend.title.size = 0.7,
      frame             = TRUE,
      title             = plot_title,
      title.size        = 0.8,
      title.position    = c("left", "top")
    )
}

# Helper: convert raw integer cluster codes to a labelled factor
# (required so tmap v4 can map colours to category names).
# "Isolated" and "Undefined" are collapsed into "Not significant".
# The factor is always set to the 5 standard LISA levels so that all
# categories appear in the legend even when absent in a given period.
LISA_LEVELS <- c("Not significant", "High-High", "Low-Low", "Low-High", "High-Low")

make_lisa_factor <- function(cluster_int, lisa_obj) {
  all_labels <- lisa_labels(lisa_obj)
  f <- factor(cluster_int,
              levels = seq_along(all_labels) - 1L,
              labels = all_labels)
  levels(f)[levels(f) %in% c("Isolated", "Undefined")] <- "Not significant"
  factor(f, levels = LISA_LEVELS)   # fix all 5 levels; keeps empty ones in legend
}

# Helper: build a LISA cluster map  (tmap v4 syntax).
# clusters column must be a factor created by make_lisa_factor().
# Colours are matched by name to guarantee correct assignment even when
# some cluster types are absent (droplevels removes empty levels).
map_lisa <- function(data_sf, cluster_col, plot_title) {
  # Fixed colour vector aligned to LISA_LEVELS (defined alongside make_lisa_factor).
  # Because make_lisa_factor() always sets the same 5 levels, indexing by
  # LISA_LEVELS guarantees the correct colour-to-category mapping in every period.
  colors <- c(
    "Not significant" = "white",
    "High-High"       = "red",
    "Low-Low"         = "darkblue",
    "Low-High"        = "lightblue",
    "High-Low"        = "pink"
  )[LISA_LEVELS]
  tm_shape(data_sf) +
    tm_fill(cluster_col,
            fill.scale  = tm_scale_categorical(values = colors, value.na = "white"),
            fill.legend = tm_legend(title = "Local Moran's Index")) +
    tm_shape(states)  + tm_borders(lwd = 0.5, col = "gray") +
    tm_shape(regions) + tm_borders(lwd = 0.5, col = "black") +
    tm_layout(
      legend.outside    = FALSE,
      legend.position   = c("left", "bottom"),
      legend.text.size  = 0.5,
      legend.title.size = 0.7,
      frame             = TRUE,
      title             = plot_title,
      title.size        = 0.8,
      title.position    = c("left", "top")
    )
}

# ── 5.1 Period 1 (2008-2012) ──────────────────────────────────────────────────

# Total IBD prescriptions per state in the period
uf_counts_p1 <- dii_final %>%
  filter(ano %in% 2008:2012) %>%
  count(UF, name = "total")

# Biologics prescriptions per state in the period
bio_counts_p1 <- biologics %>%
  filter(ano %in% 2008:2012) %>%
  count(UF, region, name = "total_bio")

cat("\nBiologics prescriptions (Period 1 – 2008-2012):\n")
dii_final %>% filter(ano %in% 2008:2012) %>% count(biologico) %>% print()

# Crude rates for Empirical Bayesian estimation
biologics_p1 <- full_join(bio_counts_p1, uf_counts_p1, by = "UF") %>%
  mutate(
    rate       = (total_bio / total) * 100,
    prop_crude = total_bio / total
  ) %>%
  filter(!is.na(rate))

# Empirical Bayesian estimator
eb_rates_p1 <- biologics_p1 %>%
  ungroup() %>%
  add_ebb_estimate(total_bio, total) %>%
  rename(eb_mean = .fitted) %>%
  mutate(
    eb_mean       = round(as.numeric(eb_mean), 2),
    eb_rate       = eb_mean * 100,
    eb_rate_class = cut(eb_rate,
                        breaks = c(0, 10, Inf),
                        labels = c("< 10", "10 to 15"))
  ) %>%
  select(eb_mean, UF, region, eb_rate, eb_rate_class)

# State-level sf for choropleth map (one polygon per state)
eb_sf_state_p1 <- states_uf %>%
  left_join(eb_rates_p1, by = "UF") %>%
  filter(!is.na(eb_rate_class))

# Municipality-level sf for LISA (fine spatial detail)
eb_sf_p1 <- merge(brazil_2010, eb_rates_p1, by = "UF") %>%
  filter(!st_is_empty(.)) %>%
  st_make_valid() %>%
  mutate(eb_rate = replace_na(eb_rate, 0)) %>%
  st_as_sf()

# Choropleth map – prescription rates (state level)
total_a <- map_rate(eb_sf_state_p1, "eb_rate_class", "(a)")

# Queen contiguity weights
queen_w_p1 <- queen_weights(eb_sf_p1, order = 1,
                            include_lower_order = FALSE,
                            precision_threshold = 0)
nb_p1     <- poly2nb(eb_sf_p1, queen = TRUE)
listw_p1  <- nb2listw(nb_p1, zero.policy = TRUE)

# Global Moran's I
moran_p1 <- moran.test(eb_sf_p1$eb_rate, listw_p1, zero.policy = TRUE)
print(moran_p1)

# LISA
eb_var_p1         <- eb_sf_p1["eb_rate"]
lisa_p1           <- local_moran(queen_w_p1, eb_var_p1)
eb_sf_p1$clusters <- make_lisa_factor(lisa_clusters(lisa_p1), lisa_p1)

# Descriptive analysis of clusters by state
uf_p1 <- eb_sf_p1 %>% filter(!duplicated(UF))
tab1(uf_p1$clusters, graph = FALSE)
tabpct(uf_p1$clusters, uf_p1$region, percent = "row", graph = FALSE)

# LISA map
lisa_a <- map_lisa(eb_sf_p1, "clusters", "(a)")

# ── 5.2 Period 2 (2013-2017) ──────────────────────────────────────────────────

uf_counts_p2 <- dii_final %>%
  filter(ano %in% 2013:2017) %>%
  count(UF, name = "total")

bio_counts_p2 <- biologics %>%
  filter(ano %in% 2013:2017) %>%
  count(UF, region, name = "total_bio")

cat("\nBiologics prescriptions (Period 2 – 2013-2017):\n")
dii_final %>% filter(ano %in% 2013:2017) %>% count(biologico) %>% print()

biologics_p2 <- full_join(bio_counts_p2, uf_counts_p2, by = "UF") %>%
  mutate(
    rate       = (total_bio / total) * 100,
    prop_crude = total_bio / total
  ) %>%
  filter(!is.na(rate))

eb_rates_p2 <- biologics_p2 %>%
  ungroup() %>%
  add_ebb_estimate(total_bio, total) %>%
  rename(eb_mean = .fitted) %>%
  mutate(
    eb_mean       = round(as.numeric(eb_mean), 2),
    eb_rate       = eb_mean * 100,
    eb_rate_class = cut(eb_rate,
                        breaks = c(0, 10, 20, 30, Inf),
                        labels = c("< 10", "10 to 20", "21 to 30", "> 30"))
  ) %>%
  select(eb_mean, UF, region, eb_rate, eb_rate_class)

eb_sf_state_p2 <- states_uf %>%
  left_join(eb_rates_p2, by = "UF") %>%
  filter(!is.na(eb_rate_class))

eb_sf_p2 <- merge(brazil_2015, eb_rates_p2, by = "UF") %>%
  filter(!st_is_empty(.)) %>%
  st_make_valid() %>%
  mutate(eb_rate = replace_na(eb_rate, 0)) %>%
  st_as_sf()

total_b <- map_rate(eb_sf_state_p2, "eb_rate_class", "(b)")

queen_w_p2 <- queen_weights(eb_sf_p2, order = 1,
                            include_lower_order = FALSE,
                            precision_threshold = 0)
nb_p2    <- poly2nb(eb_sf_p2, queen = TRUE)
listw_p2 <- nb2listw(nb_p2, zero.policy = TRUE)

moran_p2 <- moran.test(eb_sf_p2$eb_rate, listw_p2, zero.policy = TRUE)
print(moran_p2)

eb_var_p2         <- eb_sf_p2["eb_rate"]
lisa_p2           <- local_moran(queen_w_p2, eb_var_p2)
eb_sf_p2$clusters <- make_lisa_factor(lisa_clusters(lisa_p2), lisa_p2)

uf_p2 <- eb_sf_p2 %>% filter(!duplicated(UF))
tab1(uf_p2$clusters, graph = FALSE)
tabpct(uf_p2$clusters, uf_p2$region, percent = "row", graph = FALSE)

lisa_b <- map_lisa(eb_sf_p2, "clusters", "(b)")

# ── 5.3 Period 3 (2018-2022) ──────────────────────────────────────────────────

uf_counts_p3 <- dii_final %>%
  filter(ano %in% 2018:2022) %>%
  count(UF, name = "total")

bio_counts_p3 <- biologics %>%
  filter(ano %in% 2018:2022) %>%
  count(UF, region, name = "total_bio")

cat("\nBiologics prescriptions (Period 3 – 2018-2022):\n")
dii_final %>% filter(ano %in% 2018:2022) %>% count(biologico) %>% print()

biologics_p3 <- full_join(bio_counts_p3, uf_counts_p3, by = "UF") %>%
  mutate(
    rate       = (total_bio / total) * 100,
    prop_crude = total_bio / total
  ) %>%
  filter(!is.na(rate))

eb_rates_p3 <- biologics_p3 %>%
  ungroup() %>%
  add_ebb_estimate(total_bio, total) %>%
  rename(eb_mean = .fitted) %>%
  mutate(
    eb_mean       = round(as.numeric(eb_mean), 2),
    eb_rate       = eb_mean * 100,
    eb_rate_class = cut(eb_rate,
                        breaks = c(0, 10, 20, 30, 40, Inf),
                        labels = c("< 10", "10 to 20", "21 to 30",
                                   "31 to 40", "> 40"))
  ) %>%
  select(eb_mean, UF, region, eb_rate, eb_rate_class)

eb_sf_state_p3 <- states_uf %>%
  left_join(eb_rates_p3, by = "UF") %>%
  filter(!is.na(eb_rate_class))

eb_sf_p3 <- merge(brazil_2020, eb_rates_p3, by = "UF") %>%
  filter(!st_is_empty(.)) %>%
  st_make_valid() %>%
  mutate(eb_rate = replace_na(eb_rate, 0)) %>%
  st_as_sf()

total_c <- map_rate(eb_sf_state_p3, "eb_rate_class", "(c)")

queen_w_p3 <- queen_weights(eb_sf_p3, order = 1,
                            include_lower_order = FALSE,
                            precision_threshold = 0)
nb_p3    <- poly2nb(eb_sf_p3, queen = TRUE)
listw_p3 <- nb2listw(nb_p3, zero.policy = TRUE)

moran_p3 <- moran.test(eb_sf_p3$eb_rate, listw_p3, zero.policy = TRUE)
print(moran_p3)

eb_var_p3         <- eb_sf_p3["eb_rate"]
lisa_p3           <- local_moran(queen_w_p3, eb_var_p3)
eb_sf_p3$clusters <- make_lisa_factor(lisa_clusters(lisa_p3), lisa_p3)

uf_p3 <- eb_sf_p3 %>% filter(!duplicated(UF))
tab1(uf_p3$clusters, graph = FALSE)
tabpct(uf_p3$clusters, uf_p3$region, percent = "row", graph = FALSE)

lisa_c <- map_lisa(eb_sf_p3, "clusters", "(c)")

# ── 5.4 Export map figures ────────────────────────────────────────────────────

rate_panel <- tmap_arrange(total_a, total_b, total_c,
                           nrow = 1, widths = 2800, heights = 900)
tmap_save(rate_panel, file.path(RESULTS_DIR, "Figure_11.jpeg"), width = 2800, height = 900, asp = 0)

lisa_panel <- tmap_arrange(lisa_a, lisa_b, lisa_c,
                           nrow = 1, widths = 2800, heights = 900)
tmap_save(lisa_panel, file.path(RESULTS_DIR, "Figure_12.jpeg"), width = 2800, height = 900, asp = 0)
