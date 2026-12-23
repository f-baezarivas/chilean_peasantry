### SECTION 5: RESULTS (FIRST SECTION) ###
# Number of peasant households and mean number of peasant workers per peasant household, 2000-2022 (CAF 2007, CAF
# 2021 and CASEN), Figure 1, change in the number of households by municipality (CAF 2007-2021) and Table 2
# (demographic characteristics of the households). The annex reports the mean number of members and peasant
# workers per peasant household by segment, with the bias of the CAF 2007 means.
# The estimates follow the thesis script (Sub-estudio 2 (250705).R, "La evolución del número de trabajadores y
# hogares campesinos 2000-2022"), without the sources not used here (CPV 2002, ENE, EME):
#   - CASEN: broad definition (hog_afc_amp, afc_amp), expanded totals and means with the sample design of each year
#     and 95% confidence intervals; units without strict classification (afc_est / hog_afc_est missing) are excluded
#     from the totals.
#   - CAF: strict definition (hog_afc_est, afc_est; in the CAF strict and broad households coincide), census counts
#     of the full universes, without projection for non-response.
# Requires the output files of data_process/ (master.R) and output/01_methods.rds (analysis/01_methods.R), which
# holds the municipal non-response weights (methods$no_logro$pesos).

if (!require("pacman")) install.packages("pacman")
pacman::p_load(dplyr, purrr, tidyr, survey, ggplot2, hrbrthemes, gridExtra, flextable)

caf07 <- readRDS("output/caf07.rds")
caf07_mie <- readRDS("output/caf07_mie.rds")
caf21_pre <- readRDS("output/caf21_pre.rds")
caf21_hog <- readRDS("output/caf21_hog.rds")
caf21_mie <- readRDS("output/caf21_mie.rds")
casen <- readRDS("output/casen.rds")
casen_mie <- readRDS("output/casen_mie.rds")
pesos_no_logro <- readRDS("output/01_methods.rds")$no_logro$pesos

options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = FALSE) # As in the thesis

results <- list()

# Census value, count or mean (no sampling error)
caf_val <- function(val, año) tibble(año = año, val = val, li = val, ui = val, var = "Estricta", bd = "CAF")


# 1. NUMBER OF PEASANT HOUSEHOLDS ----------------------------------------------

### 1.1 CAF 2007 and CAF 2021
# Full universes (analysis rule 1): caf07 and caf21_pre (both questionnaires), hog_afc_est == 1.
# Expected: 220,038 (2007) and 149,258 (2021).
n_hog_07 <- sum(caf07$hog_afc_est == 1)
n_hog_21 <- sum(caf21_pre$hog_afc_est == 1)

### 1.2 CAF 2021: non-response and abbreviated questionnaire (reported in the text, not in the figure)
# Projected: each unit weighted by 1 / (1 - share of surface not achieved in its municipality); units in
# municipalities without information keep weight 1 (as in block 4 of analysis/01_methods.R).
# Abbreviated: identified households that answered the abbreviated questionnaire (UAC with production).
# Expected: 149,258 identified, 193,081 projected, 34,262 abbreviated (23.0%).
afc21 <- caf21_pre %>%
  filter(hog_afc_est == 1) %>%
  left_join(select(pesos_no_logro, cod_com_0721, peso_no_logro), by = "cod_com_0721") %>%
  mutate(peso_no_logro = coalesce(peso_no_logro, 1))

tab_n21 <- tibble(
  indicador = c("Hogares campesinos identificados", "Hogares campesinos proyectados con el no logro comunal",
                "Hogares campesinos identificados con cuestionario abreviado"),
  n = c(nrow(afc21), round(sum(afc21$peso_no_logro)), sum(afc21$cues == "Abreviado"))) %>%
  mutate(pct_identificados = round(100 * n / n[1], 1))
print(as.data.frame(tab_n21))

results$n21 <- tab_n21
rm(afc21)

### 1.3 Series (CASEN 2000-2022, CAF 2007 and 2021)
# CASEN: expanded total for each year, with the design of that year (strata are year-specific) and 95% confidence
# intervals. The design is built on all units of the year and units without strict classification are excluded
# with subset(), as in the thesis.
fig1_hog_dat <- map(sort(unique(casen$año)), function(a) {
  d <- filter(casen, año == a)
  dis <- svydesign(ids = ~varunit, strata = ~varstrat, weights = ~expr, data = d)
  tot <- svytotal(~hog_afc_amp, subset(dis, !is.na(d$hog_afc_est)))
  tibble(año = a, val = unname(coef(tot)), li = val - 1.96 * unname(SE(tot)), ui = val + 1.96 * unname(SE(tot)))
}) %>%
  list_rbind() %>%
  mutate(var = "Ampliada", bd = "CASEN") %>%
  bind_rows(caf_val(n_hog_07, 2007), caf_val(n_hog_21, 2021)) %>%
  arrange(bd, año) %>%
  mutate(var_bd = paste(var, bd, sep = "-"),
         bd = factor(bd, levels = c("CAF", "CASEN")))
print(as.data.frame(mutate(fig1_hog_dat, across(c(val, li, ui), round))))

results$fig1_hog <- fig1_hog_dat


# 2. PEASANT WORKERS PER PEASANT HOUSEHOLD -------------------------------------
# Mean number of peasant workers per peasant household, not totals: CAF 2007 and CAF 2021 do not record members
# for the same households (see the note on analysis rule 2 in master.R). All peasant households with valid values:
#   - CAF 2007: households with members recorded (caf07_mie), both segments of cues_21. Members were recorded almost
#     only for households of producers living on the farm (dir_vive_predio == 1 and tot_hogares > 0): 143,943 of
#     220,038 peasant households have members, and only 4,000 of these are of producers not living on the farm.
#   - CAF 2021: households of the extended questionnaire (caf21_hog: 129,607 household questionnaires, one per natural
#     person unit with g1 == 1, wherever the producer lives); UAC (abbreviated questionnaire) have no members.
#   - CASEN: peasant households (hog_afc_amp == 1).
# Peasant workers: employed members (15+) who work on the farm (CAF, afc_est) or in peasant agriculture (CASEN,
# afc_amp, which by construction belong to households with hog_afc_amp == 1).

### 2.1 CAF 2007 and CAF 2021
# One row per peasant household. vive (used in the annex): producer living on the farm (2007: dir_vive_predio == 1;
# 2021: dp10 == 1, NA if dp10 == 3, "no sabe"). n_mie and n_tra are NA for households without members.
# Expected: 1.88 workers per household in 2007 (143,943 households with members) and 1.52 in 2021 (115,110).
hog07 <- caf07 %>%
  filter(hog_afc_est == 1) %>%
  transmute(id_hog, cues_21, n_mie, vive = dir_vive_predio == 1) %>%
  left_join(caf07_mie %>%
              filter(hog_afc_est == 1) %>%
              group_by(id_hog) %>%
              summarise(n_tra = sum(afc_est, na.rm = TRUE)),
            by = "id_hog")
hog21 <- caf21_hog %>%
  filter(hog_afc_est == 1) %>%
  transmute(id_hog, n_mie, vive = case_when(dp10 == 1 ~ TRUE, dp10 == 2 ~ FALSE)) %>%
  left_join(caf21_mie %>%
              filter(hog_afc_est == 1) %>%
              group_by(id_hog) %>%
              summarise(n_tra = sum(afc_est, na.rm = TRUE)),
            by = "id_hog")

### 2.2 CASEN
# Expected: 1.28 (2000), 1.24 (2006), 1.17 (2015) and 1.12 (2022).
casen <- casen_mie %>%
  group_by(año, id_hog) %>%
  summarise(n_tra = sum(afc_amp, na.rm = TRUE), .groups = "drop") %>%
  right_join(casen, by = c("año", "id_hog"))

### 2.3 Series (CASEN 2000-2022, CAF 2007 and 2021)
# CASEN: mean per peasant household (hog_afc_amp == 1) for each year, with the design of that year and 95%
# confidence intervals.
fig1_tra_dat <- map(sort(unique(casen$año)), function(a) {
  d <- filter(casen, año == a)
  dis <- svydesign(ids = ~varunit, strata = ~varstrat, weights = ~expr, data = d)
  m <- svymean(~n_tra, subset(dis, hog_afc_amp == 1))
  tibble(año = a, val = unname(coef(m)), li = val - 1.96 * unname(SE(m)), ui = val + 1.96 * unname(SE(m)))
}) %>%
  list_rbind() %>%
  mutate(var = "Ampliada", bd = "CASEN") %>%
  bind_rows(caf_val(mean(hog07$n_tra, na.rm = TRUE), 2007), caf_val(mean(hog21$n_tra, na.rm = TRUE), 2021)) %>%
  arrange(bd, año) %>%
  mutate(var_bd = paste(var, bd, sep = "-"),
         bd = factor(bd, levels = c("CAF", "CASEN")))
print(as.data.frame(mutate(fig1_tra_dat, across(c(val, li, ui), \(x) round(x, 2)))))

results$fig1_tra <- fig1_tra_dat

### 2.4 CAF: peasant households by number of peasant workers
# Distribution (0, 1, 2, 3 or more peasant workers) of the peasant households with members recorded (section 2.1):
# CAF 2007 total and extended segment, and CAF 2021.
# Expected (% with 0 / 1 / 2 / 3+): 2007 total 7.2 / 34.3 / 36.2 / 22.2; 2007 extended 5.5 / 33.2 / 36.9 / 24.4;
# 2021 0.0 / 59.6 / 31.7 / 8.8.
results$dist_tra <- map2(list(hog07, filter(hog07, cues_21 == "Extendido"), hog21),
                         c("CAF 2007 total", "CAF 2007 extendido", "CAF 2021"), function(h, censo) {
  h %>%
    filter(!is.na(n_tra)) %>%
    mutate(trabajadores = cut(n_tra, c(-Inf, 0, 1, 2, Inf), labels = c("0", "1", "2", "3+"))) %>%
    count(trabajadores) %>%
    mutate(censo = censo, pct = 100 * n / sum(n), .before = 1)
}) %>%
  list_rbind()
print(as.data.frame(mutate(results$dist_tra, pct = round(pct, 1))))

### 2.5 CAF: peasant households by number of members
# Distribution (1 to 7, 8 or more members) of the peasant households with members recorded (section 2.1): CAF 2007
# total and extended segment, and CAF 2021. Compare percentages, not counts: in 2007 members were recorded almost only
# for producers living on the farm. "Residentes": only producers living on the farm (vive).
# Expected (% of one-person households): 2007 total 12.4; 2007 extended 12.5; 2021 37.0; residents, 2007 extended 12.3
# and 2021 34.0.
results$dist_mie <- map2(list(hog07, filter(hog07, cues_21 == "Extendido"), hog21,
                              filter(hog07, cues_21 == "Extendido", vive), filter(hog21, vive)),
                         c("CAF 2007 total", "CAF 2007 extendido", "CAF 2021", "CAF 2007 extendido, residentes",
                           "CAF 2021, residentes"), function(h, censo) {
  h %>%
    filter(!is.na(n_mie)) %>%
    mutate(miembros = cut(n_mie, c(0:7, Inf), labels = c(1:7, "8+"))) %>%
    count(miembros) %>%
    mutate(censo = censo, pct = 100 * n / sum(n), .before = 1)
}) %>%
  list_rbind()
print(as.data.frame(mutate(results$dist_mie, pct = round(pct, 1))))

### 2.6 CAF 2021: households formed only by one or two older persons
# Peasant households of the extended questionnaire with one or two members, all aged 65 or over (n_ancianos, as in
# Table 2). pct: share of all peasant households of the extended questionnaire (115,110).
# Expected: 17,288 one-person (15.0%) and 9,762 two-person households (8.5%), 27,050 in total (23.5%).
results$hog_ancianos <- caf21_hog %>%
  filter(hog_afc_est == 1) %>%
  summarise(hogares = n(),
            una_persona = sum(n_mie == 1 & n_ancianos == 1),
            dos_personas = sum(n_mie == 2 & n_ancianos == 2),
            una_o_dos = una_persona + dos_personas) %>%
  pivot_longer(-hogares, names_to = "hogar", values_to = "n") %>%
  mutate(pct = 100 * n / hogares)
print(as.data.frame(mutate(results$hog_ancianos, pct = round(pct, 1))))


# 3. FIGURE 1 ------------------------------------------------------------------
# Same design as the thesis figure (fig1_tra and fig1_hog side by side, one line per source, 95% confidence
# intervals for CASEN), with households on the left and peasant workers per household on the right.

fig1_hog <- ggplot(fig1_hog_dat, aes(x = as.integer(año), y = val / 1000, color = bd, group = var_bd)) +
  geom_line() +
  geom_pointrange(aes(ymin = li / 1000, ymax = ui / 1000)) +
  geom_text(aes(label = round(val / 1000, 1), y = (val / 1000) + 10), show.legend = FALSE) +
  scale_color_ipsum(name = "") +
  scale_x_continuous(breaks = seq(2000, 2022, 3), expand = expansion(add = 1)) +
  theme_ipsum() +
  theme(legend.position = "bottom",
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.x = element_blank()) +
  labs(subtitle = "Hogares campesinos", x = "", y = "Miles de hogares")

fig1_tra <- ggplot(fig1_tra_dat, aes(x = as.integer(año), y = val, color = bd, group = var_bd)) +
  geom_line() +
  geom_pointrange(aes(ymin = li, ymax = ui)) +
  geom_text(aes(label = sprintf("%.2f", val), y = val + 0.05), show.legend = FALSE) +
  scale_color_ipsum(name = "") +
  scale_x_continuous(breaks = seq(2000, 2022, 3), expand = expansion(add = 1)) +
  theme_ipsum() +
  theme(legend.position = "bottom",
        panel.grid.minor.y = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.x = element_blank()) +
  labs(subtitle = "Trabajadores campesinos por hogar", x = "", y = "Trabajadores por hogar")

# Title and caption span both panels
fig1 <- arrangeGrob(
  fig1_hog, fig1_tra, nrow = 1, padding = grid::unit(1.5, "line"),
  top = grid::textGrob("Evolución de los hogares campesinos y de los trabajadores campesinos por hogar. 2000-2022",
                       x = grid::unit(30, "pt"), hjust = 0, 
                       gp = grid::gpar(fontsize = 18, fontface = "bold")),
  bottom = grid::textGrob(
    paste0("Elaboración propia en base a datos de CAF y CASEN.\n",
           "Trabajadores por hogar en el CAF: hogares con miembros registrados (en 2007, hogares de ",
           "productores que viven en la explotación; en 2021, sólo hogares con cuestionario extendido).\n",
           "Las barras representan el intervalo de confianza al 95% de cada estimación de CASEN."),
    x = 0.98, hjust = 1, gp = grid::gpar(fontsize = 10, fontface = "italic")))

grid.arrange(fig1)

# ragg renders system fonts (theme_ipsum uses Arial Narrow; if it is not installed, the default sans is used)
ggsave("output/fig1.png", fig1, width = 15, height = 7, dpi = 300, bg = "white")


# 4. SPATIAL VARIATION OF THE NUMBER OF PEASANT HOUSEHOLDS ---------------------
# Change in the number of peasant households by municipality between CAF 2007 and CAF 2021. Follows the thesis script
# (Sub-estudio 1 (260424).R, sections 4.1.2 and 4.2.3), without the rural regions: here the universe is all the
# harmonized municipalities (cod_com_0721) with peasant households. The LISA analysis (4.2.3.1) is pending.
#   - Main estimate: full universes, as in Figure 1 (analysis rule 1).
#   - Two checks, because the increases may depend on what each census recorded:
#       ext: same segment in both censuses (2007: cues_21 == "Extendido"; 2021: extended questionnaire). The
#            abbreviated questionnaire of 2021 records small units that may not have been recorded in 2007.
#       pro: 2021 households projected with the municipal non-response (section 1.2). Upper bound, since part of the
#            surface not achieved was not agricultural.

### 4.1 Peasant households by municipality
# Expected: 305 municipalities; 43 with increase and 262 with decrease (none without change).
dpa_reg <- readxl::read_excel("input/dpa/dpa_codes.xlsx") %>%
  select(cod_com_2018, cod_reg = cod_reg_2018, region = nom_reg_2018)

var_com <- full_join(
  caf07 %>%
    filter(hog_afc_est == 1) %>%
    group_by(cod_com_0721) %>%
    summarise(n07 = n(), n07_ext = sum(cues_21 == "Extendido")),
  caf21_pre %>%
    filter(hog_afc_est == 1) %>%
    group_by(cod_com_0721) %>%
    summarise(n21 = n(), n21_ext = sum(cues == "Extendido")),
  by = "cod_com_0721") %>%
  mutate(across(c(n07, n07_ext, n21, n21_ext), \(x) coalesce(x, 0L))) %>% # One municipality without households in 2021
  left_join(distinct(caf07, cod_com_0721, nom_com_0721), by = "cod_com_0721") %>%
  left_join(select(pesos_no_logro, cod_com_0721, peso_no_logro), by = "cod_com_0721") %>%
  left_join(distinct(caf21_pre, cod_com_0721, cod_com_2018_dom), by = "cod_com_0721") %>%
  mutate(cod_com_2018_dom = coalesce(cod_com_2018_dom, cod_com_0721)) %>%
  left_join(dpa_reg, by = c("cod_com_2018_dom" = "cod_com_2018")) %>%
  mutate(n21_pro = n21 * coalesce(peso_no_logro, 1),
         dif = n21 - n07,
         var = 100 * dif / n07,
         aumenta = n21 > n07,
         aumenta_ext = n21_ext > n07_ext,
         aumenta_pro = n21_pro > n07,
         top100 = min_rank(desc(n07)) <= 100, # 100 municipalities with most peasant households in 2007
         tam07 = cut(n07, c(0, 100, 250, 500, 1000, Inf),
                     labels = c("1-100", "101-250", "251-500", "501-1.000", "Más de 1.000")),
         macrozona = factor(case_when(cod_reg %in% c(15, 1:4) ~ "Norte", # Arica y Parinacota - Coquimbo
                                      cod_reg %in% c(5, 13, 6, 7, 16, 8) ~ "Centro", # Valparaíso - Biobío
                                      cod_reg %in% c(9, 14, 10) ~ "Sur", # La Araucanía - Los Lagos
                                      cod_reg %in% 11:12 ~ "Austral"), # Aysén - Magallanes
                            levels = c("Norte", "Centro", "Sur", "Austral")))
stopifnot(!anyNA(var_com$macrozona), sum(var_com$n07) == n_hog_07, sum(var_com$n21) == n_hog_21)

results$var_com <- var_com

### 4.2 Municipalities with increase and decrease
# By number of households in 2007, macrozone and region: municipalities, those with increase (main estimate and
# checks), households, change of the total and median of the municipal changes.
results$var_com_res <- map(c(total = "total", tam07 = "tam07", macrozona = "macrozona", region = "region"), \(g) {
  var_com %>%
    mutate(total = "Total", region = reorder(region, match(cod_reg, c(15, 1:5, 13, 6, 7, 16, 8, 9, 14, 10:12)))) %>%
    group_by(grupo = .data[[g]]) %>%
    summarise(comunas = n(), aumentan = sum(aumenta), pct_aumentan = 100 * mean(aumenta),
              aumentan_ext = sum(aumenta_ext), aumentan_pro = sum(aumenta_pro),
              hogares_07 = sum(n07), hogares_21 = sum(n21), var_total = 100 * (sum(n21) / sum(n07) - 1),
              var_mediana = median(var), pct_abreviado_21 = 100 * (1 - sum(n21_ext) / sum(n21)))
})
walk(results$var_com_res, \(x) print(as.data.frame(mutate(x, across(where(is.double), \(v) round(v, 1))))))

# Municipalities with increase, compared with those with decrease: households in 2007 and weight in the total
results$var_com_dir <- var_com %>%
  group_by(aumenta) %>%
  summarise(comunas = n(), n07_mediana = median(n07), pct_hogares_07 = 100 * sum(n07) / n_hog_07,
            hogares_07 = sum(n07), dif = sum(dif))
print(as.data.frame(results$var_com_dir))

# Expected: 5 of the 100 municipalities with most households in 2007 (68.7% of the households) increase.
print(var_com %>% filter(top100) %>%
        summarise(comunas = n(), pct_hogares_07 = 100 * sum(n07) / n_hog_07, aumentan = sum(aumenta),
                  aumentan_ext = sum(aumenta_ext), aumentan_pro = sum(aumenta_pro)))

# List of the municipalities with increase
print(var_com %>%
        filter(aumenta) %>%
        arrange(macrozona, desc(n07)) %>%
        transmute(macrozona, region, comuna = nom_com_0721, n07, n21, dif, var = round(var, 1), aumenta_ext, top100) %>%
        as.data.frame())

### 4.3 Map
# Municipalities with less than 50 peasant households in 2007 in gray (unstable rates). The islands without
# geometry in dpa_com (Rapa Nui and Juan Fernández) are not shown.
mapa_com <- sf::st_read("output/dpa_com.gpkg", quiet = TRUE) %>%
  select(cod_com_0721) %>%
  inner_join(var_com, by = "cod_com_0721") %>%
  mutate(var_cat = cut(if_else(n07 < 50, NA, var), c(-Inf, -60, -40, -20, 0, Inf),
                       labels = c("-60% o menos", "-60% a -40%", "-40% a -20%", "-20% a 0%", "Aumenta")))

fig_var_com <- map(levels(var_com$macrozona), \(z) {
  ggplot(filter(mapa_com, macrozona == z)) +
    geom_sf(aes(fill = var_cat), color = "white", linewidth = 0.1, show.legend = TRUE) +
    scale_fill_manual(name = "", drop = FALSE, na.value = "gray80",
                      values = c("-60% o menos" = "#7f2704", "-60% a -40%" = "#d94801", "-40% a -20%" = "#fd8d3c",
                                 "-20% a 0%" = "#fdd0a2", "Aumenta" = "#2171b5"),
                      labels = \(x) coalesce(x, "Menos de 50 hogares en 2007")) +
    theme_void() +
    theme(legend.position = if (z == "Austral") "right" else "none", plot.title = element_text(hjust = 0.5)) +
    labs(title = z)
}) %>%
  arrangeGrob(grobs = ., nrow = 1, widths = c(1, 1, 1, 1.8))
if (interactive()) grid.arrange(fig_var_com)
ggsave("output/fig_var_com.png", fig_var_com, device = ragg::agg_png, width = 13, height = 7, dpi = 300, bg = "white")
rm(dpa_reg, mapa_com)


# 5. TABLE 2 -------------------------------------------------------------------
# Demographic characteristics of peasant households, 2000-2022: rows of Table 7.1 of the thesis (Sub-estudio 2
# (250705).R, "Caracterización de los hogares: sub-dimensión estructura familiar") used in the article.
#   - CASEN: peasant households (hog_afc_amp == 1), weighted with expr. Only point estimates are reported, so the
#     sample design is not needed.
#   - CAF 2007: extended segment (analysis rule 2). The thesis used all peasant households; these values are kept in
#     results$tab2_dat as "CAF 2007 total", but not reported in the table.
#   - CAF 2021: household questionnaire (caf21_hog).
# Means and percentages exclude missing values of each variable. In the CAF, member variables (number and age of
# members) and producer variables have different numbers of households with data (results$tab2_n), reported in the
# note of the CAF columns.

### 5.1 Indicators by source
tab2_filas <- tribble(
  ~variable,   ~tipo,   ~etiqueta,
  "n_mie",     "media", "Número de miembros²",
  "n_menores", "media", "Menores de 15 años²",
  "n_adultos", "media", "15-64 años²",
  "n_ancianos", "media", "65 años y más²",
  "edad_jh",   "media", "Edad del jefe de hogar o productor²",
  "mayor_jh",  "pct",   "Jefe de hogar o productor adulto mayor",
  "nedu_jh",   "",      "Nivel educacional del jefe de hogar o productor",
  "nedu_bas",  "pct",   "Hasta básica completa",
  "nedu_minc", "pct",   "Media incompleta",
  "nedu_mcom", "pct",   "Media completa",
  "nedu_sup",  "pct",   "Superior",
  "esc",       "media", "Años de escolaridad del hogar²",
  "mujer_jh",  "pct",   "Jefe de hogar o productor femenino",
  "pue_jh",    "pct",   "Pertenece a pueblo originario")

tab2_hog <- list(
  casen %>% filter(hog_afc_amp == 1) %>% mutate(fuente = paste("CASEN", año), peso = expr),
  caf07 %>% filter(hog_afc_est == 1, cues_21 == "Extendido") %>% mutate(fuente = "CAF 2007", peso = 1),
  caf07 %>% filter(hog_afc_est == 1) %>% mutate(fuente = "CAF 2007 total", peso = 1),
  caf21_hog %>% filter(hog_afc_est == 1) %>% mutate(fuente = "CAF 2021", peso = 1)) %>%
  map(\(h) select(h, any_of(c("fuente", "peso", "n_mie", "n_menores", "n_adultos", "n_ancianos", "edad_jh",
                              "edad_rec_jh", "nedu_jh", "esc", "sex_jh", "pue_jh")))) %>%
  list_rbind() %>%
  transmute(fuente, peso, n_mie, n_menores, n_adultos, n_ancianos, edad_jh,
            mayor_jh = 100 * (edad_rec_jh == "Anciano"),
            nedu_bas = 100 * (nedu_jh == "Hasta básica completa"),
            nedu_minc = 100 * (nedu_jh == "Media incompleta"),
            nedu_mcom = 100 * (nedu_jh == "Media completa"),
            nedu_sup = 100 * (nedu_jh == "Superior"),
            esc, # Only in CASEN
            mujer_jh = 100 * (sex_jh == "Femenino"),
            pue_jh = 100 * (pue_jh == "Pertenece"))

results$tab2_dat <- tab2_hog %>%
  group_by(fuente) %>%
  summarise(across(-peso, \(x) weighted.mean(x, peso, na.rm = TRUE))) %>%
  pivot_longer(-fuente, names_to = "variable", values_to = "val")

# Households with data for each variable (CASEN: sample households). Expected (CAF 2007 / CAF 2021): members 115,150 /
# 115,110; age of the producer 163,710 / 115,109; education 163,633 / 89,998; sex 165,200 / 114,070; indigenous
# people 165,200 / 114,069.
results$tab2_n <- tab2_hog %>%
  group_by(fuente) %>%
  summarise(across(-peso, \(x) sum(!is.na(x))))
print(as.data.frame(results$tab2_n))

### 5.2 Table
# Expected (CASEN 2000 / CASEN 2006 / CAF 2007 / CASEN 2015 / CAF 2021 / CASEN 2022): members 4.16 / 3.85 / 3.48 /
# 3.29 / 2.19 / 2.95; age 54.15 / 55.42 / 57.92 / 55.89 / 59.61 / 56.45; female 13.5 / 16.9 / 29.7 / 19.7 / 33.1 / 31.9%.
results$tab2 <- expand_grid(tab2_filas, fuente = c("CASEN 2000", "CASEN 2006", "CAF 2007", "CASEN 2015", "CAF 2021",
                                                   "CASEN 2022")) %>%
  left_join(results$tab2_dat, by = c("variable", "fuente")) %>%
  mutate(val = case_when(tipo == "" ~ "",
                         is.na(val) ~ "-",
                         tipo == "media" ~ sprintf("%.2f", val),
                         tipo == "pct" ~ sprintf("%.1f%%", val))) %>%
  select(variable, Característica = etiqueta, fuente, val) %>%
  pivot_wider(names_from = fuente, values_from = val)
print(as.data.frame(select(results$tab2, -variable)))

tab2_sub <- results$tab2$variable %in% c("n_menores", "n_adultos", "n_ancianos", "nedu_bas", "nedu_minc",
                                         "nedu_mcom", "nedu_sup") # Indented rows
tab2 <- flextable(select(results$tab2, -variable)) %>%
  bold(part = "header") %>%
  bold(i = !tab2_sub, j = 1) %>%
  padding(i = tab2_sub, j = 1, padding.left = 15) %>%
  align(j = -1, align = "center", part = "all") %>%
  set_header_labels(`CAF 2007` = "CAF 2007¹", `CAF 2021` = "CAF 2021¹") %>%
  set_caption("Tabla 2. Características demográficas de los hogares campesinos (2000-2022)") %>%
  add_footer_lines(c(
    paste("¹ Hogares campesinos con cuestionario extendido en 2021 (2 ha o más, o con ventas) y, en 2007, los que lo",
          "habrían respondido (2 ha o más, o al menos un rubro comercial). Se",
          "excluye el resto porque el cuestionario abreviado de 2021 no incluyó datos del hogar.",
          "En CAF 2007 los datos del productor se calculan para todas las explotaciones con datos disponibles (176,464)",
          "mientras que los datos de los miembros sólo con los hogares que residían en la explotación para los cuales se",
          "registró la información (115,150). En el CAF 2021 son todos los hogares con cuestionario extendido (115,110)."),
    "² Media.",
    "Fuente: elaboración propia en base a datos de CASEN 2000-2022 y CAF 2007-2021.")) %>%
  fontsize(size = 9, part = "all") %>%
  set_table_properties(layout = "autofit", width = 1)
if (interactive()) print(tab2)
save_as_docx(tab2, path = "output/tab2.docx",
             pr_section = officer::prop_section(page_size = officer::page_size(orient = "landscape")))
rm(tab2_hog, tab2_filas, tab2_sub)


# ANNEX: MEMBERS AND PEASANT WORKERS PER PEASANT HOUSEHOLD ---------------------
# Means per peasant household (not totals), which do not depend on how many households each census covers, with
# the households of section 2 (hog07, hog21). A.1-A.4: extended segment (analysis rule 2), all peasant households
# with members recorded. A.5: CAF 2007 by segment. The two censuses do not cover the same households:
#   - CAF 2007: of the 176,464 peasant households of the extended segment, 115,150 have members, and only 3,259 of
#     these are of producers not living on the farm.
#   - CAF 2021: members of all extended households, wherever the producer lives (dp10: "¿El/la productor/a vive en
#     la UPA?", 1 yes, 2 no, 3 does not know).
# Households of producers not living on the farm are smaller, so the 2007 means are overestimated; A.2 and A.5
# quantify this bias with the 2021 gap (block 5 of analysis/revisor_caf21.R shows that covariates do not correct it).
# Members: all persons recorded in the household (n_mie).

### A.1 CAF: extended segment, peasant households with members recorded
# Expected: 2007, 115,150 households with members of 176,464 (3.48 members and 1.96 workers per household); 2021,
# 115,110 of 115,110 (2.19 and 1.52).
hog07_ext <- filter(hog07, cues_21 == "Extendido")

results$anexo_caf <- map2(list(hog07_ext, hog21), c("CAF 2007", "CAF 2021"), function(h, censo) {
  h %>%
    summarise(censo = censo, hogares = n(), hogares_con_miembros = sum(!is.na(n_mie)),
              pct_no_vive_con_miembros = 100 * mean(!vive[!is.na(n_mie)], na.rm = TRUE),
              miembros = mean(n_mie, na.rm = TRUE), trabajadores = mean(n_tra, na.rm = TRUE))
}) %>%
  list_rbind()
print(as.data.frame(results$anexo_caf))

### A.2 Bias of the CAF 2007 means
# If in 2007 households of producers not living on the farm differ from residents by the same gap as in 2021
# (dp10 1 vs 2), and resident households without members are like those with members, the 2007 mean of households
# with members overestimates the mean of all households by (s_tod - s_mie) * gap, where s_tod and s_mie are the
# shares of non-residents among all peasant households and among those with members. The 3,259 non-residents with
# members of 2007 show a similar gap (brecha_2007).
# Expected: 2021 gap of 0.30 members and 0.33 workers; non-residents 33.9% of all 2007 households and 2.8% of those
# with members; bias +0.09 members and +0.10 workers (corrected 2007 means 3.38 and 1.86).
brecha <- function(h, v) mean(h[[v]][h$vive %in% TRUE], na.rm = TRUE) - mean(h[[v]][h$vive %in% FALSE], na.rm = TRUE)
s_tod <- mean(!hog07_ext$vive)
s_mie <- mean(!hog07_ext$vive[!is.na(hog07_ext$n_mie)])

results$anexo_sesgo07 <- tibble(variable = c("n_mie", "n_tra")) %>%
  mutate(media_2007 = map_dbl(variable, \(v) mean(hog07_ext[[v]], na.rm = TRUE)),
         media_2021 = map_dbl(variable, \(v) mean(hog21[[v]], na.rm = TRUE)),
         brecha_2021 = map_dbl(variable, \(v) brecha(hog21, v)),
         brecha_2007 = map_dbl(variable, \(v) brecha(hog07_ext, v)),
         pct_no_vive_todos = 100 * s_tod,
         pct_no_vive_con_miembros = 100 * s_mie,
         sesgo = (s_tod - s_mie) * brecha_2021,
         media_2007_corregida = media_2007 - sesgo,
         cambio = media_2021 - media_2007,
         cambio_corregido = media_2021 - media_2007_corregida)
print(as.data.frame(results$anexo_sesgo07))
rm(s_tod, s_mie)

### A.3 CASEN
# Mean number of members (n_mie) and peasant workers (n_tra, section 2.2) per peasant household (hog_afc_amp == 1),
# with the design of each year and 95% confidence intervals (one row per year and variable).
anexo_casen <- map(sort(unique(casen$año)), function(a) {
  d <- filter(casen, año == a)
  dis <- svydesign(ids = ~varunit, strata = ~varstrat, weights = ~expr, data = d)
  m <- svymean(~n_mie + n_tra, subset(dis, hog_afc_amp == 1))
  tibble(año = a, variable = names(coef(m)), val = unname(coef(m)), li = val - 1.96 * unname(SE(m)),
         ui = val + 1.96 * unname(SE(m)))
}) %>%
  list_rbind() %>%
  mutate(var = "Ampliada", bd = "CASEN")

### A.4 Series and annex figure (same design as Figure 1, one panel per variable)
results$anexo_hog <- bind_rows(
  anexo_casen,
  results$anexo_caf %>%
    select(censo, n_mie = miembros, n_tra = trabajadores) %>%
    pivot_longer(c(n_mie, n_tra), names_to = "variable", values_to = "val") %>%
    transmute(año = as.integer(substr(censo, 5, 8)), variable, val, li = val, ui = val, var = "Estricta",
              bd = "CAF")) %>%
  arrange(variable, bd, año) %>%
  mutate(var_bd = paste(var, bd, sep = "-"),
         bd = factor(bd, levels = c("CAF", "CASEN")),
         panel = factor(variable, levels = c("n_mie", "n_tra"),
                        labels = c("Miembros por hogar", "Trabajadores campesinos por hogar")))
print(as.data.frame(mutate(results$anexo_hog, across(c(val, li, ui), \(x) round(x, 2)))))
rm(anexo_casen)

fig_anexo <- ggplot(results$anexo_hog, aes(x = as.integer(año), y = val, color = bd, group = var_bd)) +
  geom_line() +
  geom_pointrange(aes(ymin = li, ymax = ui)) +
  geom_label(aes(label = sprintf("%.2f", val)), vjust = -0.4, show.legend = FALSE) +
  facet_wrap(~panel, scales = "free_y") +
  scale_color_ipsum(name = "Base") +
  scale_x_continuous(breaks = seq(2000, 2022, 6), expand = expansion(add = 2)) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  theme_ipsum() +
  theme(legend.position = "bottom") +
  labs(title = "Miembros y trabajadores campesinos por hogar campesino. 2000-2022",
       x = "", y = "Personas por hogar",
       caption = paste0("Elaboración propia en base a datos de CAF y CASEN. Para la CASEN la definición corresponde a ",
                        "la definición ampliada.\nCAF: hogares con cuestionario extendido y miembros registrados (en ",
                        "2007, casi solo de productores que viven en la explotación).\nLas barras representan el ",
                        "intervalo de confianza al 95% de cada estimación."))
if (interactive()) print(fig_anexo)
ggsave("output/fig_anexo_hog.png", fig_anexo, device = ragg::agg_png, width = 10, height = 6, dpi = 300, bg = "white")

### A.5 CAF: peasant workers per peasant household by questionnaire, with the corrected 2007 means
# 2007: segment of the questionnaire each unit would have answered in 2021 (cues_21: extended, abbreviated) and
# total (the value of Figure 1); 2021: extended only (UAC have no members). Corrected mean as in A.2, with the shares
# of non-residents of each segment and the 2021 gap of peasant workers (extended segment, also applied to the
# abbreviated one, for which there is no 2021 data). In 2021 all households have members, so the bias is 0.
# Expected (observed / corrected): 2007 extended 1.96 / 1.86, abbreviated 1.54 / 1.44, total 1.88 / 1.78; 2021 1.52.
brecha_tra_21 <- brecha(hog21, "n_tra")

tra_cues <- function(h, censo, cuestionario) {
  h %>%
    summarise(censo = censo, cuestionario = cuestionario, hogares = n(), hogares_con_miembros = sum(!is.na(n_tra)),
              tra_por_hogar = mean(n_tra, na.rm = TRUE),
              pct_no_vive_todos = 100 * mean(!vive, na.rm = TRUE),
              pct_no_vive_con_miembros = 100 * mean(!vive[!is.na(n_tra)], na.rm = TRUE)) %>%
    mutate(brecha_2021 = brecha_tra_21,
           sesgo = (pct_no_vive_todos - pct_no_vive_con_miembros) / 100 * brecha_2021,
           tra_por_hogar_corregido = tra_por_hogar - sesgo)
}

results$anexo_tra_cues <- bind_rows(
  tra_cues(hog07_ext, "CAF 2007", "Extendido"),
  tra_cues(filter(hog07, cues_21 == "Abreviado"), "CAF 2007", "Abreviado"),
  tra_cues(hog07, "CAF 2007", "Total"),
  tra_cues(hog21, "CAF 2021", "Extendido"))
print(as.data.frame(results$anexo_tra_cues))

rm(hog07, hog07_ext, hog21, brecha_tra_21)
rm(caf07, caf07_mie, caf21_pre, caf21_hog, caf21_mie, casen, casen_mie)


# SAVING ------------------------------------------------------------------

saveRDS(results, "output/02_results_sec5.rds")
