### Matched natural-person units (caf21, Extendido) vs. their source datasets (caf21_ce g1 == 1, caf21_hog)
# CAF 2021 only. Checks whether caf21 can be used for analyses relating household and farm variables: matched
# peasant units (95.1%) do not differ from their sources; matched non-peasant units (82.8%) lose the largest units,
# so peasant/non-peasant comparisons of productive resources use caf21_ce (analysis rules in master.R).
# On each side, units are grouped with the classification of the source: productive questionnaire (hog_afc_est)
# for productive variables, household questionnaire (hog_afc_est_hp, observed or imputed, in caf21 and caf21_hog)
# for household variables. The final classification of caf21_hog (hog_afc_est) is not used here, because for
# matched households it is the productive one.
suppressMessages({library(dplyr); library(tidyr); library(purrr)})

ce  <- readRDS("output/caf21_ce.rds") %>% filter(g1 == 1)
hog <- readRDS("output/caf21_hog.rds")
emp <- readRDS("output/caf21.rds") %>% filter(cues == "Extendido")

lab_afc <- function(x) factor(if_else(x == 1, "Campesinos", "No campesinos"), levels = c("Campesinos", "No campesinos"))

### Productive variables: matched units (Emparejadas) vs. caf21_ce (Origen), by group
vars_ce <- c("hog_afc_est", "sup_tot", "sup_apr", "sup_cul", "sup_pra", "sup_bos", "sup_bar", "us61_16", "us61_17",
             "us61_18", "ga161", "ga172", "ven_pre", "g3")
tab_ce <- bind_rows(Emparejadas = select(emp, all_of(vars_ce)), Origen = select(ce, all_of(vars_ce)), .id = "fuente") %>%
  transmute(fuente, grupo = lab_afc(hog_afc_est), sup_tot, sup_apr, sup_cul, sup_pra, sup_bos, sup_bar,
            sup_noa = us61_16 + us61_17 + us61_18, ga161, ga172,
            ven = coalesce(as.character(ven_pre), "Sin dato"),
            g3 = case_when(g3 == -77 ~ "No aplica (-77)",
                           g3 %in% 1:25 ~ "Agrícola (1-25)",
                           g3 %in% 26:35 ~ "Pecuaria (26-35)",
                           g3 %in% 36:43 ~ "Apoyo y forestal (36-43)",
                           g3 == 44 ~ "No tiene (44)",
                           g3 == 45 ~ "No responde (45)")) %>%
  group_by(fuente, grupo) %>%
  group_modify(\(d, k) {
    num <- tibble(
      var = c("N UPA", "Sup. total, media (ha)", "Sup. total, mediana (ha)", "Sup. aprovechable, media (ha)", "Sup. aprovechable, mediana (ha)",
              "Cultivos, media (ha)", "Praderas (forr.+mej.+nat.), media (ha)", "Plantaciones y bosque nativo, media (ha)",
              "Barbecho, media (ha)", "No aprovechable, media (ha)",
              "Bovinos, cabezas media", "Bovinos, % UPA con", "Ovinos, cabezas media", "Ovinos, % UPA con"),
      val = c(nrow(d), mean(d$sup_tot), median(d$sup_tot), mean(d$sup_apr), median(d$sup_apr),
              mean(d$sup_cul), mean(d$sup_pra), mean(d$sup_bos), mean(d$sup_bar), mean(d$sup_noa),
              mean(d$ga161), 100 * mean(d$ga161 > 0), mean(d$ga172), 100 * mean(d$ga172 > 0)))
    ven <- d %>% count(var = paste0("Ventas ", ven)) %>% mutate(val = 100 * n / sum(n)) %>% select(-n)
    g3  <- d %>% count(var = paste0("g3: ", g3)) %>% mutate(val = 100 * n / sum(n)) %>% select(-n)
    bind_rows(num, ven, g3)
  }) %>%
  ungroup() %>%
  pivot_wider(names_from = fuente, values_from = val, values_fill = 0) %>%
  mutate(Dif = Emparejadas - Origen)

### Household variables: matched units (Emparejadas) vs. caf21_hog (Origen), by group
# Classification from the household questionnaire in both sources
vars_hog <- c("hog_afc_est_hp", "n_mie", "sex_jh", "edad_jh", "nedu_jh")
tab_hog <- bind_rows(Emparejadas = select(emp, all_of(vars_hog)), Origen = select(hog, all_of(vars_hog)), .id = "fuente") %>%
  transmute(fuente, grupo = lab_afc(hog_afc_est_hp), n_mie, sex_jh, edad_jh,
            nedu = coalesce(as.character(nedu_jh), "Sin dato")) %>%
  group_by(fuente, grupo) %>%
  group_modify(\(d, k) {
    num <- tibble(var = c("N hogares", "Tamaño del hogar, media", "Tamaño del hogar, mediana", "Productor mujer, %",
                          "Edad productor, media", "Edad productor, mediana"),
                  val = c(nrow(d), mean(d$n_mie, na.rm = TRUE), median(d$n_mie, na.rm = TRUE),
                          100 * mean(d$sex_jh == "Femenino", na.rm = TRUE),
                          mean(d$edad_jh, na.rm = TRUE), median(d$edad_jh, na.rm = TRUE)))
    edu <- d %>% count(var = paste0("Educ. productor: ", nedu)) %>% mutate(val = 100 * n / sum(n)) %>% select(-n)
    bind_rows(num, edu)
  }) %>%
  ungroup() %>%
  pivot_wider(names_from = fuente, values_from = val, values_fill = 0) %>%
  mutate(Dif = Emparejadas - Origen)

### Formatted tables (one column per group and source)
out <- list(
  ce = tab_ce %>%
    mutate(across(c(Emparejadas, Origen, Dif), ~ formatC(.x, format = "f", digits = 1, big.mark = ".", decimal.mark = ","))) %>%
    pivot_wider(names_from = grupo, values_from = c(Emparejadas, Origen, Dif), names_glue = "{grupo}|{.value}") %>%
    select(var, starts_with("Campesinos"), starts_with("No campesinos")) %>%
    arrange(match(var, unique(tab_ce$var))),
  hog = tab_hog %>%
    mutate(across(c(Emparejadas, Origen, Dif), ~ formatC(.x, format = "f", digits = 1, big.mark = ".", decimal.mark = ","))) %>%
    pivot_wider(names_from = grupo, values_from = c(Emparejadas, Origen, Dif), names_glue = "{grupo}|{.value}") %>%
    select(var, starts_with("Campesinos"), starts_with("No campesinos")) %>%
    arrange(match(var, unique(tab_hog$var))))

### Matched share by region
reg_nom <- c("Tarapacá", "Antofagasta", "Atacama", "Coquimbo", "Valparaíso", "O'Higgins", "Maule", "Biobío", "Araucanía",
             "Los Lagos", "Aysén", "Magallanes", "Metropolitana", "Los Ríos", "Arica y Parinacota", "Ñuble")
reg_orden <- c(15, 1:5, 13, 6, 7, 16, 8, 9, 14, 10:12)

# Productive units: matched (e) and caf21_ce (o)
num <- emp %>% transmute(reg = com %/% 1000, grupo = lab_afc(hog_afc_est))
den <- ce %>% transmute(reg = com %/% 1000, grupo = lab_afc(hog_afc_est))
reg_ce <- full_join(count(num, reg, grupo, name = "e"), count(den, reg, grupo, name = "o"), by = c("reg", "grupo")) %>%
  bind_rows(full_join(count(num, reg, name = "e"), count(den, reg, name = "o"), by = "reg") %>% mutate(grupo = "Total")) %>%
  mutate(pct = 100 * coalesce(e, 0L) / o, base = "UPA")

# Households: matched (e) and caf21_hog (o)
num <- emp %>% transmute(reg, grupo = lab_afc(hog_afc_est_hp))
den <- hog %>% transmute(reg, grupo = lab_afc(hog_afc_est_hp))
reg_hog <- full_join(count(num, reg, grupo, name = "e"), count(den, reg, grupo, name = "o"), by = c("reg", "grupo")) %>%
  bind_rows(full_join(count(num, reg, name = "e"), count(den, reg, name = "o"), by = "reg") %>% mutate(grupo = "Total")) %>%
  mutate(pct = 100 * coalesce(e, 0L) / o, base = "Hogares")
rm(num, den)

out$reg <- bind_rows(reg_ce, reg_hog) %>%
  mutate(col = paste(base, grupo, sep = "|"), reg = factor(reg_nom[reg], levels = reg_nom[reg_orden])) %>%
  select(reg, col, pct, o) %>%
  bind_rows(bind_rows(reg_ce, reg_hog) %>% group_by(base, grupo) %>%
              summarise(pct = 100 * sum(coalesce(e, 0L)) / sum(o), o = sum(o), .groups = "drop") %>%
              transmute(reg = "Total", col = paste(base, grupo, sep = "|"), pct, o)) %>%
  mutate(reg = factor(reg, levels = c(reg_nom[reg_orden], "Total"))) %>%
  arrange(reg)

saveRDS(out, "output/comparacion_emparejadas.rds")
options(width = 250)
print(as.data.frame(out$ce)); print(as.data.frame(out$hog))
print(as.data.frame(out$reg %>% select(-o) %>% pivot_wider(names_from = col, values_from = pct) %>%
                      mutate(across(-reg, ~ round(.x, 1)))))
print(as.data.frame(out$reg %>% select(-pct) %>% pivot_wider(names_from = col, values_from = o)))
