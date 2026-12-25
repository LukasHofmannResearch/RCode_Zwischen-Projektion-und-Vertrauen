#Libraries ----

library(dplyr)
library(writexl)
library(modelsummary)
library(tidyr)
library(Hmisc)
library(effectsize)
library(lmtest)
library(sandwich)

#Data Import & Variable Mapping ----

var_map = tibble::tribble(
  ~raw_item,       ~name,                          ~label,
  
  "SD1",           "gender",                       "Geschlecht",
  "SD2",           "birth_year",                   "Geburtsjahr",
  "SD4_0_harm",    "education",                    "Formales Bildungsniveau",
  "SD20",          "income_monthly",               "Individuelles Monatseinkommen (netto)",
  "SD21",          "income_household",             "Haushaltseinkommen (netto)",
  
  "Q3",            "econ_at_past",                 "Einschätzung der Wirtschaft Österreichs früher",
  "Q4",            "econ_personal_past",           "Einschätzung der Wirtschaft individuell früher",
  
  "Q5c",           "at_circumstances_future",      "Einschätzung der Lebensumstände Österreich zukünftig",
  "Q5b",           "personal_circumstances_future","Einschätzung der Lebensumstände individuell zukünftig",
  
  "Q12a",          "left_right_self",              "Selbstpositionierung Links-Rechts",
  "Q13c",          "fpoe",                         "Wahlwahrscheinlichkeit FPÖ",
  
  "Q22a",          "trust_parliament",             "Vertrauen in Nationalrat",
  "Q22b",          "trust_government",             "Vertrauen in Bundesregierung",
  "Q22c",          "trust_police",                 "Vertrauen in Polizei",
  "Q22d",          "trust_public_television",      "Vertrauen in öffentlich-rechtliches Fernsehen",
  "Q22e",          "trust_justice",                "Vertrauen in Justiz",
  "Q22f",          "trust_constit_court",          "Vertrauen in VfGH",
  "Q22g",          "trust_science",                "Vertrauen in Wissenschaft und Forschung",
  
  "Q28a",          "immigrants_should_adapt",      "Zuwanderer sollen sich anpassen",
  "Q28b",          "immigrants_enrich",            "Zuwanderer bereichern österreichische Kultur",
  "Q28c",          "immigrants_economy_pos",       "Zuwanderer sind gut für Wirtschaft",
  "Q28d",          "immigrants_jobs_loss",         "Zuwanderer nehmen Arbeitsplätze weg",
  "Q28e",          "immigrants_crime",             "Zuwanderer erhöhen Kriminalität",
  "Q28f",          "immigrants_good_for_welfare",  "Zuwanderer gut für Sozialsystem"
)

#map higher resolution education to lower resolution education (sd4 to sd4_)
#code expects Digitze!-Data as data_full (nrow=10,551)

data_full = data_full %>%
  mutate(
    
    SD4_0_harm = case_when(
      
      #when lower resolution, continue
      !is.na(SD4_0) ~ SD4_0,
      
      #else map
      is.na(SD4_0) & SD4 %in% c(1) ~ 1,
      
      is.na(SD4_0) & SD4 %in% c(2,3,4,5) ~ 2,
      
      is.na(SD4_0) & SD4 %in% c(6,7) ~ 3,
      
      is.na(SD4_0) & SD4 %in% c(8) ~ 4,
      
      is.na(SD4_0) & SD4 %in% c(9,10) ~ 5,
      
      is.na(SD4_0) & SD4 %in% c(11,12,13,14,15,16,17) ~ 6,
      
      is.na(SD4_0) & SD4 %in% c(18) ~ 18
    ),
    
    SD4_0_missing_both = ifelse(is.na(SD4_0) & is.na(SD4), ID, NA)
  )

#Collect Relevant Varaibles ----

keep_vars = {
  
  sd_vars = c("ID", #id
              "SD1", #gender
              "SD2", #birth year
              "SD4_0_harm", #education
              "SD20", #netto individual
              "SD21" #netto household
  )
  
  wave_items = c(
    "Q3", #economic situation AT retro
    "Q4", #economic situation individual retro
    "Q13c", #PTV FPÖ
    "Q12a", #left right self
    
    paste0("Q5", letters[2:3]), #circumstances AT prosp
    paste0("Q28", letters[1:6]), #opinions migration
    paste0("Q22", letters[1:7]) #trust
    
  )
  
  waves = 1:10
  
  wave_vars = unlist(lapply(waves, function(w) {
    paste0("w", w, "_", wave_items)
  }))
  
  c(sd_vars, wave_vars)
}

df_clean = data_full[, names(data_full) %in% keep_vars]

#Mapping was done manually with the questionnaire. Here, we can double check to see whether manual matching was correct

var_map$label_raw = vapply(var_map$raw_item, function(it) {
  
  cols = grep(paste0("^w\\d+_", it, "$"), names(df_clean), value = TRUE)
  if (!length(cols)) cols = it
  lab = attr(df_clean[[cols[1]]], "label")
  if (is.null(lab)) NA_character_ else as.character(lab)
} , character(1))

print(var_map[, c("raw_item", "name", "label", "label_raw")])

#Data Cleaning and Aggregation ----
df_clean[, !names(df_clean) %in% c("ID", "SD2")][df_clean[, !names(df_clean) %in% c("ID", "SD2")] == 99] = NA
df_clean[, !names(df_clean) %in% c("ID", "SD2")][df_clean[, !names(df_clean) %in% c("ID", "SD2")] == 88] = NA
df_clean[, !names(df_clean) %in% c("ID", "SD2")][df_clean[, !names(df_clean) %in% c("ID", "SD2")] == 77] = NA
df_clean[, !names(df_clean) %in% c("ID", "SD2")][df_clean[, !names(df_clean) %in% c("ID", "SD2")] == 70] = NA
df_clean$SD4_0_harm[df_clean$SD4_0_harm == 18] = NA

sd_vars = c("ID", "SD1", "SD2", "SD20", "SD21", "SD4_0_harm")
df_data = df_clean[, sd_vars, drop = FALSE]

#Aggregate Wave Items via regex
items = unique(sub("^w\\d+_", "", grep("^w", names(df_clean), value = TRUE)))

label_lookup = data.frame(
  var = names(df_clean),
  label = sapply(df_clean, function(x) attr(x, "label")),
  row.names = NULL
)

for (it in items) {
  
  cols = grep(paste0("^w\\d+_", it, "$"), names(df_clean), value = TRUE)
  
  x = rowMeans(df_clean[, cols], na.rm = TRUE)
  x[is.nan(x)] = NA
  
  df_data[[it]] = as.numeric(x)
  
  lab = label_lookup$label[label_lookup$var == cols[1]]
  attr(df_data[[it]], "label") = lab
}

#Give Columns Lookup Names
names(df_data)[match(var_map$raw_item, names(df_data))] = var_map$name

#Optional: Export as .XLSX ----

write_xlsx(df_data, "data_clean.xlsx")
getwd()

#Final DF for Analyses (non-standardized) ----
df_data

#LM prep

y_vars = c(
  "immigrants_good_for_welfare",
  "immigrants_jobs_loss",
  "immigrants_economy_pos",
  
  
  "immigrants_should_adapt",
  "immigrants_enrich",
  "immigrants_crime",
  
  "fpoe",
  "left_right_self"
  
)

x_vars = c(
  
  "gender",
  "birth_year",
  "education",
  
  "income_monthly",
  "income_household",
  "econ_personal_past",
  "econ_at_past",
  
  "personal_circumstances_future",
  "at_circumstances_future",
  
  "trust_science",
  "trust_government",
  "trust_parliament",
  "trust_police",
  "trust_justice",
  "trust_constit_court",
  "trust_public_television"
)

vars_to_scale = c(
  y_vars,
  x_vars
)

df_data_reg = df_data[complete.cases(df_data[, vars_to_scale]), ]
nrow(df_data_reg)

table(as.numeric(df_data_reg$gender)) #as gender is effectively binary, it will be standardized as numeric

df_data_reg[vars_to_scale] = scale(df_data_reg[vars_to_scale])

models_immigration = list()

for (y in y_vars) {
  df_model = df_data_reg[, c(y, x_vars)]
  
  models_immigration[[y]] = lm(
    as.formula(paste(y, "~", paste(x_vars, collapse = " + "))),
    data = df_model
  )
}

names(models_immigration) = var_map$label[
  match(names(models_immigration), var_map$name)
]

modelsummary(models_immigration) #for some reason, this doesnt show the F-stats, so they are added manually

add_fstat = data.frame(
  term = "F",
  t(sapply(models_immigration, function(m) {
    fs = summary(m)$fstatistic
    sprintf("%.2f", fs[1])
  }))
)

#For H2:Test Domain Specificity (MAÖ vs. MAK) ----

df_h2 = df_data_reg %>%
  mutate(
    mao = rowMeans(cbind(-.data[["immigrants_good_for_welfare"]], #inverse if necessary, reference = right wing
                         -.data[["immigrants_economy_pos"]],
                         .data[["immigrants_jobs_loss"]])),
    mak = rowMeans(cbind(-.data[["immigrants_enrich"]],
                         .data[["immigrants_should_adapt"]],
                         .data[["immigrants_crime"]]))
  )

df_h2 = df_h2 %>%
  mutate(
    mao = as.numeric(scale(mao)),
    mak = as.numeric(scale(mak))
  )

df_h2$mak

#long format, 1 participant = 2 rows
df_h2_long = df_h2 %>%
  select(ID, all_of(x_vars), mao, mak) %>%
  pivot_longer(cols = c(mao, mak),
               names_to = "domain",
               values_to = "ma") %>%
  mutate(domain = factor(domain, levels = c("mak", "mao")))

form_h2 = as.formula(
  paste0("ma ~ (", paste(x_vars, collapse = " + "), ") * domain")
)

df_h2_long

m_h2 = lm(form_h2, data = df_h2_long)

#vcov matrix
ct_h2 = coeftest(m_h2, vcov = vcovCL(m_h2, cluster = df_h2_long$ID))

ct_h2

woel_vars = c("econ_personal_past",
              "econ_at_past",
              "personal_circumstances_future",
              "at_circumstances_future"
)

h2_terms = paste0(woel_vars, ":domainmao")

h2_res = data.frame(
  variable   = woel_vars,
  diff_mao_mak = ct_h2[h2_terms, "Estimate"],
  se         = ct_h2[h2_terms, "Std. Error"],
  t          = ct_h2[h2_terms, "t value"],
  p          = ct_h2[h2_terms, "Pr(>|t|)"],
  row.names  = NULL
)

h2_res

h2_res$ci_low = h2_res$diff_mao_mak - 1.96 * h2_res$se
h2_res$ci_high = h2_res$diff_mao_mak + 1.96 * h2_res$se

min(c(h2_res$ci_low, h2_res$ci_high))
max(c(h2_res$ci_low, h2_res$ci_high))

#H5: Blockwise Regression – inkrementelles R^2 pro Block ----

block_controls = c("gender", "birth_year", "education")

block_oek = c("income_monthly", "income_household",
              "econ_personal_past", "econ_at_past",
              "personal_circumstances_future", "at_circumstances_future")

block_iv  = c("trust_science", "trust_government", "trust_parliament",
              "trust_police", "trust_justice", "trust_constit_court",
              "trust_public_television")

fit_block = function(y, vars, data) {
  lm(as.formula(paste(y, "~", paste(vars, collapse = " + "))), data = data)
}

h5_list = list()

for (y in y_vars) {
  
  m0    = fit_block(y, block_controls, df_data_reg)
  m_oek = fit_block(y, c(block_controls, block_oek), df_data_reg)
  m_iv  = fit_block(y, c(block_controls, block_iv),  df_data_reg)
  m_all = fit_block(y, c(block_controls, block_oek, block_iv), df_data_reg)
  
  r2_all = summary(m_all)$r.squared
  r2_iv  = summary(m_iv)$r.squared
  r2_oek = summary(m_oek)$r.squared
  
  dR2_oek = r2_all - r2_iv
  dR2_iv  = r2_all - r2_oek
  
  a_oek = anova(m_iv,  m_all)
  a_iv  = anova(m_oek, m_all)
  
  h5_list[[y]] = data.frame(
    variable    = y,
    adj_r2_full = summary(m_all)$adj.r.squared,
    dR2_oek     = dR2_oek,
    dR2_iv      = dR2_iv,
    ratio       = dR2_iv / dR2_oek,
    p_iv        = a_iv$`Pr(>F)`[2],
    p_oek       = a_oek$`Pr(>F)`[2]
  )
}

h5_res = bind_rows(h5_list)
h5_res

#correlations ----

df_cor = df_data[, !names(df_data) == "ID"]

cor_mat = rcorr(as.matrix(df_cor))

cor_mat$n
cor_mat$P

trust_vars = c(
  
  "trust_science",
  "trust_government",
  "trust_parliament",
  "trust_police",
  "trust_justice",
  "trust_constit_court",
  "trust_public_television"
  
)

df_cor_fpoe = df_cor[, names(df_cor) %in% c(trust_vars, "fpoe")]
mat_fpoe = cor(df_cor_fpoe, use = "pairwise.complete.obs")
mat_fpoe

df_cor_lrs = df_cor[, names(df_cor) %in% c(trust_vars, "left_right_self")]
mat_lrs = cor(df_cor_lrs, use = "pairwise.complete.obs")
mat_lrs

mat_diff = mat_lrs - mat_fpoe
head(mat_diff, 1)

df_fpoe_lrs = df_cor[, names(df_cor) %in% c("fpoe", "left_right_self")]
rc = rcorr(as.matrix(df_fpoe_lrs))
rc
format.pval(rc$P)

df_media_science = df_cor[, names(df_cor) %in% c("trust_public_television", "trust_science")]
rc = rcorr(as.matrix(df_media_science))
rc
format.pval(rc$P)

#Absolute Trust Differences Left-Right ----

#left=0:4, right=6:10
df_lr = df_data %>%
  filter(
    !is.na(left_right_self),
    (left_right_self <= 4 | left_right_self >= 6)
  ) %>%
  mutate(
    lr_group = case_when(
      left_right_self <= 4 ~ "left",
      left_right_self >= 6 ~ "right"
    )
  )

stats_list = list()

for (v in trust_vars) {
  
  df_tmp = df_lr %>%
    filter(
      !is.na(.data[[v]]),
      !is.na(lr_group)
    )
  
  t = t.test(
    as.formula(paste(v, "~ lr_group")),
    data = df_tmp
  )
  
  d = cohens_d(
    as.formula(paste(v, "~ lr_group")),
    data = df_tmp
  )
  
  n_tbl = df_tmp %>%
    count(lr_group) %>%
    tidyr::pivot_wider(
      names_from = lr_group,
      values_from = n
    )
  
  stats_list[[v]] = data.frame(
    variable = v,
    d = d$Cohens_d,
    p = t$p.value,
    n_left = n_tbl$left,
    n_right = n_tbl$right
  )
}

stats_df = dplyr::bind_rows(stats_list)

stats_df

mean(stats_df$n_left)
mean(stats_df$n_right)

#Left-Right Binning [Fig. 1] ----

df_data_exp = df_data %>%
  mutate(
    left_right_self = as.integer(round(left_right_self))
  )

df_data_exp= df_data_exp %>%
  mutate(
    across(all_of(trust_vars), ~ as.numeric(.x))
  )

plot_data = df_data_exp %>%
  group_by(left_right_self) %>%
  summarise(
    across(all_of(trust_vars), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -left_right_self,
    names_to = "variable",
    values_to = "mean_value"
  )

print(plot_data, n = Inf)

#PTV_FPOE Binning [Fig. 2] ----

df_data_exp = df_data %>%
  mutate(
    fpoe = as.integer(round(fpoe))
  )

df_data_exp = df_data_exp %>%
  mutate(
    across(all_of(trust_vars), ~ as.numeric(.x))
  )

plot_data = df_data_exp %>%
  group_by(fpoe) %>%
  summarise(
    across(all_of(trust_vars), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = -fpoe,
    names_to = "variable",
    values_to = "mean_value"
  )

print(plot_data, n = Inf)

#ESS Data [Fig. 3] ----

df_lr = ESS_data

colnames(df_lr)

institutions = c(
  "universities",
  "scientists",
  "methods",
  "sociology",
  "econ",
  "physics",
  "medical",
  "agricultural",
  "environment"
)

df_lr = ESS_data %>%
  filter(lrs %in% c(0:4, 6:10),
         lrs != 99) %>%
  mutate(
    lr_group = factor(ifelse(lrs <= 4, "left", "right")),
    across(all_of(institutions), ~na_if(., 99))
  )

plot_df = df_lr %>%
  select(all_of(c("lr_group", institutions))) %>%
  pivot_longer(cols = all_of(institutions),
               names_to = "variable",
               values_to = "trust")

plot_df_clean = plot_df %>%
  filter(!is.na(trust))

n_df = plot_df_clean %>%
  group_by(variable, lr_group) %>%
  summarise(n = n(), .groups = "drop") %>%
  pivot_wider(names_from = lr_group, values_from = n)

n_df

stats_list = list()

for (i in institutions) {
  
  df_tmp = df_lr %>%
    filter(
      !is.na(.data[[i]]),
      !is.na(lr_group)
    )
  
  t = t.test(
    as.formula(paste(i, "~ lr_group")),
    data = df_tmp
  )
  
  d = cohens_d(
    as.formula(paste(i, "~ lr_group")),
    data = df_tmp
  )
  
  n_tbl = df_tmp %>%
    count(lr_group) %>%
    tidyr::pivot_wider(
      names_from = lr_group,
      values_from = n
    )
  
  stats_list[[i]] = data.frame(
    variable = i,
    d = round(d$Cohens_d,2),
    p = t$p.value,
    n_left = n_tbl$left,
    n_right = n_tbl$right
  )
}

stats_df = dplyr::bind_rows(stats_list)

stats_df

mean(stats_df$n_left)
mean(stats_df$n_right)

sum(is.na(plot_df))

