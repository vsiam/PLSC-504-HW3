####
#PLSC 504
#HW3 
#Viktar Siamionau
#11/15/2025
library(tidyverse)
library(fixest)       
library(modelsummary)
library(haven)
library(ggplot2)
###
##Replicating original results
#Base models
#Cleaned datasets to replicate original results 
load("replication.RData")
#
trust_vars <- c(
  "trustgovind", "trustarmy", "trustpolice", "trustfsb", "trustcourt",
  "trustmungov", "trustfedgov", "trustduma", "trustprocuracy", "trustun"
)
models <- list()
for (dv in trust_vars) {
  fml <- as.formula(
    paste0(dv, " ~ period3 + period2min + protestday + electday + wealth + education | okrug")
  )
  models[[dv]] <- feols(
    fml,
    data = get(dv),
    vcov = "hetero"
  )
}
dv_full_names <- c(
  trustgovind = "Trust in Government",
  trustarmy = "Trust in Army",
  trustpolice = "Trust in Police",
  trustfsb = "Trust in FSB",
  trustcourt = "Trust in Courts",
  trustmungov = "Trust in Municipal Government",
  trustfedgov = "Trust in Federal Government",
  trustduma = "Trust in Duma",
  trustprocuracy = "Trust in Procuracy",
  trustun = "Trust in UN"
)
names(models) <- dv_full_names
modelsummary(
  models,
  stars = TRUE,
  coef_map = c(
    "period3" = "Post-protest",
    "period2min" = "Post-election",
    "protestday" = "Protest Day",
    "electday" = "Election Day",
    "wealth" = "Wealth",
    "education" = "Education"
  ),
  gof_map = c("nobs", "r.squared")
)
###interaction effect models 
models_2 <- list()
#generating interaction effect vars 
for (df_name in trust_vars) {
  df <- get(df_name)  
  df <- df %>%
    mutate(
      urafterprotest   = ur * period3,
      urpostelection   = ur * period2min,
      apolitical       = nopart + dk,
      apolafterprotest = apolitical * period3,
      apolpostelection = apolitical * period2min
    )
  assign(df_name, df)  
}
#models 
for (dv in trust_vars) {
  fml <- as.formula(
    paste0(
      dv, " ~ period3 + period2min + protestday + electday + wealth + education + ",
      "ur + urafterprotest + urpostelection + ",
      "apolitical + apolafterprotest + apolpostelection | okrug"
    )
  )
  models_2[[dv]] <- feols(
    fml,
    data = get(dv),
    vcov = "hetero"
  )
}
names(models_2) <- dv_full_names
modelsummary(
  models_2,
  stars = TRUE,
  coef_map = c(
    "period3" = "Post-protest",
    "period2min" = "Post-election",
    "protestday" = "Protest Day",
    "electday" = "Election Day",
    "ur" = "United Russia",
    "urafterprotest" = "United Russia × Post-Protest",
    "urpostelection" = "United Russia × Post-Election",
    "apolitical" = "Apolitical",
    "apolafterprotest" = "Apolitical × Post-Protest",
    "apolpostelection" = "Apolitical × Post-Election"
  ),
  gof_map = c("nobs", "r.squared"),
  coef_omit = "wealth|education",
  output = "trust_models.html"
)
####
###Balance checks 
#Load clean full dataset
load("HW3.RData") 
library(gt)
moscow <- moscow %>%
  mutate(
    urafterprotest = ur * period3,
    urpostelection = ur * period2min,
    apolitical = nopart + dk,
    apolafterprotest = apolitical * period3,
    apolpostelection = apolitical * period2min
  )
#Balance in okrugs
#two-tailed t-tests
okrug_vars <- paste0("okrugdv", 1:10)
subset1 <- moscow %>%
  filter(period3 != 1, electday != 1, protestday != 1)
t_test_results_period2 <- lapply(okrug_vars, function(var) {
  t.test(subset1[[var]] ~ subset1$period1min)
})
names(t_test_results_period2) <- okrug_vars
subset2 <- moscow %>%
  filter(period2min != 1, electday != 1, protestday != 1)
t_test_results_period3 <- lapply(okrug_vars, function(var) {
  t.test(subset2[[var]] ~ subset2$period1min)
})
names(t_test_results_period3) <- okrug_vars
results_df <- data.frame(
  variable = okrug_vars,
  p_value_period2 = sapply(t_test_results_period2, function(x) x$p.value),
  p_value_period3 = sapply(t_test_results_period3, function(x) x$p.value)
)
results_df
results_df %>%
  mutate(variable = case_when(
    variable == "okrugdv1" ~ "Okrug 1",
    variable == "okrugdv2" ~ "Okrug 2",
    variable == "okrugdv3" ~ "Okrug 3",
    variable == "okrugdv4" ~ "Okrug 4",
    variable == "okrugdv5" ~ "Okrug 5",
    variable == "okrugdv6" ~ "Okrug 6",
    variable == "okrugdv7" ~ "Okrug 7",
    variable == "okrugdv8" ~ "Okrug 8",
    variable == "okrugdv9" ~ "Okrug 9",
    variable == "okrugdv10" ~ "Okrug 10",
    TRUE ~ variable
  )) %>%
  gt() %>%
  tab_header(
    title = "T-test p-values by Okrug"
  ) %>%
  cols_label(
    variable = "Okrug",
    p_value_period2 = "P-value Periods 1-2",
    p_value_period3 = "P-value Periods 1-3"
  ) %>%
  fmt_number(
    columns = vars(p_value_period2, p_value_period3),
    decimals = 5
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  )
###
#Balance in demographic confounders
indiv_vars <- c("age", "education", "male", "wealth", "permres", "nationality", "unemp")
subset_period2 <- moscow %>%
  filter(period3 != 1, electday != 1, protestday != 1)
subset_period3 <- moscow %>%
  filter(period2min != 1, electday != 1, protestday != 1)
t_test_results_period2_indiv <- lapply(indiv_vars, function(var) {
  t.test(subset_period2[[var]] ~ subset_period2$period1min)
})
names(t_test_results_period2_indiv) <- indiv_vars
t_test_results_period3_indiv <- lapply(indiv_vars, function(var) {
  t.test(subset_period3[[var]] ~ subset_period3$period1min)
})
names(t_test_results_period3_indiv) <- indiv_vars
results2_df <- data.frame(
  variable = indiv_vars,
  p_value_period2 = sapply(t_test_results_period2_indiv, function(x) x$p.value),
  p_value_period3 = sapply(t_test_results_period3_indiv, function(x) x$p.value)
)
results2_df
results2_df %>%
  mutate(variable = case_when(
    variable == "age" ~ "Age",
    variable == "education" ~ "Education",
    variable == "male" ~ "Gender",
    variable == "wealth" ~ "Wealth",
    variable == "permres" ~ "Permanent Resident",
    variable == "nationality" ~ "Nationality",
    variable == "unemp" ~ "Employment Status",
    TRUE ~ variable
  )) %>%
  gt() %>%
  tab_header(
    title = "T-test p-values for confounders "
  ) %>%
  cols_label(
    variable = "Confounder",
    p_value_period2 = "P-value Periods 1-2",
    p_value_period3 = "P-value Periods 1-3"
  ) %>%
  fmt_number(
    columns = vars(p_value_period2, p_value_period3),
    decimals = 5
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  )
##
##balance test for partisanship
party_test_vars <- c("ur","comp","ldpr","yab","pat","sr","rc","dk")  # exclude any missing vars
subset_period2 <- moscow %>% filter(period3 != 1, electday != 1, protestday != 1)
subset_period3 <- moscow %>% filter(period2min != 1, electday != 1, protestday != 1)
p_ttest <- function(x, y) {
  if (is.null(x) || all(is.na(x)) || length(unique(na.omit(x))) < 2 ||
      is.null(y) || all(is.na(y)) || length(unique(na.omit(y))) < 2) {
    return(NA)
  } else {
    return(t.test(x ~ y)$p.value)
  }
}
t_test_results_period2_party <- lapply(party_test_vars, function(var) {
  p_ttest(subset_period2[[var]], subset_period2$period1min)
})
t_test_results_period3_party <- lapply(party_test_vars, function(var) {
  p_ttest(subset_period3[[var]], subset_period3$period1min)
})
party_results_df <- data.frame(
  party = party_test_vars,
  p_value_period2 = unlist(t_test_results_period2_party),
  p_value_period3 = unlist(t_test_results_period3_party)
)
party_results_df
party_results_df %>%
  mutate(party = case_when(
    party == "ur" ~ "United Russia",
    party == "comp" ~ "Communist Party (CPRF)",
    party == "ldpr" ~ "Liberal Democrats (LDPR)",
    party == "yab" ~ "Yabloko",
    party == "pat" ~ "Patriots of Russia",
    party == "sr" ~ "Just Russia",
    party == "rc" ~ "Right Cause",
    party == "dk" ~ "Not sure",
    TRUE ~ party
  )) %>%
  gt() %>%
  tab_header(
    title = "T-test p-values for balance between parties"
  ) %>%
  cols_label(
    party = "Party",
    p_value_period2 = "P-value Periods 1-2",
    p_value_period3 = "P-value Periods 1-3"
  ) %>%
  fmt_number(
    columns = vars(p_value_period2, p_value_period3),
    decimals = 5
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  )
####
#non-response 
trust_nr_vars <- c(
  "trustgovindnr", "trustarmynr", "trustpolicenr", "trustfsbnr",
  "trustcourtnr", "trustmungovnr", "trustfedgovnr",
  "trustdumanr", "trustprocuracynr", "trustunnr"
)
subset_period2 <- moscow %>%
  filter(period3 != 1, electday != 1, protestday != 1)
subset_period3 <- moscow %>%
  filter(period2min != 1, electday != 1, protestday != 1)
t_test_results_period2_trust <- lapply(trust_nr_vars, function(var) {
  t.test(subset_period2[[var]] ~ subset_period2$period1min)
})
names(t_test_results_period2_trust) <- trust_nr_vars
t_test_results_period3_trust <- lapply(trust_nr_vars, function(var) {
  t.test(subset_period3[[var]] ~ subset_period3$period1min)
})
names(t_test_results_period3_trust) <- trust_nr_vars
trust_nr_df <- data.frame(
  variable = trust_nr_vars,
  p_value_period2 = sapply(t_test_results_period2_trust, function(x) x$p.value),
  p_value_period3 = sapply(t_test_results_period3_trust, function(x) x$p.value)
)
trust_nr_df
trust_nr_df %>%
  mutate(variable = case_when(
    variable == "trustgovindnr" ~ "Government",
    variable == "trustarmynr" ~ "Army",
    variable == "trustpolicenr" ~ "Police",
    variable == "trustfsbnr" ~ "FSB",
    variable == "trustcourtnr" ~ "Courts",
    variable == "trustmungovnr" ~ "Municipal Government",
    variable == "trustfedgovnr" ~ "Federal Government",
    variable == "trustdumanr" ~ "Duma",
    variable == "trustprocuracynr" ~ "Procuracy",
    variable == "trustunnr" ~ "United Nations",
    TRUE ~ variable
  )) %>%
  gt() %>%
  tab_header(
    title = "T-test p-values for non-response randomness"
  ) %>%
  cols_label(
    variable = "Institution",
    p_value_period2 = "P-value Periods 1-2",
    p_value_period3 = "P-value Periods 1-3"
  ) %>%
  fmt_number(
    columns = vars(p_value_period2, p_value_period3),
    decimals = 5
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels(everything())
  )
####
#estimating okrug 1 separately
moscow_okrug1 <- moscow %>% 
  filter(okrug == 1)
moscow_other_okrugs <- moscow %>% 
  filter(okrug != 1)
okrug1_model <- feols(as.formula(paste("trustgovind", "~ period3 + period2min + protestday + electday + wealth + education")), 
                      data = moscow_okrug1, vcov = "hetero")
okrug2_model <- feols(as.formula(paste("trustgovind", "~ period3 + period2min + protestday + electday + wealth + education | okrug")), 
                      data = moscow_other_okrugs, vcov = "hetero")
modelsummary(
  list("Okrug 1" = okrug1_model,
       "Other Okrugs" = okrug2_model),
  stars = TRUE,
  coef_map = c(
    "period3" = "Post-protest",
    "period2min" = "Post-election",
    "protestday" = "Protest Day",
    "electday" = "Election Day",
    "wealth" = "Wealth",
    "education" = "Education"
  ),
  gof_map = c("nobs", "r.squared")
)
okrug1_model2 <- feols(as.formula(paste("trustgovind ~ period3 + period2min + protestday + electday + wealth + education +",
                                        "ur + urafterprotest + urpostelection + apolitical + apolafterprotest + apolpostelection")),
                       data = moscow_okrug1, vcov = "hetero")
okrug2_model2 <- feols(as.formula(paste("trustgovind ~ period3 + period2min + protestday + electday + wealth + education +",
                                        "ur + urafterprotest + urpostelection + apolitical + apolafterprotest + apolpostelection | okrug")),
                       data = moscow_other_okrugs, vcov = "hetero")
modelsummary(
  list("Okrug 1" = okrug1_model2,
       "Other Okrugs" = okrug2_model2),
  stars = TRUE,
  coef_map = c(
    "period3" = "Post-protest",
    "period2min" = "Post-election",
    "protestday" = "Protest Day",
    "electday" = "Election Day",
    "ur" = "United Russia",
    "urafterprotest" = "United Russia × Post-Protest",
    "urpostelection" = "United Russia × Post-Election",
    "apolitical" = "Apolitical",
    "apolafterprotest" = "Apolitical × Post-Protest",
    "apolpostelection" = "Apolitical × Post-Election"
  ),
  gof_map = c("nobs", "r.squared"),
  coef_omit = "wealth|education",
  output = "byokrug2.html"
)
####
#matching 
#
trust_vars <- c(
  "trustgovind", "trustarmy", "trustpolice", "trustfsb", "trustcourt",
  "trustmungov", "trustfedgov", "trustduma", "trustprocuracy", "trustun"
)
library(MatchIt)
covariates <- c("wealth", "education", "okrug", "age", "male", "nationality", "unemp", "permres", "ur")
psm_lm <- function(treatment, outcome, covs, data) {
  ps_formula <- as.formula(paste(treatment, "~", paste(covs, collapse = " + ")))
  psm <- matchit(ps_formula, data = data, method = "nearest", distance = "logit", replace = FALSE)
  matched_data <- match.data(psm)
  model <- lm(as.formula(paste(outcome, "~", treatment)), data = matched_data)
  return(model)
}
models_period2 <- psm_lm("period2min", "trustgovind", covariates, moscow)
models_period3 <- psm_lm("period3", "trustgovind", covariates, moscow)
models_list <- list(
  "Post-election" = models_period2,
  "Post-protest" = models_period3
)
modelsummary(
  models_list,
  stars = TRUE,  
  coef_map = c(
    "period2min" = "Post-election",
    "period3" = "Post-protest"
  ),
  gof_map = c("nobs", "r.squared")
)
###
#IPW for non-response 
compute_ipw <- function(dv, data) {
  df <- data %>% mutate(
    obs = ifelse(!is.na(.data[[dv]]), 1, 0),
    okrug = factor(okrug),
    male = factor(male),
    nationality = factor(nationality)
  )
  ps_model <- glm(
    obs ~ period3 + period2min + protestday + electday + wealth + education +
      age + male + ur + unemp + nationality + permres + okrug,
    data = df,
    family = binomial
  )
  p_obs <- predict(ps_model, type = "response")
  weights <- ifelse(!is.na(df[[dv]]), 1 / p_obs, 0)
  return(weights)
}
w <- compute_ipw("trustgovind", moscow)
model_weighted_trustgovind <- feols(
  trustgovind ~ period3 + period2min + protestday + electday + wealth + education | okrug,
  data = moscow,
  weights = w,
  vcov = "hetero"
)
model_weighted_interactions <- feols(
  as.formula(paste(
    "trustgovind ~ period3 + period2min + protestday + electday + wealth + education +",
    "ur + urafterprotest + urpostelection + apolitical + apolafterprotest + apolpostelection | okrug"
  )),
  data = moscow,
  weights = w,
  vcov = "hetero"
)
coef_keep <- c(
  "period2min", "period3",
  "ur", "urafterprotest", "urpostelection",
  "apolitical", "apolafterprotest", "apolpostelection"
)
coef_labels <- c(
  "period2min" = "Post-election",
  "period3" = "Post-protest",
  "ur" = "United Russia",
  "urafterprotest" = "UR × Post-Protest",
  "urpostelection" = "UR × Post-Election",
  "apolitical" = "Apolitical",
  "apolafterprotest" = "Apolitical × Post-Protest",
  "apolpostelection" = "Apolitical × Post-Election"
)
models_list <- list(
  "Weighted FE (Main)" = model_weighted_trustgovind,
  "Weighted FE (Interactions)" = model_weighted_interactions
)
modelsummary(
  models_list,
  stars = TRUE,
  coef_map = coef_labels,
  coef_omit = paste0("^((?!", paste(coef_keep, collapse="|"), ").)*$"), 
  gof_map = c("nobs", "r.squared"),
  output = "ipw.html"
)
####plot 
vars_to_plot <- c(
  "period2min", "period3", "electday", 
  "protestday",  "ur", "urafterprotest", "urpostelection",
  "apolitical", "apolafterprotest", "apolpostelection"
)
coef_data <- data.frame(
  term = names(coef(model_weighted_interactions)),
  estimate = coef(model_weighted_interactions),
  se = sqrt(diag(vcov(model_weighted_interactions))),
  model = "Weighted FE (Interactions)"
) %>%
  filter(term %in% vars_to_plot) %>%
  mutate(
    lower = estimate - 1.96 * se,
    upper = estimate + 1.96 * se
  )
coef_labels <- c(
  "period2min" = "Post-election",
  "period3" = "Post-protest",
  "electday" = "Election Day",
  "protestday" = "Protest Day",
  "ur" = "United Russia",
  "urafterprotest" = "UR × Post-Protest",
  "urpostelection" = "UR × Post-Election",
  "apolitical" = "Apolitical",
  "apolafterprotest" = "Apolitical × Post-Protest",
  "apolpostelection" = "Apolitical × Post-Election"
)
coef_data$term <- coef_labels[coef_data$term]
ggplot(coef_data, aes(x = estimate, y = term)) +
  geom_point(size = 3, color = "#1f77b4") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2, color = "#1f77b4") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Coefficient estimate (95% CI)",
    y = NULL,
    title = "Trust in gov't model with IPW for non-response"
  ) +
  theme_minimal(base_size = 14)
