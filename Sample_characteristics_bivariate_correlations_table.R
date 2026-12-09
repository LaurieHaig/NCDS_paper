library(dplyr)
library(stringr)
library(tidyr)
library(gtsummary)
library(flextable)
library(officer)
library(mice)
library(purrr)


# You must have these in your environment:
# - tbl        : gtsummary::tbl_summary() output from your descriptives script
# - res_pretty : bivariate results from your MI script (predictor, term, estimate, CI, p)
# - term_labels: named character vector mapping model terms -> nice labels

#Load files we need
#Table 1 sample characteristics
#dat
#dim(dat)
#Table 1 for imputation

#Load imputed data from imputation output
imp<- readRDS("imp_mids.rds")
glimpse(imp)
dat_imp1 <- complete(imp, 1)

tbl <- dat_imp1 |>
  tbl_summary(
    by = NULL,  # or a grouping variable if you want stratified descriptives
    include = c(
      final_pred_auto,
      n492_rec, n526_rec, n540_rec,
      n502_rec, n503_rec, n553_rec,
      n537_rec, n504_rec, n500_rec,
      n501_rec, n494, n622, ABNORM_rec,
      n0region_rec
    ),
    label = list(
      final_pred_auto ~ "Schizophrenia PGI"
    ),
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = all_continuous() ~ 2
  )

#table(dat$n526_rec, useNA = "ifany")

# one completed imputation
table(mice::complete(imp, 1)$n526_rec, useNA = "ifany")

# how many NAs after imputation?
colSums(is.na(mice::complete(imp, 1)))


#Bivariate models 
library(mice)
library(dplyr)
library(purrr)

# helper: backtick variable names safely
bt <- function(x) paste0("`", x, "`")

run_bivar_mi_lm <- function(imp, outcome_var, predictors, conf.level = 0.95) {
  stopifnot(inherits(imp, "mids"))
  stopifnot(outcome_var %in% names(imp$data))
  
  predictors <- intersect(predictors, names(imp$data))
  
  map_dfr(predictors, function(x) {
    
    # build formula: scale(outcome) ~ predictor
    f <- as.formula(paste0("scale(", bt(outcome_var), ") ~ ", bt(x)))
    
    # IMPORTANT: set formula environment inside with.mids()
    fit <- with(
      data = imp,
      expr = {
        f2 <- f
        environment(f2) <- environment()
        lm(f2)
      }
    )
    
    pooled <- pool(fit)
    
    summary(pooled, conf.int = TRUE, conf.level = conf.level) |>
      as.data.frame() |>
      filter(term != "(Intercept)") |>
      mutate(predictor = x)
  })
}

preds <- c(
  "n492_rec", "n526_rec", "n540_rec",
  "n502_rec", "n503_rec", "n553_rec", "n537_rec",
  "n504_rec", "n500_rec", "n501_rec", "n494",
  "ABNORM_rec", "n0region_rec", "n622"
)

res <- run_bivar_mi_lm(
  imp = imp,
  outcome_var = "final_pred_auto",
  predictors = preds
)

# format
res_pretty <- res |>
  mutate(
    estimate = round(estimate, 3),
    conf.low  = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    CI = paste0("[", conf.low, ", ", conf.high, "]"),
    p = ifelse(p.value < 0.001, "<0.001", sprintf("%.3f", p.value))
  ) |>
  select(predictor, term, estimate, CI, p)

#print(res_pretty, n = 50)

term_labels <- c(
  # Smoking
  "n502_rec" = "Maternal Smoking prior to pregnancy",
  "n503_rec" = "Maternal smoking during pregnancy",
  
  # Social class
  "n526_rec2-Social_class_II"  = "Mother's Father Social class II (vs I)",
  "n526_rec3-Social_class_III" = "Mother's Father Social class III (vs I)",
  "n526_rec4-Social_class_IV"  = "Mother's Father Social class IV (vs I)",
  "n526_rec5-Social_class_V"   = "Mother's Father Social class V (vs I)",
  "n526_rec6-Other"   = "Mother's Father Social class Other (vs I)",
  "n526_rec7-No_father"   = "No father (vs I)",
  
  "n492_rec2-Social_class_II"  = "Husband Social class II (vs I)",
  "n492_rec3-Social_class_III" = "Husband Social class III (vs I)",
  "n492_rec4-Social_class_IV"  = "Husband Social class IV (vs I)",
  "n492_rec5-Social_class_V"   = "Husband Social class V (vs I)",
  "n492_rec6-Other"   = "Husband Social class Other (vs I)",
  "n492_rec7-No_husband"   = "No Husband (vs I)",
  
  "n540_rec2-Social_class_II"  = "Mother Social class II (vs I)",
  "n540_rec3-Social_class_III" = "Mother Social class III (vs I)",
  "n540_rec4-Social_class_IV"  = "Mother Social class IV (vs I)",
  "n540_rec5-Social_class_V"   = "Mother Social class V (vs I)",
  "n540_rec6-No_job"   = "Mother no job (vs I)",
  
  
  # Education / household
  "n553_rec" = "Mother age",
  "n494" = "Husband age",
  "n537_rec1-Did_not_stay_past_leaving_age" = "Mother did not stay past school leaving age (vs did)",
  "n501_rec" = "Total antenatal visits",
  "n500_rec" = "Week of first antenatal visit",
  "n504_rec" = "Parity",
  "n622" = "Child sex",
  
  
  # Region / clinical
  "n0region_recMidlands" = "Region of birth - Midlands",
  "n0region_recScotland" = "Region of birth - Scotland",
  "n0region_recWales" = "Region of birth - Wales",
  "n0region_recSouth East" = "Region of birth - South East",
  "n0region_recNorth West" = "Region of birth - North West",
  "n0region_recNorth Midlands" = "Region of birth - North Midlands",
  "n0region_recE&W Riding" = "Region of birth - E&W Riding",
  "n0region_recEast" = "Region of birth - East",
  "n0region_recSouth West" = "Region of birth - South West",
  "n0region_recNorth" = "Region of birth - North",
  "ABNORM_rec1-Yes_infec_during_preg"   = "Maternal infection during pregnancy",
  
  # Genetic PCs
  "scale(PC1)" = "PC1 (ancestry)",
  "scale(PC2)" = "PC2 (ancestry)",
  "scale(PC3)" = "PC3 (ancestry)",
  "scale(PC4)" = "PC4 (ancestry)",
  "scale(PC5)" = "PC5 (ancestry)",
  "scale(PC6)" = "PC6 (ancestry)",
  "scale(PC7)" = "PC7 (ancestry)",
  "scale(PC8)" = "PC8 (ancestry)",
  "scale(PC9)" = "PC9 (ancestry)",
  "scale(PC10)" = "PC10 (ancestry)",
  "scale(PC11)" = "PC11 (ancestry)",
  "scale(PC12)" = "PC12 (ancestry)",
  "scale(PC13)" = "PC13 (ancestry)",
  "scale(PC14)" = "PC14 (ancestry)",
  "scale(PC15)" = "PC15 (ancestry)",
  "scale(PC16)" = "PC16 (ancestry)",
  "scale(PC17)" = "PC17 (ancestry)",
  "scale(PC18)" = "PC18 (ancestry)",
  "scale(PC19)" = "PC19 (ancestry)",
  "scale(PC20)" = "PC20 (ancestry)"
)

# -----------------------------
# 1) Descriptives -> joinable df
# -----------------------------
#predictor_map <- c("n0region_rec" = "n0_region_new")
desc_df <- tbl$table_body %>%
  # keep only rows that have displayed stats
  filter(!is.na(stat_0)) %>%
  transmute(
    predictor = variable,   # internal variable name, e.g. n526_rec
    row_type,               # "label" or "level"
    level_raw = if_else(row_type == "level", label, NA_character_),
    descriptives = stat_0
  )


# -----------------------------
# 2) Bivariate results -> join keys + nice contrast labels
# -----------------------------
biv_df <- res_pretty %>%
  transmute(
    predictor,
    term,
    # for factors, term is like "n526_rec2-Social_class_II"
    # so remove the predictor prefix to get the raw level name matching tbl_summary levels
    level_raw = if_else(
      term == predictor,
      NA_character_,
      str_remove(term, paste0("^", str_replace_all(predictor, "([\\W])", "\\\\\\1")))
    ),
    biv_beta = estimate,
    biv_CI   = CI,
    biv_p    = p,
    contrast_label = case_when(
      term %in% names(term_labels) ~ unname(term_labels[term]),
      TRUE ~ term
    )
  )

# Clean up level strings so they match tbl_summary output
biv_df <- biv_df %>%
  mutate(
    level_raw = if_else(is.na(level_raw), level_raw, stringr::str_squish(level_raw))
  )

# -----------------------------
# 3) Join: categorical (predictor + level), and continuous (predictor only)
# -----------------------------
# a) Categorical levels
combined_cat <- desc_df %>%
  filter(!is.na(level_raw)) %>%
  left_join(
    biv_df %>% filter(!is.na(level_raw)),
    by = c("predictor", "level_raw")
  )

# b) Continuous/binary (no level)
combined_cont <- desc_df %>%
  filter(is.na(level_raw)) %>%
  left_join(
    biv_df %>% filter(is.na(level_raw)) %>%
      distinct(predictor, biv_beta, biv_CI, biv_p, contrast_label),
    by = "predictor"
  )

combined_desc_plus_biv <- bind_rows(combined_cont, combined_cat)
 # arrange(predictor, is.na(level_raw), level_raw)

# -----------------------------
# 4) Optional: add a pretty predictor label column (from your mapping if available)
#    (uses the term_labels entries where the name is exactly the predictor)
# -----------------------------
var_labels <- term_labels[names(term_labels) %in% unique(combined_desc_plus_biv$predictor)]

combined_desc_plus_biv <- combined_desc_plus_biv %>%
  mutate(
    predictor_label = if_else(
      predictor %in% names(var_labels),
      unname(var_labels[predictor]),
      predictor
    )
  ) %>%
  relocate(predictor_label, .before = predictor)

combined_desc_plus_biv_narrow <- combined_desc_plus_biv %>%
  mutate(
    `Bivariate β (95% CI)` =
      ifelse(
        is.na(biv_beta),
        "",
        paste0(
          formatC(biv_beta, digits = 3, format = "f"),
          " ",
          biv_CI
        )
      )
  ) %>%
  select(
    predictor,
    level_raw,
    descriptives,
    `Bivariate β (95% CI)`,
    biv_p
  )


# -----------------------------
# 5) Export CSV
# -----------------------------
write.csv(
  combined_desc_plus_biv,
  "",
  row.names = FALSE
)

# -----------------------------
# 6) Export Word table
# -----------------------------
ft <- flextable(combined_desc_plus_biv_narrow) %>%
  set_header_labels(
    predictor    = "Predictor",
    level_raw    = "Level",
    descriptives = "Sample characteristics",
    biv_p        = "p-value"
  ) %>%
  autofit() %>%
  theme_booktabs() %>%
  align(align = "center", part = "all") %>%
  align(j = 1:2, align = "left", part = "body") %>%
  fontsize(size = 11)

doc <- read_docx() %>%
  body_add_par(
    "Table X. Sample characteristics and bivariate associations with SCZ PGI",
    style = "heading 2"
  ) %>%
  body_add_flextable(ft)

print(
  doc,
  target = ""
)

# unique(desc_df$predictor)
# unique(biv_df$predictor)
# "n0_region_new" %in% names(imp$data)

#------Redo for pooled across imputations because the above is just for the first imputation------------

imp_long <- complete(imp, action = "long", include = FALSE)

#Pool continuous variables
pool_continuous <- function(data, vars) {
  map_dfr(vars, function(v) {
    per_imp <- data %>%
      group_by(.imp) %>%
      summarise(
        n = sum(!is.na(.data[[v]])),
        mean = mean(.data[[v]], na.rm = TRUE),
        var = var(.data[[v]], na.rm = TRUE),
        .groups = "drop"
      )
    
    m <- nrow(per_imp)
    
    # pooled mean
    qbar <- mean(per_imp$mean)
    
    # within-imputation variance of the mean
    ubar <- mean(per_imp$var / per_imp$n)
    
    # between-imputation variance of the mean
    b <- var(per_imp$mean)
    
    # total variance of pooled mean (Rubin)
    t_var <- ubar + (1 + 1/m) * b
    se <- sqrt(t_var)
    
    # pooled SD for descriptive display
    # average within-imputation variance + between-imputation variance
    pooled_sd <- sqrt(mean(per_imp$var) + b)
    
    tibble(
      variable = v,
      summary = sprintf("%.2f (%.2f)", qbar, pooled_sd),
      mean = qbar,
      sd = pooled_sd,
      se_mean = se
    )
  })
}

cont_vars <- c("final_pred_auto", "n494", "n502_rec", "n503_rec", "n553_rec",
               "n504_rec", "n500_rec", "n501_rec")
cont_table <- pool_continuous(imp_long, cont_vars)
cont_table


#Pool categorical variables

pool_categorical <- function(data, vars) {
  map_dfr(vars, function(v) {
    per_imp <- data %>%
      group_by(.imp, level = .data[[v]]) %>%
      summarise(n = n(), .groups = "drop_last") %>%
      mutate(p = n / sum(n)) %>%
      ungroup()
    
    per_imp %>%
      group_by(level) %>%
      summarise(
        pooled_p = mean(p, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        variable = v,
        summary = sprintf("%.1f%%", 100 * pooled_p)
      ) %>%
      select(variable, level, summary, pooled_p)
  })
}

cat_vars <- c("n622", "n492_rec", "n526_rec", "n540_rec", "n537_rec", "ABNORM_rec", "n0region_rec")
cat_table <- pool_categorical(imp_long, cat_vars)
cat_table

#Combine into a table 1

table1 <- bind_rows(
  cont_table %>%
    mutate(level = NA_character_) %>%
    select(variable, level, summary),
  cat_table %>%
    select(variable, level, summary)
)

table1

#Make into joinable df
# desc_df_comb <- table1$table_body %>%
#   # keep only rows that have displayed stats
#   filter(!is.na(stat_0)) %>%
#   transmute(
#     predictor = variable,   # internal variable name, e.g. n526_rec
#     row_type,               # "label" or "level"
#     level_raw = if_else(row_type == "level", label, NA_character_),
#     descriptives = stat_0
#   )

desc_cont <- pool_continuous(imp_long, cont_vars)
desc_cat  <- pool_categorical(imp_long, cat_vars)

desc_tbl <- bind_rows(desc_cont, desc_cat)

desc_tbl <- desc_tbl %>%
  rename(
    predictor = variable,
    desc = summary
  ) %>%
  mutate(
    label = ifelse(
      predictor %in% names(term_labels),
      term_labels[predictor],
      predictor
    )
  )

#Pooled bivariate models 

library(mice)
library(dplyr)
library(purrr)
library(broom)
library(tibble)

run_bivar_mi <- function(imp, outcome, predictors, labels = NULL) {
  
  imputed_list <- mice::complete(imp, action = "all")
  m <- length(imputed_list)
  
  purrr::map_dfr(predictors, function(x) {
    
    f <- reformulate(x, response = outcome)
    
    # fit model in each imputed dataset
    fit_list <- lapply(imputed_list, function(dat) {
      fit <- lm(f, data = dat)
      broom::tidy(fit)
    })
    
    # combine coefficient tables across imputations
    coef_long <- bind_rows(fit_list, .id = ".imp") %>%
      filter(term != "(Intercept)")
    
    # pool term-by-term using Rubin's rules
    pooled_terms <- coef_long %>%
      group_by(term) %>%
      summarise(
        qbar = mean(estimate),              # pooled estimate
        ubar = mean(std.error^2),           # within-imputation variance
        b = var(estimate),                  # between-imputation variance
        .groups = "drop"
      ) %>%
      mutate(
        b = ifelse(is.na(b), 0, b),
        t = ubar + (1 + 1/m) * b,
        se = sqrt(t),
        df = ifelse(
          b == 0,
          999999,
          (m - 1) * (1 + ubar / ((1 + 1/m) * b))^2
        ),
        statistic = qbar / se,
        p.value = 2 * pt(abs(statistic), df = df, lower.tail = FALSE),
        conf.low = qbar - qt(0.975, df = df) * se,
        conf.high = qbar + qt(0.975, df = df) * se
      ) %>%
      mutate(
        predictor = x,
        level = case_when(
          term == predictor ~ NA_character_,
          grepl(paste0("^", predictor), term) ~ sub(paste0("^", predictor), "", term),
          TRUE ~ term
        ),
        label = if (!is.null(labels) && x %in% names(labels)) labels[[x]] else x,
        estimate_ci_p = sprintf(
          "%.3f (%.3f, %.3f), p=%.3f",
          qbar, conf.low, conf.high, p.value
        )
      ) %>%
      select(predictor, label, level, estimate_ci_p,
             estimate = qbar, conf.low, conf.high, p.value)
    
    pooled_terms
  })
}

preds <- c(
  "n492_rec", "n526_rec", "n540_rec",
  "n502_rec", "n503_rec", "n553_rec", "n537_rec",
  "n504_rec", "n500_rec", "n501_rec", "n494",
  "ABNORM_rec", "n0region_rec", "n622"
)


biv_mi_tbl <- run_bivar_mi(
  imp = imp,
  outcome = "final_pred_auto",
  predictors = preds,
  labels = var_labels
)


# ---- Table 1: labels, order, reference levels ----
var_header <- c(
  final_pred_auto = "Schizophrenia PGI (mean, SD)",
  n622         = "Child sex",
  n492_rec     = "Social class mother's husband",
  n526_rec     = "Social class mother's father",
  n540_rec     = "Mother's paid job during pregnancy",
  n502_rec     = "Maternal smoking prior to pregnancy",
  n503_rec     = "Maternal smoking during pregnancy",
  n553_rec     = "Maternal age at last birthday",
  n537_rec     = "Was mother at school past leaving age?",
  n504_rec     = "Parity",
  n500_rec     = "Week of first antenatal visit",
  n501_rec     = "Total antenatal visits",
  ABNORM_rec   = "Maternal infection during pregnancy",
  n494         = "Husband's age in years",
  n0region_rec = "Region of birth"
)
var_order <- names(var_header)   # row order = order above

clean_level <- function(pred, lvl) {
  out <- lvl |>
    str_remove("^\\d+-") |>                 # "2-Social_class_II" -> "Social_class_II"
    str_replace_all("_", " ") |>
    str_replace("infec ", "infection ") |>
    str_replace("during preg$", "during pregnancy")
  out <- case_when(
    pred == "n622" & lvl == "1" ~ "Male",     # check this coding
    pred == "n622" & lvl == "2" ~ "Female",
    lvl == "E&W Riding" ~ "East & West Riding",
    lvl == "South East" ~ "Southeast including London",
    TRUE ~ out
  )
  str_squish(out)
}

tbl1 <- desc_tbl %>%
  mutate(level = as.character(level)) %>%
  select(predictor, level, desc) %>%
  full_join(
    biv_mi_tbl %>% mutate(level = as.character(level)) %>%
      select(predictor, level, estimate, estimate_ci_p),
    by = c("predictor", "level")
  ) %>%
  filter(predictor %in% var_order) %>%
  mutate(
    is_ref        = !is.na(level) & is.na(estimate),  # level with no coefficient = reference
    level_lab     = clean_level(predictor, level),
    level_lab     = if_else(is_ref, paste0(level_lab, " (ref)"), level_lab),
    estimate_ci_p = coalesce(estimate_ci_p, "")
  ) %>%
  arrange(match(predictor, var_order), !is_ref)        # reference level first

# sanity check: one reference level per categorical variable (7)
stopifnot(sum(tbl1$is_ref) == length(cat_vars))

table1_out <- map_dfr(var_order, function(v) {
  rows <- filter(tbl1, predictor == v)
  if (all(is.na(rows$level))) {
    tibble(display = var_header[[v]], desc = rows$desc,
           estimate_ci_p = rows$estimate_ci_p, indent = FALSE)
  } else {
    bind_rows(
      tibble(display = var_header[[v]], desc = "", estimate_ci_p = "", indent = FALSE),
      tibble(display = rows$level_lab, desc = rows$desc,
             estimate_ci_p = rows$estimate_ci_p, indent = TRUE)
    )
  }
})

ft <- flextable(table1_out, col_keys = c("display", "desc", "estimate_ci_p")) %>%
  set_header_labels(display = "Predictor", desc = "n (%)",
                    estimate_ci_p = "Bivariate β (95% CI), p-value") %>%
  theme_booktabs() %>%
  padding(i = which(table1_out$indent), j = "display",
          padding.left = 20, part = "body") %>%
  align(j = 1, align = "left", part = "all") %>%
  align(j = 2:3, align = "center", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  autofit()

read_docx() %>%
  body_add_par("Table 1. Sample characteristics and bivariate associations with schizophrenia PGI") %>%
  body_add_flextable(ft) %>%
  print(target = "Table1_formatted_MI.docx")
