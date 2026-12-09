library(tidyverse)
library(mice)
library(dplyr)
library(stringr)
library(forcats)
library(ggplot2)
library(tidytext)
#Load imputed data from imputation output
imp<- readRDS("imp_mids.rds")
glimpse(imp)
summary(imp)

#Rerun regression
fit <- with(
  imp,
  lm(scale(final_pred_auto) ~ n492_rec + n526_rec + n540_rec + n502_rec + n503_rec + n553_rec +
       n537_rec + n504_rec + n500_rec + n501_rec + ABNORM_rec + n494+ n0region_rec +n622+
       scale(PC1)+scale(PC2)+scale(PC3)+scale(PC4)+scale(PC5)+scale(PC6)+scale(PC7)+scale(PC8)+scale(PC9)+scale(PC10)+scale(PC11)+
       scale(PC12)+scale(PC13)+scale(PC14)+scale(PC15)+scale(PC16)+scale(PC17)+scale(PC18)+scale(PC19)+scale(PC20)
  )
)

pooled <- pool(fit)
sum_pooled <- summary(pooled, conf.int=TRUE)
pooled$pooled$fmi

#Checking names for troubleshooting, works if mice loaded
names(imp$data)
names(sum_pooled)


#Export table -----

#Longer version

library(broom)
library(dplyr)

tab <- sum_pooled %>%
  as.data.frame() %>%
  select(
    term,
    estimate,
    conf.low,
    conf.high,
    std.error,
    df,
    statistic,
    p.value
  )
#Save as csv table
tab_pretty <- tab %>%
  mutate(
    estimate = round(estimate, 3),
    SE=round(std.error, 3),
    conf.low = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    `95% CI` = paste0("[", conf.low, ", ", conf.high, "]"),
    p.value = signif(p.value, 3),
    p.value = round(p.value, 3)
  ) %>%
  select(term, estimate, SE, `95% CI`, p.value)

write.csv(
  tab_pretty,
  file.path(""),
  row.names = FALSE
)

#Save for word
library(flextable)
library(officer)
ft <- flextable(tab_pretty) %>%
  set_header_labels(
    term = "Predictor",
    estimate = "β",
    `95% CI` = "95% CI",
    p.value = "p-value",
    conf.low="Lower 95% CI",
    conf.high="Upper 95% CI",
    std.error="SE"
  ) %>%
  autofit() %>%
  theme_booktabs() %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "body") %>%
  fontsize(size = 11, part = "all")


#Export to word
doc <- read_docx() %>%
  body_add_par("Table X. Association between predictors and outcome", style = "heading 2") %>%
  body_add_flextable(ft) %>%
  body_add_par("Values are pooled estimates from multiple imputation; CI = confidence interval.",
               style = "Normal")

print(doc, target = file.path(""))


tab$FMI <- round(pooled$pooled$fmi, 3)


#Bivariate models -------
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
  "ABNORM_rec", "n0region", "n622"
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

write.csv(
  res_pretty,
  file = "",
  row.names = FALSE
)

library(officer)
library(flextable)

library(flextable)
library(officer)
ft1 <- flextable(res_pretty) %>%
  set_header_labels(
    term = "Level",
    estimate = "β",
    `95% CI` = "95% CI",
    p.value = "p-value",
    conf.low="Lower 95% CI",
    conf.high="Upper 95% CI",
    std.error="SE"
  ) %>%
  autofit() %>%
  theme_booktabs() %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "body") %>%
  fontsize(size = 11, part = "all")

doc1 <- read_docx() %>%
  body_add_par("Table X. Bivariate model results", style = "heading 2") %>%
  body_add_flextable(ft1) %>%
  body_add_par("Values are pooled estimates from multiple imputation; CI = confidence interval.",
               style = "Normal")

print(doc1, target = file.path(""))


library(dplyr)
library(ggplot2)
library(forcats)
library(stringr)


# ---- build plotting dataframe from your existing objects ----
#Rename variables for better readability
term_labels <- c(
  # Smoking
  "n502_rec" = "Maternal Smoking prior to pregnancy",
  "n503_rec" = "Maternal smoking during pregnancy",
  
  # Social class
  "n526_rec2-Social_class_II"  = "Mother's Father Social class II",
  "n526_rec3-Social_class_III" = "Mother's Father Social class III",
  "n526_rec4-Social_class_IV"  = "Mother's Father Social class IV",
  "n526_rec5-Social_class_V"   = "Mother's Father Social class V",
  "n526_rec6-Other"   = "Mother's Father Social class Other",
  "n526_rec7-No_father"   = "No father",
  
  "n492_rec2-Social_class_II"  = "Husband Social class II",
  "n492_rec3-Social_class_III" = "Husband Social class III",
  "n492_rec4-Social_class_IV"  = "Husband Social class IV",
  "n492_rec5-Social_class_V"   = "Husband Social class V",
  "n492_rec6-Other"   = "Husband Social class Other",
  "n492_rec7-No_husband"   = "No Husband",
  
  "n540_rec2-Social_class_II"  = "Mum's paid job Social class II",
  "n540_rec3-Social_class_III" = "Mum's paid job class III",
  "n540_rec4-Social_class_IV"  = "Mum's paid job Social class IV",
  "n540_rec5-Social_class_V"   = "Mum's paid job Social class V",
  "n540_rec6-No_job"   = "Mother no job",
  
  
  # Education / household
  "n553_rec" = "Mother age",
  "n494" = "Husband age",
  "n537_rec1-Did_not_stay_past_leaving_age" = "Mother did not stay past school leaving age (vs did)",
  "n501_rec" = "Total antenatal visits",
  "n500_rec" = "Week of first antenatal visit",
  "n504_rec" = "Parity",
  "n6222" = "Child sex",
  
  
  # Region / clinical
  "n0region_recMidlands" = "Region of birth - Midlands",
  "n0region_recScotland" = "Region of birth - Scotland",
  "n0region_recWales" = "Region of birth - Wales",
  "n0region_recSouth" = "Region of birth - South",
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


ref_rows <- tibble(
  term = c(
    "n526_rec1-Social_class_I",
    "n492_rec1-Social_class_I",
    "n540_rec1-Social_class_I",
    "n0region_recSouth East"
  ),
  term_label = c(
   "Mother's Father Social class I (ref)",
   "Husband Social class I (ref)",
    "Mum's paid job Social class I (ref)",
    "Region of birth - South East (ref)"
  ),
  estimate=0, 
  conf.low=0,
  conf.high=0,
  p.value=NA_real_,
  sig=NA,
  is_pc=FALSE,
  is_ref=TRUE
)

plot_df2 <- sum_pooled %>%
  tibble::as_tibble() %>%
  mutate(term = as.character(term)) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    is_pc = str_detect(term, "^scale\\(PC\\d+\\)$"),
    is_ref = FALSE,
    term_label = case_when(
      is_pc ~ str_replace(term, "^scale\\(PC(\\d+)\\)$", "PC\\1 (ancestry)"),
      term %in% names(term_labels) ~ unname(term_labels[term]),
      TRUE ~ term
    ),
    sig = p.value < 0.05
  ) %>%
  bind_rows(ref_rows)

plot_df2 <- plot_df2 %>%
  mutate(
    domain = case_when(
      is_pc ~ "PCs",
      str_detect(term, "^n526_rec") ~ "Social class (mother's father)",
      str_detect(term, "^n492_rec") ~ "Social class (husband)",
      str_detect(term, "^n540_rec") ~ "Social class (mother)",
      term %in% c("n502_rec", "n503_rec") ~ "Smoking",
      term %in% c("n500_rec", "n501_rec", "n504_rec") ~ "Antenatal care & parity",
      term %in% c("n553_rec", "n494", "n6222", "n537_rec1-Did_not_stay_past_leaving_age") ~ "Parental demographics & child sex",
      str_detect(term, "^n0region_") ~ "Region of birth",
      str_detect(term, "^ABNORM_rec") ~ "Pregnancy infection",
      TRUE ~ "Other"
    ),
    domain_order = case_when(
      domain == "PCs" ~ 0L,
      str_detect(domain, "^Social class") ~ 1L,
      domain == "Smoking" ~ 2L,
      domain == "Parental demographics & child sex" ~ 3L,
      domain == "Antenatal care & parity" ~ 4L,
      domain == "Pregnancy infection" ~ 5L,
      domain == "Region of birth" ~ 6L,
      domain == "Other" ~ 7L,
      TRUE ~ 99L
    ),
    block_order = case_when(
      str_detect(term, "^n492_rec") ~ 1L,   # husband
      str_detect(term, "^n526_rec") ~ 2L,   # mother's father
      str_detect(term, "^n540_rec") ~ 3L,   # mother's paid job
      term == "n502_rec" ~ 4L,
      term == "n503_rec" ~ 5L,
      term == "n553_rec" ~ 6L,
      term == "n494" ~ 7L,
      term == "n537_rec1-Did_not_stay_past_leaving_age" ~ 8L,
      term == "n500_rec" ~ 9L,
      term == "n501_rec" ~ 10L,
      term == "n504_rec" ~ 11L,
      term == "n6222" ~ 12L,
      str_detect(term, "^ABNORM_rec") ~ 13L,
      str_detect(term, "^n0region_") ~ 14L,
      is_pc ~ 15L,
      TRUE ~ 99L
    )
  )

# build ordered plot data block-by-block
plot_df2_main <- plot_df2 %>%
  filter(!is_pc) %>%
  arrange(block_order) %>%
  group_split(block_order, .keep = TRUE) %>%
  purrr::map_dfr(~ .x %>% arrange(desc(is_ref), estimate))
plot_df2_main <- plot_df2_main %>%
  mutate(y_pos = rev(seq_len(n())))

plot_df2_pc <- plot_df2 %>%
  filter(is_pc) %>%
  arrange(estimate) %>%
  mutate(term_label_ord = factor(term_label, levels = rev(unique(term_label))))


#Create specific y positions within each facet to have references at top of each block
plot_facet <- bind_rows(plot_df2_main, plot_df2_pc) %>%
  mutate(
    facet_group = if_else(is_pc, "Genetic principal components", "Main predictors"),
    domain_plot = if_else(is_pc, "PCs", as.character(domain))
  ) %>%
  group_by(facet_group) %>%
  mutate(
    y_id = paste0(facet_group, "__", sprintf("%03d", row_number()))
  ) %>%
  ungroup() %>%
  mutate(
    y_id = factor(y_id, levels = rev(unique(y_id)))
  )
#Create y-axis label lookup
y_labels <- setNames(as.character(plot_facet$term_label), plot_facet$y_id)

# 4) Plot: non-PCs colored by domain; PCs drawn separately in grey
# Choose a palette (you asked for colored by domain + PCs greyed out)
domains_main <- plot_facet %>%
  filter(facet_group == "Main predictors") %>%
  pull(domain_plot) %>%
  unique() %>%
  sort()

cols_all <- c(
  setNames(
    palette.colors(length(domains_main), palette = "Okabe-Ito"),
    domains_main
  ),
  "PCs" = "grey60"
)


#Main predictors plot 
p_main <- ggplot(
  plot_df2_main,
  aes(
    x = estimate,
    y = y_pos,
    colour = domain
  )
) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
  geom_errorbarh(
    data = plot_df2_main %>% filter(!is_ref),
    aes(xmin = conf.low, xmax = conf.high),
    height = 0,
    linewidth = 0.5
  ) +
  geom_point(
    data = plot_df2_main %>% filter(!is_ref),
    aes(shape = sig),
    size = 2.3
  ) +
  geom_point(
    data = plot_df2_main %>% filter(is_ref),
    shape = 16,
    size = 2.3
  ) +
  scale_y_continuous(
    breaks = plot_df2_main$y_pos,
    labels = plot_df2_main$term_label
  ) +
  scale_colour_manual(values = cols_all, drop = FALSE) +
  labs(
    title = "Main predictors",
    x = "Pooled coefficient (β) with 95% CI",
    y = NULL,
    colour = "Domain",
    shape = "p < 0.05"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.text = element_text(size = 15),
    legend.title = element_text(size = 18),
    plot.title = element_text(face = "bold", size = 20),
    axis.text.y = element_text(face = "bold", size = 15),
    axis.text.x = element_text(face = "bold", size = 20),
    plot.title.position="panel"
  )+
  guides(colour=guide_legend(
    nrow=3,
    byrow=TRUE
  ))


p_main <- p_main +
  scale_x_continuous(
    limits = c(-0.5, 1.25),
    breaks = scales::pretty_breaks(n = 8)
  )


# #PC plot
p_pc <- ggplot(
  plot_df2_pc,
  aes(
    x = estimate,
    y = term_label_ord
  )
) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
  geom_errorbarh(
    aes(xmin = conf.low, xmax = conf.high),
    height = 0,
    linewidth = 0.5,
    colour = "grey70"
  ) +
  geom_point(
    size = 2.3,
    colour = "grey60"
  ) +
  labs(
    title = "Genetic principal components",
    x = "Pooled coefficient (β) with 95% CI",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 20),
    axis.text.y = element_text(face = "bold", size = 15),
    axis.text.x = element_text(face = "bold", size = 20),
    legend.position = "none"
  )+
  scale_x_continuous(expand = expansion(mult = c(0.15, 0.15)))

#Put them side by side
library(patchwork)

p_combined <- p_main + p_pc + plot_layout(ncol = 2, widths = c(2.3, 1))

p_combined

ggsave(
  filename = "",
  plot = p_combined, width = 20, height = 10, dpi = 600 )


ggsave(
  filename = "",
  plot = p_combined, width = 20, height = 10, dpi = 600 )


# install.packages("magick")
library(magick)
library(ggplot2)

# Step 1: save as RGB TIFF first (uses Quartz, which works fine)
ggsave("", plot = p_combined, width = 30, height = 15, dpi = 600)

# Step 2: convert to CMYK
img <- image_read("")
img_cmyk <- image_convert(img, colorspace = "CMYK")
image_write(img_cmyk, path = "", format = "tiff", compression = "lzw")
