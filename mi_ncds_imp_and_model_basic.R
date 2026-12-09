#!/usr/bin/env Rscript

#Rerun MI with just the items in the final model

rm(list = ls(all.names = TRUE))

## ---- args ----
args <- commandArgs(trailingOnly = TRUE)

# Usage:
# Rscript mi_ncds_imp_and_model.R /path/to/data.rds /path/to/outdir
infile <- if (length(args) >= 1) args[1] else "Genetic_samp_with_aux_vars_for_imp.rds"
outdir <- if (length(args) >= 2) args[2] else "mi_outputs"

dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

log_file <- file.path(outdir, "run_log.txt")
sink(log_file, split = TRUE)
cat("Started at:", as.character(Sys.time()), "\n")
cat("Input file:", infile, "\n")
cat("Output dir:", outdir, "\n\n")

## ---- libraries ----
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(mice)
  library(miceadds)
})

## ---- helpers ----
save_plot_png <- function(filename, expr, width = 1600, height = 1200, res = 200) {
  png(filename, width = width, height = height, res = res)
  on.exit(dev.off(), add = TRUE)
  force(expr)
}

## ---- load data ----
# IMPORTANT:
# - readRDS() expects an .rds file.
# - If your file is actually an .RData, use load() instead

dat <- readRDS(infile)


cat("Data dim:", paste(dim(dat), collapse = " x "), "\n")
cat("\nMissingness pattern (first rows):\n")
print(md.pattern(dat))

## ---- select variables ----
ToImpute1 <- dat %>%
  dplyr::select(
    final_pred_auto, n622, COBIRTH, ETHNICID,
    n492_rec, n526_rec, n540_rec,
    n502_rec, n503_rec, n553_rec,
    n537_rec, n504_rec, n500_rec, n501_rec, ABNORM_rec, n494, n0region_rec,
    PC1, PC2, PC3, PC4, PC5, PC6, PC7, PC8, PC9, PC10, PC11, PC12, PC13, PC14, PC15, PC16, 
    PC17, PC18, PC19, PC20
  )

cat("\nToImpute1 dim:", paste(dim(ToImpute1), collapse = " x "), "\n")
cat("\nClasses:\n")
print(sapply(ToImpute1, class))

## ---- recodes ----
# Relevel if factor
if (is.factor(ToImpute1$n537_rec)) {
  if ("0-Stayed_past_leaving_age" %in% levels(ToImpute1$n537_rec)) {
    ToImpute1$n537_rec <- relevel(ToImpute1$n537_rec, ref = "0-Stayed_past_leaving_age")
  } else {
    cat("\nWARNING: n537_rec is factor but reference level not found.\n")
  }
} else {
  cat("\nWARNING: n537_rec is not a factor; skipping relevel.\n")
}


ToImpute1 <- ToImpute1 %>%
  mutate(
    n492_rec = as.factor(n492_rec),
    n526_rec = as.factor(n526_rec),
    n540_rec = as.factor(n540_rec),
    ABNORM_rec = as.factor(ABNORM_rec),
    n622 = as.factor(n622),
    n0region_rec = relevel(as.factor(n0region_rec), ref="South East")
  )

print(sapply(ToImpute1, class))

meth <- make.method(ToImpute1)

vars_to_impute <- c(
  "n492_rec",
  "n526_rec",
  "n540_rec",
  "ABNORM_rec",
  "n502_rec",
  "n503_rec",
  "n553_rec",
  "n537_rec",
  "n504_rec",
  "n500_rec",
  "n501_rec",
  "n494_rec",
  "n0region_rec"
)

# assign appropriate method per type

meth[] <- ""

# numeric
meth[c("n502_rec","n503_rec", "n553_rec", "n504_rec", "n500_rec", "n501_rec", "n494")] <- "pmm"

# binary factor
meth[c("ABNORM_rec", "n537_rec")] <- "logreg"

# multi-category factor
meth[c("n492_rec","n526_rec","n540_rec", "n0region_rec")] <- "polyreg"

## ---- quick mice check ----
cat("\nRunning 1-imputation quick check...\n")
#Basic <- mice(data = ToImpute1, m = 1, method = meth, maxit = 1, seed = 500, printFlag = FALSE)

#Pred <- Basic$predictorMatrix
Pred <- make.predictorMatrix(ToImpute1)



cat("\nImputation settings:\n")
cat("m = 40, maxit = 10, seed = 500, ridge = 0.1\n")


##----run test of 1 iteration ----
imp_test <- mice(ToImpute1,
                 predictorMatrix = Pred,
                 method = meth,
                 m = 1, maxit = 1, seed = 500,
                 ridge = 0.1,
                 printFlag = TRUE)

print(imp_test$loggedEvents)

imp <- mice(
  ToImpute1,
  predictorMatrix = Pred,
  method = meth,
  m = 40,
  maxit = 10,
  seed = 500,
  ridge = 0.1,
  printFlag = TRUE
)

# Save the mids object for later reuse
imp_rds <- file.path(outdir, "imp_mids.rds")
saveRDS(imp, imp_rds)
cat("\nSaved imp object to:", imp_rds, "\n")

## ---- imputation diagnostics output ----
cat("\n--- mice summary ---\n")
print(summary(imp))

cat("\n--- loggedEvents (if any) ---\n")
print(imp$loggedEvents)

cat("\n--- methods used ---\n")
print(imp$method)

# Save plots to PNG (non-interactive safe)
save_plot_png(file.path(outdir, "plot_trace.png"), plot(imp))
# Strip/density plots for one variable can be expensive; keep minimal and robust:
if ("n502_rec" %in% names(ToImpute1)) {
  save_plot_png(
    file.path(outdir, "stripplot_n502_rec.png"),
    stripplot(imp, n502_rec ~ .imp, pch = 20, cex = 0.7)
  )
  save_plot_png(
    file.path(outdir, "densityplot_n502_rec.png"),
    densityplot(imp, ~ n502_rec)
  )
}

## ---- analysis model ----
cat("\n--- Fitting analysis model across imputations ---\n")
fit <- with(
  imp,
  lm(scale(final_pred_auto) ~ n492_rec + n526_rec + n540_rec + n502_rec + n503_rec + n553_rec +
       n537_rec + n504_rec + n500_rec + n501_rec + ABNORM_rec + n494+ n0region_rec +n622+
       scale(PC1)+scale(PC2)+scale(PC3)+scale(PC4)+scale(PC5)+scale(PC6)+scale(PC7)+scale(PC8)+scale(PC9)+scale(PC10)+scale(PC11)+
       scale(PC12)+scale(PC13)+scale(PC14)+scale(PC15)+scale(PC16)+scale(PC17)+scale(PC18)+scale(PC19)+scale(PC20)
  )
)

pooled <- pool(fit)
sum_pooled <- summary(pooled)

# FMI extraction (mice stores it on the pooled summary)
fmi_vals <- sum_pooled$fmi

results_file <- file.path(outdir, "pooled_model_with_FMI.txt")
cat("\nWriting pooled output to:", results_file, "\n")

out_lines <- c(
  "Pooled model results (mice::pool)\n",
  paste0("Created: ", as.character(Sys.time()), "\n"),
  "\n--- Call ---\n",
  capture.output(print(fit$call)),
  "\n--- Pooled summary ---\n",
  capture.output(print(sum_pooled)),
  "\n--- FMI (fraction of missing information) ---\n",
  capture.output(print(fmi_vals)),
  "\n--- Session info ---\n",
  capture.output(sessionInfo())
)
writeLines(out_lines, con = results_file)

cat("\nDone at:", as.character(Sys.time()), "\n")
sink()
