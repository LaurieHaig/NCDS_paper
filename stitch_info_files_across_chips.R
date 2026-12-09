#!/usr/bin/env Rscript

# Stitch together processed info files (filtered to MAF >0.1) chr-specific snp.info files from NCDS


# Set up
library(data.table)

# Directory containing your chr*.info.gz files
info_dir <- ""    # update if not running from current directory
pattern <- ".*\\.txt(\\.gz)?$"

setwd(info_dir)
# Output file
output_file <- ""

# Columns to keep (case-sensitive)
cols_keep <- c("CHROM", "POS", "ID", "MAF", "R2")

# Loop through chr*.info.gz files present
info_files <- list.files(path = info_dir, pattern = pattern, full.names = TRUE)
if (length(info_files) == 0) stop("No info files found in ", info_dir)

first <- TRUE
for (file in info_files) {
  cat("Reading:", file, "\n")
  # fread reads only selected columns, even from .gz
  dt <- fread(file, select = cols_keep)
  # filter to MAF > 0.001 snps
  #dt <- dt[MAF > 0.001]
  # ensure columns are numeric
  dt[, CHROM := gsub("^chr", "", CHROM)]   # remove "chr"
  dt[, CHROM := as.integer(CHROM)]         # now safe
  
  dt[, POS := as.integer(POS)]
  dt[, MAF := as.numeric(MAF)]
  dt[, R2  := as.numeric(R2)]
  # write header only for first file, then append
  fwrite(dt, file = output_file, sep = "\t", quote = FALSE, append = !first, col.names = first, na = "NA")
  rm(dt); gc()
  first <- FALSE
}
cat("Finished. Filtered file written to:", output_file, "\n")

