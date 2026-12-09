library(data.table)

infile  <- "all_chips_combined_wide.txt"
outfile <- "all_chips_with_INFO.txt"

cat("Reading file...\n")
dt <- fread(infile)

# Identify all R2 columns automatically
r2_cols <- grep("^R2_", names(dt), value = TRUE)
cat("Detected R2 columns:\n")
print(r2_cols)

maf_cols <- grep("^MAF_", names(dt), value = TRUE)
id_cols <- grep("^ID_", names(dt), value = TRUE)

# Compute INFO = minimum across available R2 values
# (If 1 value available → returns that value; if >1 → returns min; if all NA → NA)
dt[, INFO := do.call(pmin, c(.SD, list(na.rm = TRUE))), .SDcols = r2_cols]

# Fix case where pmin returns +Inf if *all* are NA
dt[is.infinite(INFO), INFO := NA]

# ---- KEEP ONLY REQUIRED COLUMNS ----
keep_cols <- c("CHROM", "POS", maf_cols, "INFO")

missing_cols <- setdiff(keep_cols, names(dt))
if (length(missing_cols) > 0) {
  stop("The following required columns are missing: ",
       paste(missing_cols, collapse = ", "))
}

dt <- dt[, ..keep_cols]

#Check if all of the IDs are the same across chips

# dt[, ids_match := {
#   x <- unlist(.SD, use.names = FALSE)
#   x <- x[!is.na(x)]
#   length(unique(x)) <= 1
# }, by = seq_len(nrow(dt)), .SDcols = id_cols]
# 
# dt[ids_match == FALSE]

# -------------------------------------


cat("Writing output...\n")
fwrite(dt, outfile, sep = "\t", na = "NA")

cat("Done! INFO column created correctly.\n")
