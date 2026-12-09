library(data.table)
setwd("/")
# ======================================
# Input files
# ======================================
files <- c(
  "all_chr_combined_HH660.txt",
  "all_chr_combined_affy_v6.txt",
  "all_chr_combined_ill1.2.txt",
  "all_chr_combined_inf500kv1.txt",
  "all_chr_combined_inf550kv3.txt"
)

# Extract chip name from filename
# e.g. "all_chr_combined_HH660.txt" → "HH660"
chips <- sub("^all_chr_combined_(.*)\\.txt$", "\\1", basename(files))

# ======================================
# Read files + add chip name
# ======================================
dt_list <- list()

for (i in seq_along(files)) {
  file <- files[i]
  chip <- chips[i]
  
  cat("Reading:", file, "as chip =", chip, "\n")
  
  # Columns present in your files
  # CHROM, POS, ID, MAF, R2
  dt <- fread(file)
  
  # rename R2 to be chip-specific
  setnames(dt, "R2", paste0("R2_", chip))
  
  # rename MAF to be chip-specific
  setnames(dt, "MAF", paste0("MAF_", chip))
  
  # rename MAF to be chip-specific
  setnames(dt, "ID", paste0("ID_", chip))  
  
  dt_list[[chip]] <- dt
}

# ======================================
# Merge across all chips using CHROM + POS
# ======================================
cat("Merging...\n")

# Start with the first dataset
merged <- dt_list[[1]]

# Merge remaining datasets
for (i in 2:length(dt_list)) {
  merged <- merge(
    merged,
    dt_list[[i]],
    by = c("CHROM", "POS"),
    all = TRUE
  )
}

# ======================================
# Arrange columns: CHROM POS ID MAF then all R2_* columns
# ======================================
r2_cols <- grep("^R2_", names(merged), value = TRUE)
maf_cols <- grep("^MAF_", names(merged), value = TRUE)
id_cols <- grep("^ID_", names(merged), value = TRUE)
merged <- merged[, c("CHROM", "POS", id_cols, maf_cols, r2_cols), with = FALSE]

# ======================================
# Write output
# ======================================
output_file <- "all_chips_combined_wide.txt"
fwrite(merged, output_file, sep = "\t", quote = FALSE, na = "NA")

cat("Done! Output written to:", output_file, "\n")
