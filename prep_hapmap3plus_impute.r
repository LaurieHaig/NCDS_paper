# Specify the London CRAN mirror
cran_mirror <- "https://cran.ma.imperial.ac.uk"


# Check if 'bigsnpr' is installed; if not, install it (and dependencies)
if (!requireNamespace("bigsnpr", quietly = TRUE)) {
  install.packages("bigsnpr", repos = cran_mirror)
}
library(bigsnpr)

# Check if 'bigsnpr' is installed; if not, install it (and dependencies)
if (!requireNamespace("bigstatsr", quietly = TRUE)) {
  install.packages("bigstatsr", repos = cran_mirror)
}

library(bigstatsr)


geno_path = ''
out_path = ''


cat('reading .bed...')
(rds <- snp_readBed2(bedfile = paste0(geno_path,'NCDS_TOPMed_EUR-exc-hapmap3plus.bed'),
                     backingfile = paste0(out_path,"genoHapMap3plus_info95"), 
                     ncores = 32))
obj.bigsnp <- snp_attach(rds)

str(obj.bigsnp, max.level = 2)

#impute missings
G <- obj.bigsnp$genotypes

counts <- big_counts(G)
counts[, 1:8]

cat('Imputing SNPs...')
G2 <- snp_fastImputeSimple(G, method = "mean2", ncores = 32)

big_counts(G2, ind.col = 1:8)
big_counts(G, ind.col = 1:8)

obj.bigsnp$genotypes <- G2
snp_save(obj.bigsnp)
