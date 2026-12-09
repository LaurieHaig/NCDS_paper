library(vroom)
library(tidyverse)
library(BiocManager)
library(purrr)
library(rtracklayer)
library(GenomicRanges)
library(SNPlocs.Hsapiens.dbSNP155.GRCh37) 
library(BSgenome.Hsapiens.1000genomes.hs37d5)
library(usethis)
library(MungeSumstats)

#Liftover for Trubetskoy SCZ

sumstats<- read.table("", header=TRUE, sep="")
summary(sumstats)

gwas_lifted_38 <- sumstats %>%
  liftover(convert_ref_genome="GRCh38", ref_genome = "GRCh37")
gc()

head(gwas_lifted_38)
vroom_write(gwas_lifted_38, file="", col_names = T)


#Liftover for BMI sumstats#
sumstats_BMI<- read.table("", header=TRUE, sep="")
summary(sumstats_BMI)
sumstats_BMI<- sumstats_BMI %>% select(!end)
gwas_lifted_38_BMI <- sumstats_BMI %>%
  liftover(convert_ref_genome="GRCh38", ref_genome = "GRCh37")
gc()
head(gwas_lifted_38_BMI)
vroom_write(gwas_lifted_38_BMI, file="", col_names = T)
