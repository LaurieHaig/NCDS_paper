#Merge geno and pheno data

library(tidyverse)
library(foreign)
#Read in LDpred-2 inf scores (pred_inf)
scz_pgs<- read.table("scz.txt", header=TRUE)
head(scz_pgs)
names(scz_pgs)[2] <- "ncds_gma"
tail(scz_pgs)
dim(scz_pgs)

#Load in phenotype data for scz
ncds<- read.spss("data.sav", to.data.frame = TRUE)
head(ncds)
dim(ncds)
str(ncds)
glimpse(ncds)
summary(ncds)
ncds<- ncds%>% filter(!grepl("^\\s*$", DAVIES_ID)) 
ncds$DAVIES_ID <- trimws(ncds$DAVIES_ID)
#Load in newest data request
ncds_new <- read.spss("data2.sav", to.data.frame = TRUE)
glimpse(ncds_new)
dim(ncds_new)
ncds_new<- ncds_new%>% filter(!grepl("^\\s*$", DAVIES_ID)) 
ncds_new$DAVIES_ID <- trimws(ncds_new$DAVIES_ID)
ncds <- merge(ncds, ncds_new, by="DAVIES_ID")
dim(ncds)
#Select aux vars
aux<- ncds %>% dplyr::select(DAVIES_ID, n545, n520, n524, n525, n539, n543, n542, n512, n574, n515, BLEED, ABNORM0X,
                ABNORM00, ABNORM01, ABNORM02, ABNORM03, ABNORM06, ABNORM07, ABNORM08, ABNORM09)

summary(aux)
aux$n574 <- as.numeric(aux$n574)
#Load in recoded socioenvironmental phenotype data
pheno <- read.csv("pheno.csv")
glimpse(pheno)
summary(pheno)
pheno$n492_rec %>% table()
dim(pheno)

#Load PCs
pcs <- read.csv("pcs.csv")
head(pcs)
dim(pcs)

#Load linking file
link <- read.csv("link.csv")
dim(link)
head(link)

#Combine needed items:
#PGS for LDpred-2_auto
#SCZ phenotype
#Age
#sex
#PCS

#Select fam id, samp id and pgs
pgs_df<- scz_pgs %>% dplyr::select(c(1:2, 7))
head(pgs_df)


#Merge all genetic data
gene_df<- merge(pgs_df, pcs, by="ncds_gma")
dim(gene_df)
head(gene_df)

#Merge genetic data with linking file
gene_link<- merge(gene_df, link, by="ncds_gma")
dim(gene_link)
head(gene_link)
names (gene_link)[24] <- "DAVIES_ID"

#Merge genetic data with cleaned ncds pheno data
samp<- merge(gene_link, pheno, by="DAVIES_ID")
glimpse(samp)
dim(samp)
anti_join(gene_link, pheno, by="DAVIES_ID")
samp$n0region_rec <- as.factor(samp$n0region_rec)
samp$ABNORM_rec <- as.factor(samp$ABNORM_rec)
samp$n537_rec <- as.factor(samp$n537_rec)
samp$n492_rec <- as.factor(samp$n492_rec)
samp$n526_rec <- as.factor(samp$n526_rec)
samp$n540_rec <- as.factor(samp$n540_rec)
samp$n622 <- as.factor(samp$n622)
samp$COBIRTH <- as.factor(samp$COBIRTH)
samp$n492 <- as.factor(samp$n492)
samp$n526 <- as.factor(samp$n526)
samp$n540 <- as.factor(samp$n540)
samp$ETHNICID <- as.factor(samp$ETHNICID)
summary(samp)

#Check school leaving age
levels(samp$n537_rec)
samp$n537_rec %>% relevel(ref="2-Stayed_past_leaving_age")
str(samp$n537_rec)
samp$n537_rec %>% table()
samp$n537_rec <- factor(
  samp$n537_rec,
  levels = c("1-Did_not_stay_past_leaving",
             "2-Stayed_past_leaving_age"),
  labels = c("1-Did_not_stay_past_leaving_age",
             "0-Stayed_past_leaving_age")
)

#Make social class variables into indicators
library(fastDummies)

samp <- fastDummies::dummy_cols(
  samp,
  select_columns = "n492_rec",
  remove_first_dummy = FALSE,  # keeps all levels
  remove_selected_columns = FALSE
)

samp <- fastDummies::dummy_cols(
  samp,
  select_columns = "n526_rec",
  remove_first_dummy = FALSE,  # keeps all levels
  remove_selected_columns = FALSE
)

samp <- fastDummies::dummy_cols(
  samp,
  select_columns = "n540_rec",
  remove_first_dummy = FALSE,  # keeps all levels
  remove_selected_columns = FALSE
)

summary(samp)

#Merge aux and samp
for_imp <- merge(samp, aux, by="DAVIES_ID")
dim(for_imp)
summary(for_imp)

#Remove twins + triplets
for_imp$MULTIPNO %>% table()
for_imp<- for_imp %>% filter(MULTIPNO %in% 1 | is.na(MULTIPNO))
dim(for_imp)
saveRDS(for_imp, ".rds")

