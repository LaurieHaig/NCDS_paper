library(tidyverse)
library(haven)
setwd("")

#Descriptives and data cleaning

#Read in data and create dataset of variables of interest
#Read in original data release from Fall 2024
ncds1<- read_sav("", encoding="latin1")
glimpse(ncds1)
class(ncds1)
dim(ncds1)
#View(ncds1)
head(ncds1)

#Read in data from second data release from Aug 2025
ncds2 <- read_sav("", encoding="latin1")
glimpse(ncds2)
class(ncds2)
dim(ncds2)
head(ncds2)

#Merge these two together
ncds_dat<- merge(ncds1, ncds2, by="DAVIES_ID")
dim(ncds_dat)


#Select only the variables mentioned in protocol
ncds_prot<- ncds_dat %>% dplyr::select(DAVIES_ID, QUERY_SAMPLE.x, QUERY_SAMPLE.y, n622, COBIRTH, MULTIPNO,
                                 ETHNICID,
                                 ABNORM04, ABNORM05, 
                                 n500, n501, n492, n494, n526, n540,
                                 n502, n503, n553, n537, n504, n0region)


summary(ncds_prot)


#REGROUPING/CLEANING VARIABLES
#Social class mother's husband - n492
map <- c("-1"="7-No_husband", "1"="6-Other", "2"="1-Social_class_I", "3"="2-Social_class_II", "4"="3-Social_class_III", "5"="4-Social_class_IV", "6"="5-Social_class_V", "9"="6-Other", "10"="7-No_husband", "11"="6-Other", "12"="7-No_husband")
ncds_prot$n492_rec <- factor(map[as.character(ncds_prot$n492)],
                             levels = c("1-Social_class_I", "2-Social_class_II", "3-Social_class_III", "4-Social_class_IV", "5-Social_class_V", "6-Other", "7-No_husband"))
summary(ncds_prot$n492_rec)

#Social class mother's father - n526
class(ncds_prot$n526)
map1 <- c("-1"="NA", "1"="6-Other", "2"="1-Social_class_I", "3"="2-Social_class_II", "4"="3-Social_class_III", "5"="4-Social_class_IV", "6"="5-Social_class_V", "9"="6-Other", "10"="7-No_father", "11"="6-Other")
ncds_prot$n526_rec <- factor(map1[as.character(ncds_prot$n526)],
                             levels = c("1-Social_class_I", "2-Social_class_II", "3-Social_class_III", "4-Social_class_IV", "5-Social_class_V", "6-Other", "7-No_father"))
summary(ncds_prot$n526_rec)

#Mum's paid job during pregnancy - n540
map2 <- c("1"="1-Social_class_I", "2"="3-Social_class_III", "3"="4-Social_class_IV", "4"="3-Social_class_III",
          "5"="2-Social_class_II", "6"="3-Social_class_III", "7"="4-Social_class_IV", "8"="5-Social_class_V", 
          "9"="4-Social_class_IV", "10"="3-Social_class_III", "11"="4-Social_class_IV", "12"="3-Social_class_III",
          "13"="4-Social_class_IV", "14"="4-Social_class_IV", "15"="4-Social_class_IV", "16"="4-Social_class_IV",
          "17"="5-Social_class_V", "18"="5-Social_class_V", "19"="5-Social_class_V", "20"="6-No_job")
ncds_prot$n540_rec <- factor(map2[as.character(ncds_prot$n540)],
                             levels = c("1-Social_class_I", "2-Social_class_II", "3-Social_class_III", "4-Social_class_IV", 
                                        "5-Social_class_V", "6-No_job"))
summary(ncds_prot$n540_rec)

#Smoking prior to pregnancy
map3 <- c("1"=0.0, "3"=2.5, "4"=7.0, "5"=12.0,
          "6"=17.0, "7"=22.0, "8"=27.0, "9"=32.0)
ncds_prot$n502_rec <- map3[as.character(as.numeric(ncds_prot$n502))]
summary(ncds_prot$n502_rec)


#Smoking during pregnancy
ncds_prot$n503

ncds_prot <- ncds_prot %>%
  mutate(n503_rec = case_when(
    n503 == 1 ~ n502_rec,  # use pre-pregnancy smoking status
    n503 %in% c(2) ~ 0.0,
    n503 %in% c(3) ~ 2.5,
    n503 %in% c(4) ~ 7.0,
    n503 %in% c(5) ~ 12.0,
    n503 %in% c(6) ~ 17.0,
    n503 %in% c(7) ~ 22.0,
    n503 %in% c(8) ~ 27.0,
    n503 %in% c(9) ~ 32.0,
    n503 == 10 ~ n502_rec,
    TRUE ~ NA_real_ 
  ))
summary(ncds_prot$n503_rec)

#Maternal age last birthday
summary(ncds_prot$n553)
#Censor below age 14
ncds_prot <- ncds_prot %>%
  mutate(n553_rec = ifelse(n553 < 14, NA, n553))
summary(ncds_prot$n553_rec)

#Was mum at school past leaving age
map5 <- c("1"="1-Did_not_stay_past_leaving", "2"="1-Did_not_stay_past_leaving", "3"="2-Stayed_past_leaving_age", "4"="2-Stayed_past_leaving_age",
          "5"="1-Did_not_stay_past_leaving", "6"="2-Stayed_past_leaving_age")
ncds_prot$n537_rec <- factor(map5[as.character(ncds_prot$n537)],
                             levels = c("1-Did_not_stay_past_leaving", "2-Stayed_past_leaving_age"))
summary(ncds_prot$n537_rec)

#Parity
map6 <- c("1"=0, "2"=1, "3"=2, "4"=3,
          "5"=4, "6"=5, "7"=6, "8"=7,
          "9"=8, "10"=9)
ncds_prot$n504_rec <- map6[ncds_prot$n504]
summary(ncds_prot$n504_rec)

#Week of mother 1st antenatal visit
map7 <- c("1"=0, "2"=2, "3"=5.5, "4"=9.5,
          "5"=13.5, "6"=17.5, "7"=21.5, "8"=25.5,
          "9"=29.5, "10"=33.5, "11"=37.5)
ncds_prot$n500_rec <- map7[ncds_prot$n500]
summary(ncds_prot$n500_rec)

#Total number of antenatal visits
map8 <- c("1"=0, "2"=1, "3"=2, "4"=3.5,
          "5"=7, "6"=12, "7"=17, "8"=22,
          "9"=27, "10"=33)
ncds_prot$n501_rec <- map8[ncds_prot$n501]
summary(ncds_prot$n501_rec)

#Infection during pregnancy
class(ncds_prot$ABNORM04)
ncds_prot <- ncds_prot %>%
  mutate(ABNORM_rec = factor(if_else(ABNORM04 == 1 | ABNORM05 == 1, "1-Yes_infec_during_preg", "0-No_infec_during_preg")))
summary(ncds_prot$ABNORM_rec)

#Husband's age in years (n494)
summary(ncds_prot$n494)


#Region of birth (UK) (n0region)
summary(ncds_prot$n0region)
class(ncds_prot$n0region)
ncds_prot$n0region<- as.factor(ncds_prot$n0region)
map9 <- c("1"="North", "2"="North West", "3"="E&W Riding", "4"="North Midlands",
          "5"="Midlands", "6"="East", "7"="South East", "8"="South",
          "9"="South West", "10"="Wales", "11"="Scotland")
ncds_prot$n0region_rec <- factor(map9[as.character(ncds_prot$n0region)],
                             levels = c("North", "North West", "E&W Riding", "North Midlands", "Midlands",
                                        "East", "South East", "South", "South West", "Wales", "Scotland"))
summary(ncds_prot$n0region_rec)

summary(ncds_prot)

write.csv(ncds_prot, file="NCDS_data_recoded.csv")
