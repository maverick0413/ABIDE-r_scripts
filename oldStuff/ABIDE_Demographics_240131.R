#-----------------------------------SETUP------------------------------
#Phenotypic Description
#ABIDE I & II Datasets
#Written by M. Peterson under MIT License 2024
#Nielsen Brain and Behavior Lab

#load libraries
library(mosaic)
library(dplyr)
library(tidyverse)

#-----------------------------------ALL DEMOS------------------------------
#Load ABIDE I 
ABIDE1 <- read.csv("ABIDEI_Phenotypic_Data_250315.csv")
#Standardize Handedness -> HAND_LR and HAND_MIX
ABIDE1 <- ABIDE1 |>
  mutate(
    STD_HAND = case_when(
      HANDEDNESS_SCORES > 0 | HANDEDNESS_CATEGORY == "R" ~ "R",
      HANDEDNESS_SCORES < 0 | HANDEDNESS_CATEGORY == "L" ~ "L",
      HANDEDNESS_SCORES == 0 | HANDEDNESS_CATEGORY == "Mixed" | HANDEDNESS_CATEGORY == "Ambi" ~ "M"
    )
  )

#Load ABIDE II
ABIDE2 <- read.csv("ABIDEII_Phenotypic_Data_250315.csv")
ABIDE2 <- ABIDE2 |>
  mutate(
    STD_HAND = case_when(
      HANDEDNESS_SCORES >= 50 | HANDEDNESS_CATEGORY == 1 ~ "R",
      HANDEDNESS_SCORES <= -50 | HANDEDNESS_CATEGORY == 2 ~ "L",
      (-50 < HANDEDNESS_SCORES & HANDEDNESS_SCORES < 50 )| HANDEDNESS_CATEGORY == 3 ~ "M"
    )
  )

#Combine ABIDEI and ABIDEII
ABIDE_ALL <- merge(ABIDE1, ABIDE2, by=c("SITE_ID", "SUB_ID", "DX_GROUP", "AGE_AT_SCAN", "SEX", "STD_HAND", "FIQ", "VIQ", "PIQ"), all=TRUE)
#Translate STD_HAND to HAND_LR and HAND_MIX
ABIDE_ALL <- ABIDE_ALL |>
  mutate(
    HAND_LR = case_when(
      STD_HAND == "R" ~ 0,
      STD_HAND == "L" ~ 1,
      STD_HAND == "M" ~ 0
    )
  ) |>
  mutate(
    HAND_MIX = case_when(
      STD_HAND == "R" ~ 0,
      STD_HAND == "L" ~ 0,
      STD_HAND == "M" ~ 1
    )
  )

#Drop duplicates if any
ABIDE_ALL$duplicate <- !duplicated(ABIDE_ALL$SUB_ID)
ABIDE_ALL <- subset(ABIDE_ALL, duplicate==TRUE)

#DX_GROUP (1=ASD, 2=NT)
table(ABIDE_ALL$DX_GROUP)

#AGE x Dx Group (1=ASD, 2=NT)
favstats(AGE_AT_SCAN~DX_GROUP, data=ABIDE_ALL)

#SEX (1=M, 2=F)
table(ABIDE_ALL$SEX, ABIDE_ALL$DX_GROUP)
contingency_table <- table(ABIDE_ALL$SEX, ABIDE_ALL$DX_GROUP)
percentage_males <- prop.table(contingency_table, margin = 2)[1, ] * 100
print(percentage_males) #1=ASD, 2=NT
percentage_females <- prop.table(contingency_table, margin = 2)[2, ] * 100
print(percentage_females) #1=ASD, 2=NT

#FIQ (1=ASD, 2=NT)
ABIDE_ALL <- ABIDE_ALL %>%
  mutate(FIQ = ifelse(FIQ == -9999, NA, FIQ))
favstats(FIQ~DX_GROUP, data=ABIDE_ALL)


