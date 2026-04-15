library(mosaic)
library(dplyr)
library(ggpubr)
library(broom)
library(tidyverse)
library(rstatix)
library(psych) #ICC
library(readxl) #import excel files
library(circlize) #chord diagrams
library(MatchIt) #matching subjects


FDFile <- "FD_avg_abide_ALL_0.3_70.csv"
netSAFile <- "abide_netSA_0.3_70.csv"
#-----------------------------------ALL DEMOS------------------------------
#Load ABIDE I 
ABIDE1 <- read.csv("ABIDEI_Phenotypic_Data_250315.csv")
#Standardize Handedness -> HAND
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
#Translate STD_HAND to HAND
ABIDE_ALL <- ABIDE_ALL |>
  mutate(
    HAND = factor(STD_HAND)
  ) |>
  mutate(
    HAND = relevel(HAND, ref = "R"),
    HANDL_value = ifelse(HAND == "L",1,0),
    HANDM_value = ifelse(HAND == "M",1,0)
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


#Load avg FD
avg_FD <- read.csv(FDFile)
names(avg_FD)[1] <- "SUBJID"
avg_FD$SUBJID <- gsub("^.{0,4}", "", avg_FD$SUBJID) #remove "sub-" string
avg_FD$FD_avg <- as.numeric(avg_FD$FD_avg)

#Merge datasets
names(ABIDE_ALL)[2] <- "SUBJID"
ABIDE_ALL$SUBJID <- as.character(ABIDE_ALL$SUBJID)
ABIDE_ALL <- merge(ABIDE_ALL, avg_FD, by =c("SUBJID"), all=TRUE)

ABIDE_ALL <- subset(ABIDE_ALL, SEX!=2)



#10. Exclude participants missing handedness data
ABIDE_ALL <- subset(ABIDE_ALL, HAND!="NA")
ABIDE_ALL <- subset(ABIDE_ALL, HAND!="NaN")

#Dataset marker and format variables
ABIDE_ALL$dataset <- ifelse(ABIDE_ALL$DX_GROUP == 1, "ASD", "NT")
# ABIDE_ALL$AGE_AT_SCAN <- ABIDE_ALL$AgeYrsT5
#ABIDE_ALL <- ABIDE_ALL[,c("SUBJID", "SITE_ID", "AGE_AT_SCAN", "FD_avg", "SEX")]
ABIDE_ALL <- ABIDE_ALL|>
  select("SUBJID", "SITE_ID", "dataset", "AGE_AT_SCAN", "FD_avg", "SEX", "HAND","HANDL_value", "HANDM_value")

#Load UT NSAR data
NET_SA <- read.csv(netSAFile, header = FALSE)
colnames(NET_SA) <- c("SUBJID","Network","LH_SA","RH_SA")
NET_SA$SUBJID <- gsub("^.{0,4}", "", NET_SA$SUBJID) #remove "sub-" string
NET_SA$Network <- gsub("^.{0,8}", "", NET_SA$Network) #remove "NETWORK-" string
NET_SA <- subset(NET_SA, Network!=0) #drop network0

#Switch network ordering to reflect CBIG legend ordering
mapping <- c(12, 6, 3, 13, 5, 1, 8, 7, 10, 11, 15, 14, 4, 2, 17, 16, 9)
oldvalues <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17)
NET_SA$NewNetwork <- mapping[ match(NET_SA$Network, oldvalues) ]
NET_SA <- NET_SA[,c("SUBJID", "LH_SA", "RH_SA", "NewNetwork")]

#Create SA LAT variable
NET_SA$SA_LAT <- (NET_SA$RH_SA - NET_SA$LH_SA) / (NET_SA$LH_SA + NET_SA$RH_SA)
#Create % SA vars
NET_SA$LH_SA_PERCENT <- (NET_SA$LH_SA/63103.74)*100
NET_SA$RH_SA_PERCENT <- (NET_SA$RH_SA/63196.98)*100
#Merge with Demos
abide_netSA <- merge(NET_SA, ABIDE_ALL, by=c("SUBJID"), all=FALSE)


#Center variables 
abide_netSA$Age_Center <- abide_netSA$AGE_AT_SCAN - (mean(abide_netSA$AGE_AT_SCAN))
abide_netSA$FD_Center <- abide_netSA$FD_avg - (mean(abide_netSA$FD_avg))

#factorize ASD v NT
abide_netSA$dataset <- as.factor(abide_netSA$dataset)
abide_netSA$dataset <- relevel(abide_netSA$dataset, ref = "NT")

for (i in c(5,8,11)) {
  # Subset the data based on NewNetwork value
  subset_data <- subset(abide_netSA, NewNetwork == i)
  
  # Fit the linear regression model
  subset_data$Age_Center <- as.numeric(subset_data$Age_Center)
  subset_data$SA_LAT <- as.numeric(subset_data$SA_LAT)
  subset_data$FD_Center <- as.numeric(subset_data$FD_Center)
  
  model <- lm(SA_LAT ~ dataset + Age_Center + FD_Center + HAND, data = subset_data)
  # Create a unique name for each model
  model_name <- paste("abide_netSA_model", i, sep = "")
  
  # Assign the model to the unique name
  assign(model_name, model)
}

#Do model over again, but adjust SA_LAT

abide_netSA$SA_LAT_ADJ <- NA
ci_df <- data.frame(dataset=factor(),
                    NewNetwork=factor(),
                    CI_MIN=integer(),
                    CI_MAX=integer(),
                    PERC97.5=integer(),
                    PERC2.5=integer(),
                    PERC50=integer(),
                    MEAN=integer())


for (i in c(5,8,11)) {
  # Subset the data based on NewNetwork value
  subset_data <- subset(abide_netSA, NewNetwork == i)
  
  subset_data <- transform(subset_data,
                           Age_Center = AGE_AT_SCAN - mean(AGE_AT_SCAN),
                           FD_Center = FD_avg - mean(FD_avg),
                           Group_Bin = dataset, #factor(ifelse(dataset=="ASD", 0,1))
                           Group_Bin_value = ifelse(dataset=="NT",0,1)
                           )
  
  # Fit the linear regression model
  model <- lm(SA_LAT ~ Group_Bin + Age_Center + FD_Center + HAND, data = subset_data)
  
  #Grab lm coefficients
  BETA_AGE <- model[["coefficients"]][["Age_Center"]]
  BETA_FD <- model[["coefficients"]][["FD_Center"]]
  BETA_GROUP <- model[["coefficients"]][["Group_BinASD"]]
  BETA_HANDL <- model[["coefficients"]][["HANDL"]]
  BETA_HANDM <- model[["coefficients"]][["HANDM"]]
  
  #Grab means
  MEAN_AGE <- mean(subset_data$Age_Center)
  MEAN_FD <- mean(subset_data$FD_Center)
  MEAN_GROUP <- nrow(subset_data[subset_data$dataset == "ASD",])/nrow(subset_data) #The mean of a dichotomous variable is just the proportion which has been coded as 0 (or the reference category). Determine ref category with: levels(subset_data$datset)[1]
  MEAN_HANDL <- nrow(subset_data[subset_data$HAND == "L",])/nrow(subset_data[subset_data$HAND == "R",])   #L:R
  MEAN_HANDM <- nrow(subset_data[subset_data$HAND == "M",])/nrow(subset_data[subset_data$HAND == "R",])   #M:R
  
  
  #Example formula (Qurechi 2014): VOLadj = VOLnat - [Beta1(Agenat - MeanAge) + Beta2(Sexnat - MeanSex) + Beta3(Sitenat - MeanSitenat) + Beta4()]

    abide_netSA$SA_LAT_ADJ[abide_netSA$NewNetwork %in% i] <- subset_data$SA_LAT - ( 
      (BETA_AGE*(subset_data$Age_Center - MEAN_AGE)) + 
        (BETA_FD*(subset_data$FD_Center - MEAN_FD)) + 
        (BETA_GROUP*(subset_data$Group_Bin_value - MEAN_GROUP)) + 
        (BETA_HANDL*(subset_data$HANDL_value - MEAN_HANDL)) +
        (BETA_HANDM*(subset_data$HANDM_value - MEAN_HANDM))
      )
}



#Access model results through: summary(abide_netSA_model1)

# Create the BOXPLOT (VERTICAL, 3N)
GroupPalette <- c("#0072B2", "#E69F00")
abide_netSA_subset <- abide_netSA[abide_netSA$NewNetwork %in% c(5, 8, 11), ]
network_order <- c('5','8','11')
abide_netSA_subset$NewNetwork <- factor(abide_netSA_subset$NewNetwork, level = network_order)
dataset_order <- c("NT", "ASD")
abide_netSA_subset$dataset <- factor(abide_netSA_subset$dataset, level=dataset_order)
ggplot(abide_netSA_subset, aes(x = SA_LAT_ADJ, y = NewNetwork, group=interaction(dataset, NewNetwork), fill=as.factor(dataset))) +
  geom_boxplot(width = .75, outlier.shape = 21, outlier.fill = NULL) +
  coord_cartesian(ylim= c(1.2, NA), x=c(-0.68,.72), clip = "off") +
  labs(y = "", x = "") +
  geom_vline(xintercept = 0, linetype = "dotted", color = "black") +
  scale_y_discrete(labels=c('LANG','SAL-A','CTRL-B'))+
  scale_fill_manual(values = GroupPalette) + 
  theme(
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 10),
    # legend.position = "none",
    axis.text.y = element_text(colour = "black", angle = 0, hjust = 1),
    axis.text.x = element_text(colour = "black", vjust=1),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black", size = 1, linetype = "solid")
  ) + guides(fill=guide_legend(title="Diagnosis Group"))
ggsave(filename = paste("SA_LAT_ADJ_HAND.png"), width = 4.3, height = 2.3,
       path = ".", dpi = 300)

