#### R Script for Experiment 2 Analyses - Between-Subjects Experiment ####

## Citation: Topete, A., Catena, T., & Hegarty, M. (2026). Interface, but not
# Environment Size, Affects Learning in Virtual Environments. CC-BY-4.0


#### Code Set-up ####

# Set working directory
setwd("~/Desktop/DSPInterface_VRComparisons-main")

# Load in packages
#install.packages("pacman") #if never installed before, remove comment and run
library(pacman)

p_load(tidyverse, psych, Hmisc, rstatix, lsr)

#Force the default describe function to come from the psych package
`describe` <- psych::describe

# Read in the file
exp2 <- read.csv("Topete26_Exp2Data.csv")



#### General Descriptives of the Measures in Exp 2 ####

#Pointing by group
describeBy(exp2$Pointing, exp2$Modality)

#Excess distance by group
describeBy(exp2$Efficiency, exp2$Modality)


#### Demographics ####
#Age
describe(exp2$Age)

#Gender (1 = Male, 2 = Female, 3 = Non-Binary, 5 = Decline to state)
exp2 %>% count(Gender)


######### Start of Analyses #########


#### Correlations ####

## Immersive
exp2_immersive <- exp2 %>% filter(Modality == "Immersive")

cor.test(exp2_immersive$Efficiency, exp2_immersive$Pointing)


## Small Desktop
exp2_SDR <- exp2 %>% filter(Modality == "Small Desktop")

cor.test(exp2_SDR$Efficiency, exp2_SDR$Pointing)


## Large Desktop
exp2_LDR <- exp2 %>% filter(Modality == "Large Desktop")

cor.test(exp2_LDR$Efficiency, exp2_LDR$Pointing)



#### One-way ANOVAs for Navigation Performance by Condition (Immersive, SDR, LDR) ####
## Pointing and modality
mod1 <- aov(Pointing ~ Modality, data = exp2)
summary(mod1)
#Post-hoc comparisons using Tukey's HSD
TukeyHSD(mod1)
#Effect size
etaSquared(mod1)


## Excess distance and modality
mod2 <- aov(Efficiency ~ Modality, data = exp2)
summary(mod2)
# No significant main effect, post-hoc comparisons not necessary
#Effect size
etaSquared(mod2)



#### Motion Sickness Analyses ####

## General descriptives for motion sickness
describeBy(exp2$MotionSick, exp2$Modality)

## One-way ANOVA for Motion Sickness by Condition
mod3 <- aov(MotionSick ~ Modality, data = exp2)
summary(mod3)
# No significant main effect, post-hoc comparisons not necessary
#Effect size
etaSquared(mod3)


## Independent samples t-test for general interface (immersive/desktop) and motion sickness
# First, collapse small and large desktop conditions into one
exp2$GeneralInterface[exp2$Modality == "Immersive"] <- "Immersive"
exp2$GeneralInterface[exp2$Modality != "Immersive"] <- "Desktop"
exp2$GeneralInterface <- as.factor(exp2$GeneralInterface)

#Descriptives for motion sickness and general interface
describeBy(exp2$MotionSick, exp2$GeneralInterface)

# Run t-test with general interface and motion sickness
t.test(exp2$MotionSick ~ exp2$GeneralInterface,
       alternative = "greater")
#Effect size
cohens_d(exp2, MotionSick ~ GeneralInterface)


## ANCOVAs with motion sickness as a covariate between general interface
#Pointing
mod1_sick <- lm(Pointing ~ MotionSick + GeneralInterface, data = exp2)

mod1_sick_anc <- aov(mod1_sick)
summary(mod1_sick_anc)

#Excess Distance
mod2_sick <- lm(Efficiency ~ MotionSick + GeneralInterface, data = exp2)

mod2_sick_anc <- aov(mod2_sick)
summary(mod2_sick_anc)








