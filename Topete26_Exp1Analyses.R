#### R Script for Experiment 1 Analyses - Within-Subjects Experiment ####

## Citation: Topete, A., Catena, T., & Hegarty, M. (2026). Interface, but not
# Environment Size, Affects Learning in Virtual Environments. CC-BY-4.0


#### Code Set-up ####

# Set working directory
setwd("~/Desktop/Topete2026_Exp1")

# Load in packages
#install.packages("pacman") #if never installed before, remove comment and run
library(pacman)

p_load(tidyverse, psych, Hmisc, rstatix)

#Force the default describe function to come from the psych package
`describe` <- psych::describe

# Read in the file
exp1 <- read.csv("Topete26_Exp1Data.csv")



#### General Descriptives of the Measures in Exp 1 ####

exp1 %>% select(Efficiency_iVR, Efficiency_lDR, Pointing_iVR, Pointing_lDR,
                SBSOD, SpatialAnxiety,Exploration, NavGrowth, VideoGames, 
                GPSReliance, GPSTurn, GPSRoute, GPSTime, GPSService) %>% 
  describe()



#### Demographics ####
#Age
describe(exp1$Age)

#Gender (1 = Male, 2 = Female - no one reported 3/Non-binary or 4/Something not listed)
exp1 %>% count(Gender)




######### Start of Analyses #########


#### Correlations ####

exp1_corrs <- exp1 %>% select(Efficiency_iVR, Efficiency_lDR, Pointing_iVR, Pointing_lDR,
                              SBSOD, SpatialAnxiety, Exploration, NavGrowth, GPSReliance,
                              GPSTurn, GPSRoute, GPSTime, GPSService, VideoGames)

rcorr(as.matrix(exp1_corrs), type = "pearson")



#### Regression Plots for iVR vs. Desktop Pointing & Excess Distance ####

## Pointing Error
model <- lm(Pointing_iVR ~ Pointing_lDR, data = exp1)

slope <- coef(model)[2]
intercept <- coef(model)[1]

ggplot(exp1, aes(x = Pointing_lDR, y = Pointing_iVR)) +
  geom_point(stat = "identity", position = "jitter", color = "blue", size = 3) + 
  geom_abline(slope = slope, intercept = intercept) +
  # geom_smooth(method = "lm") +
  xlab("Desktop Pointing Error (degrees)") + 
  ylab("Immersive Pointing Error (degrees)") +
  theme_classic() + 
  theme(axis.title.x = element_text(size = 15), axis.title.y = element_text(size = 15)) +
  scale_x_continuous(limits = c(10, 90), breaks = seq(0, 90, 10)) +
  scale_y_continuous(limits = c(0, 70), breaks = seq(0, 70, 10))


## Wayfinding Excess Distance
model2 <- lm(Efficiency_lDR ~ Efficiency_iVR, data = exp1)

slope2 <- coef(model2)[2]
intercept2 <- coef(model2)[1]

ggplot(exp1, aes(x = Efficiency_lDR, y = Efficiency_iVR)) +
  geom_point(stat = "identity", position = "jitter", color = "blue", size = 3) + 
  geom_abline(slope = slope2, intercept = intercept2) +
  #geom_smooth(method = "lm") +
  xlab("Desktop Wayfinding Excess Distance") + 
  ylab("Immersive Wayfinding Excess Distance") +
  theme_classic() + 
  theme(axis.title.x = element_text(size = 15), axis.title.y = element_text(size = 15)) +
  scale_x_continuous(limits = c(0, 2.0)) +
  scale_y_continuous(limits = c(0, 2.0))



#### Paired Samples t-tests & Cohen's d for Immersive vs. Desktop Performance ####

### Pointing Error
t.test(exp1$Pointing_iVR, exp1$Pointing_lDR, paired = T, alternative = "less")

#To calculate effect size (Cohen's d), need to transform the data into long format
pointing_long <- exp1 %>% select(ID, Pointing_iVR, Pointing_lDR) %>% 
  pivot_longer(!ID, names_to = "Modality", values_to = "PointingError")

#Rename variables to be able to merge together later 
pointing_long$Modality[pointing_long$Modality == "Pointing_iVR"] <- "Immersive"
pointing_long$Modality[pointing_long$Modality == "Pointing_lDR"] <- "Large Desktop"

#Calculate effect size
cohens_d(pointing_long, PointingError ~ Modality, paired = T)


### Wayfinding Excess Distance
t.test(exp1$Efficiency_iVR,exp1$Efficiency_lDR, paired = T)

#To calculate effect size (Cohen's d), need to transform the data into long format
efficiency_long <- exp1 %>% select(ID, Efficiency_iVR,Efficiency_lDR) %>% 
  pivot_longer(!ID, names_to = "Modality", values_to = "Efficiency")

#Rename variables to be able to merge together later 
efficiency_long$Modality[efficiency_long$Modality == "Efficiency_iVR"] <- "Immersive"
efficiency_long$Modality[efficiency_long$Modality == "Efficiency_lDR"] <- "Large Desktop"

#Calculate effect size
cohens_d(efficiency_long, Efficiency ~ Modality, paired = T)



#### Motion Sickness Analyses ####

## General descriptives for motion sickness
exp1 %>% select(MotionSick_iVR, MotionSick_desktop) %>% 
  describe()

## Paired samples t-tests for general motion sickness across conditions
t.test(exp1$MotionSick_iVR, exp1$MotionSick_desktop, paired = T, alternative =  "less")

#To calculate effect size (Cohen's d), need to transform the data into long format
motionsick_long <- exp1 %>% select(ID, MotionSick_iVR, MotionSick_desktop) %>% 
  pivot_longer(!ID, names_to = "Modality", values_to = "MotionSick")

#Rename variables to be able to merge together later 
motionsick_long$Modality[motionsick_long$Modality == "MotionSick_iVR"] <- "Immersive"
motionsick_long$Modality[motionsick_long$Modality == "MotionSick_desktop"] <- "Large Desktop"

#Calculate effect size
cohens_d(motionsick_long, MotionSick ~ Modality, paired = T)


### ANCOVAs with motion sickness as a covariate between immersive & desktop performance ###

## Pointing - merge the long format pointing and motion sickness dfs together
motion_pointinglong <- merge(motionsick_long, pointing_long)

#Run the ANCOVA for pointing
mod1_sickpoint <- lm(PointingError ~ MotionSick + Modality + (1/ID), data = motion_pointinglong)
mod1_sickpoint_anc <- aov(mod1_sickpoint)
summary(mod1_sickpoint_anc)


## Excess distance - merge the long format efficiency and motion sickness dfs together
motion_efficiencylong <- merge(motionsick_long, efficiency_long)

#Run the ANCOVA for excess distance/efficiency
mod1_sickeff <- lm(Efficiency ~ MotionSick + Modality + (1/ID), data = motion_efficiencylong)
mod1_sickeff_anc <- aov(mod1_sickeff)
summary(mod1_sickeff_anc)



