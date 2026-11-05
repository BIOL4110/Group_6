##Cleaning Data for H2, and H3
library(tidyverse)

TenelliaGrowthData <- read_csv("raw data/knb-lter-mcr.2018.1/TenelliaGrowthData.csv")

CleanGrowthData<- select(TenelliaGrowthData,Treatment,Mortality,Start_Length_mm,End_Length_mm)

write.csv(CleanGrowthData, "CleanGrowthData.csv")


##Cleaning dara for H1 
library(tidyverse)

ChoiceAssays <- read_csv("raw data/knb-lter-mcr.2018.1/AllTenelliaChoiceAssays2021.csv")

view(ChoiceAssays)

CleanChoiceData <- select(ChoiceAssays, Bleached_choice_45min, Bleached_choice_17hrs)

view(CleanChoiceData)

write.csv(CleanChoiceData, "CleanChoiceData.csv")
