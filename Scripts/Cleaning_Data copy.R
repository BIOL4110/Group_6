##Cleaning Data for H2, and H3
library(tidyverse)

TenelliaGrowthData <- read_csv("raw data/knb-lter-mcr.2018.1/TenelliaGrowthData.csv")

CleanGrowthData<- select(TenelliaGrowthData,Treatment,Mortality,Start_Length_mm,End_Length_mm)

write.csv(CleanGrowthData, "CleanGrowthData.csv")


##Cleaning data for H1 
library(tidyverse)

ChoiceAssays <- read_csv("raw data/knb-lter-mcr.2018.1/AllTenelliaChoiceAssays2021.csv")

view(ChoiceAssays)

CleanChoiceData <- select(ChoiceAssays, Bleached_choice_45min, Bleached_choice_17hrs)

view(CleanChoiceData)

write.csv(CleanChoiceData, "CleanChoiceData.csv")

## Making data set for total growth (H3)

##Only slugs that survived to final measurement
LivingSlugs <- filter(CleanGrowthData, Mortality==0)

##Calculate total growth
Growth<- LivingSlugs |> mutate(Total_Growth_mm=((End_Length_mm)-(Start_Length_mm)))

TotalGrowthData<- select(Growth, Treatment,Total_Growth_mm)

write.csv(TotalGrowthData,"TotalGrowthData.csv")
