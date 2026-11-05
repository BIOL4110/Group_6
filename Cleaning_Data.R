library(tidyverse)

TenelliaGrowthData <- read_csv("raw data/knb-lter-mcr.2018.1/TenelliaGrowthData.csv")

CleanGrowthData<- select(TenelliaGrowthData,Treatment,Mortality,Start_Length_mm,End_Length_mm)