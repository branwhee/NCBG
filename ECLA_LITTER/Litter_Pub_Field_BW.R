####okay getting back in the swing of this field litter data experiment
###ECLA Litter Depth Analysis####

library(readr)
library(ggplot2)

##load in data 
setwd("~/ECLA/Litter_Update_files/NCBG/ECLA_LITTER")
ECLA_Lit <- read_csv("ECLA_Litter_Sites_Combined.csv")
View(ECLA_Lit)

ECLA_Lit$cover_class <- as.factor(ECLA_Lit$cover_class)

ECLA_Seedlings <- subset(ECLA_Lit, average_seedling_depth != "#DIV/0!")


cover_plot1 <- ggplot(ECLA_Lit, aes(cover_class, seedling_number, fill= litter_type))+geom_col()
cover_plot1

cover_plot2 <- ggplot(ECLA_Lit, aes(average_depth_litter, seedling_number))+geom_point()+xlab("Depth of Litter")
cover_plot2

