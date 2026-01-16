

getwd()
#output:  "C:/Users/hyung/OneDrive/Documents"



install.packages(c("maps", "mapproj"))
library(maps)
library(mapproj)
#source("census-app/helpers.R")

setwd("C:/Users/hyung/OneDrive/Desktop/Biostat203A/Week7")
source("C:/Users/hyung/OneDrive/Desktop/Biostat203A/Week7/census-app/helpers.R")

counties <- readRDS("C:/Users/hyung/OneDrive/Desktop/Biostat203A/Week7/census-app/data/counties.rds")
str(counties)
head(counties)

percent_map(counties$white, "darkgreen", "% White")
percent_map(counties$black, "darkorange", "% Black")

summary(counties$black)
boxplot(counties$hispanic, las = 2)
boxplot(scale(counties$hispanic), las = 2)


require(compiler) 
 require(lme4)
require(MASS)
require(corpcor) 

# run cmpfun from https://stats.oarc.ucla.edu/r/codefragments/mesimulation/

hgraph(counties)

counties2 <-counties[, -1]
head(counties2)
hgraph(counties2)

counties3 <-counties2[, -1]
head(counties3)
hgraph(counties3)

counties2 <-counties[, -1]
hgraph(counties)







#reshape2 using melt

counties4 <-counties[, -2]
head(counties4)


install.packages("reshape2")
library(reshape2)
data_long <- melt(counties4,
        # ID variables - all the variables to keep but not split apart on
    id.vars=c("name"),
        # The source columns
    measure.vars=c("white", "black", "hispanic", "asian" ),
        # Name of the destination column that will identify the original
        # column that the measurement came from
    variable.name="race",
    value.name="ppercent"
)

head(data_long)


boxplot(ppercent ~ race, data = data_long, ylab = "Percent per County (%)")




#reshape
install.packages("tidyr")
library(tidyr)

data_long2 <- gather(counties4, condition, measurement, white:asian, factor_key=TRUE)

boxplot(measurement ~ condition, data = data_long2, ylab = "Percent per County, %")




