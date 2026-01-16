TTrain <- read.table("I:/gracekim/Public/IPFPD_HRCTPred10063/STP/train/trainingset2.csv",  sep = ",",  header=T)


str(TTrain)
table(TTrain$matched_ori_abbrv)
TTrain$ROItype[TTrain$matched_ori_abbrv =="eStNL" ] = 1
TTrain$ROItype[TTrain$matched_ori_abbrv =="eBGG" ] = 2
TTrain$ROItype[TTrain$matched_ori_abbrv =="eBNL" ] = 1
TTrain$ROItype[TTrain$matched_ori_abbrv =="eStGG" ] = 3
TTrain$ROItype[TTrain$matched_ori_abbrv =="ePrGG" ] = 4
TTrain$ROItype[TTrain$matched_ori_abbrv =="eStLF" ] = 5
TTrain$ROItype[TTrain$matched_ori_abbrv =="ePrLF" ] = 6

install.packages("ggplot2")
install.packages("dplyr")
install.packages("glmnet")

library(ggplot2)
library(dplyr)
library(glmnet)

TTrain.x <- as.matrix(subset(TTrain, select = c(X1:X52))) 
TTrain.y <- as.matrix(subset(TTrain, select = c(ROItype))) 

#mymatrix <- as.matrix( as.matrix(mydataframe)

class(TTrain )
class(TTrain.x )

set.seed(10101)
cvfit = cv.glmnet(TTrain.x, TTrain.y, family = "multinomial")

plot(cvfit)
title("Multinomial Family", line = 2.5)

coef(cvfit)
predict(cvfit, newx = TTrain.x[1:5, ], s = "lambda.min")



# correlation
install.packages("ggcorrplot")
library(ggcorrplot)

corr <- round(cor(TTrain.x), 1)
head(corr[, 1:6])
ggcorrplot(corr)