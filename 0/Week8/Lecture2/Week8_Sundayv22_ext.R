
#

install.packages("tidyverse")
install.packages("cluster")
install.packages("factoextra")

library(tidyverse)  # data manipulation
library(cluster)    # clustering algorithms
library(factoextra) # clustering algorithms & visualization
library(dplyr)

getwd()
setwd("C:/Users/hyung/OneDrive/Desktop/Biostat203A/Week8/")


TTrain <- read.table("trainingset2.csv",  sep = ",",  header=T)
TTrain$ROItype[TTrain$matched_ori_abbrv =="eStNL" ] = 1
TTrain$ROItype[TTrain$matched_ori_abbrv =="eBGG" ] = 2
TTrain$ROItype[TTrain$matched_ori_abbrv =="eBNL" ] = 1
TTrain$ROItype[TTrain$matched_ori_abbrv =="eStGG" ] = 3
TTrain$ROItype[TTrain$matched_ori_abbrv =="ePrGG" ] = 4
TTrain$ROItype[TTrain$matched_ori_abbrv =="eStLF" ] = 5
TTrain$ROItype[TTrain$matched_ori_abbrv =="ePrLF" ] = 6

#https://www.r-bloggers.com/2021/04/cluster-analysis-in-r/

TTrain.x <- select(TTrain, X1:X52)
TTrain.y <- select(TTrain, ROItype)
head(TTrain.y )
head(TTrain.x)
mydata <-TTrain
str(mydata)

plot(mydata$ROItype~ mydata$X35, data = mydata)
with(mydata, text(mydata$ROItype~ mydata$X35, labels=mydata$ROItype, pos=4))

z <- TTrain.x 
means <- apply(z,2,mean)
sds <- apply(z,2,sd)
nor <- scale(z,center=means,scale=sds)

distance = dist(nor) # calculating a distance
mydata.hclust = hclust(distance)
plot(mydata.hclust)
plot(mydata.hclust,labels=mydata$matched_ori_abbrv,main='Default from hclust')
plot(mydata.hclust,hang=-1, labels=mydata$matched_ori_abbrv ,main='Default from hclust')
plot(mydata.hclust,hang=-7, labels=mydata$matched_ori_abbrv ,main='Default from hclust')

mydata.hclust<-hclust(distance,method="average") 
plot(mydata.hclust,hang=-1) 

member = cutree(mydata.hclust,25) #Cluster membership
table(member)

aggregate(nor,list(member),mean)

aggregate(mydata[1:52],list(member),mean)

table(member, mydata$matched_ori_abbrv)

library(cluster)
plot(silhouette(cutree(mydata.hclust,10), distance))

#Scree Plot
wss <- (nrow(nor)-1)*sum(apply(nor,2,var))
for (i in 2:20) wss[i] <- sum(kmeans(nor, centers=i)$withinss)
plot(1:20, wss, type="b", xlab="Number of Clusters", ylab="Within groups sum of squares")


set.seed(123)
kc<-kmeans(nor,3)
kc

ot<-nor
datadistshortset<-dist(ot,method = "euclidean")
hc1 <- hclust(datadistshortset, method = "complete" )
pamvshortset <- pam(datadistshortset,4, diss = FALSE)
clusplot(pamvshortset, shade = FALSE,labels=2,col.clus="blue",col.p="red",span=FALSE,main="Cluster Mapping",cex=1.2)

###regression
head(TTrain)
TTrain2<-mutate(TTrain, lnROItype=log(ROItype))
TTrain21<-select(TTrain, X1:X52)
TTrain22<-select(TTrain2, lnROItype)
TTrain3 <- cbind(TTrain22, TTrain21)
modela <- lm(lnROItype ~ ., data=TTrain3)
summary(modela)
step(modela) #basic R

#install.packages("olsrr")
library(olsrr)
# p-criteria
olsb <- ols_step_backward_p(modela, prem=0.10)
olsb
plot(olsb)

olsf <- ols_step_forward_p(modela, penter=0.15)
olsf



# aic-criteria
olsbc <- ols_step_backward_aic(modela)
olsbc
plot(olsbc)
olsfc <- ols_step_forward_aic(modela)
#olsfc <- ols_step_forward_aic(modela, details=TRUE)
olsfc
plot(olsfc)

#both : forward & backword
olsfb <- ols_step_both_p(modela, penter=0.05, prem =0.05)
olsfb

# all possible model, and compare, but slow 2^(# of parameters)
modcomp<-ols_step_all_possible(modela)
as.data.frame(modcomp)
modcomp


# run for subset, takes time to run
modcompsub<-ols_step_best_subset(modela)
as.data.frame(modcompsub)
plot(modcompsub)
modcompsub

####Logistic approach
## 
TTrain$ROItype2[TTrain$matched_ori_abbrv =="eStNL" ] = 0
TTrain$ROItype2[TTrain$matched_ori_abbrv =="eBGG" ] = 0
TTrain$ROItype2[TTrain$matched_ori_abbrv =="eBNL" ] = 0
TTrain$ROItype2[TTrain$matched_ori_abbrv =="eStGG" ] = 0
TTrain$ROItype2[TTrain$matched_ori_abbrv =="ePrGG" ] = 1
TTrain$ROItype2[TTrain$matched_ori_abbrv =="eStLF" ] = 0
TTrain$ROItype2[TTrain$matched_ori_abbrv =="ePrLF" ] = 1

#DM
head(TTrain)
TTraing21<-select(TTrain, X1:X52)
TTraing22<-select(TTrain, ROItype2)
TTraing3 <- cbind(TTraing22, TTraing21)
# Assume df is your original dataset
library(caret)
# Stratified split based on Species
set.seed(123)
train_index <- createDataPartition(TTraing3$ROItype2, p = 0.5, list = FALSE)
# Split the data
TTraing31 <- TTraing3[train_index, ]
TTraing30 <- TTraing3[-train_index, ]
# Check distribution
table(TTraing31$ROItype2)
table(TTraing30$ROItype2)



modelg <- glm(ROItype2 ~ ., data=TTraing31, family = binomial)
summary(modelg)

# check non-linearity 
modelgl <- mgcv::gam(ROItype2 ~ s(X1) + s(X2) +s(X3) + s(X5:X10) + s(X12:X14) +s(X16) + s(X21:X25)
                    +s(X27) + s(X35) + s(X36) + s(X38) + s(X47) + s(X50) +s(X51), data=TTraing31, family = binomial)

modelgl <- mgcv::gam(ROItype2 ~ s(X47), data=TTraing3, family = binomial)
plot(modelgl)

modelgl2 <- glm(ROItype2 ~ X2 + X3+ X5+X6+X7+X8+X9+X10 + X12+X13+X14+ X16+ X21+X22+X23+X24+X25+
                     X27  + X36 + X38 + X47 +X50 + X51, data=TTraing31, family = binomial)

summary(modelgl2)

library("MASS")
m.back= step(modelgl2, direction="backward", scope = ~ X2 + X3+ X5+X6+X7+X8+X9+X10 + X12+X13+X14+ X16+ X21+X22+X23+X24+X25+
               X27  + X36 + X38 + X47 +X50 + X51)

## model fit to new data
x <-TTraing31
TTraing30$pm.all= predict(modelgl2, type="response", newdata=TTraing30)
TTraing30$back = predict(m.back, type="response", newdata=TTraing30)
head(TTraing30)

install.packages("ROCR")
library(ROCR)

ROC.01 = prediction(TTraing30$pm.all, TTraing30$ROItype2)
ROC.01.PERF = performance(ROC.01, "tpr", "fpr")
plot(ROC.01.PERF)
plot(ROC.01.PERF, colorize=TRUE, print.cutoffs.at=seq(0,1,0.1), text.adj=c(-0.2, 1.7))
abline(a=0, b=1)

auc.01= as.numeric(performance(ROC.01, "auc")@y.values)
auc.01

ROC.02 = prediction(TTraing30$back, TTraing30$ROItype2)
ROC.02.PERF = performance(ROC.02, "tpr", "fpr")
plot(ROC.02.PERF)
plot(ROC.02.PERF, colorize=TRUE, print.cutoffs.at=seq(0,1,0.1), text.adj=c(-0.2, 1.7))
abline(a=0, b=1)

auc.02= as.numeric(performance(ROC.02, "auc")@y.values)
auc.02



########## clustering, unsupervise ...
set.seed(111042)
head(TTraing21)
library("dtplyr")
t31_clussters<-kmeans(TTraing21, 10)
str(t31_clussters)
table(t31_clussters$cluster)
table(t31_clussters$centers)

dis = dist(TTraing21)
sil = silhouette(t31_clussters$cluster, dis)
summary(sil)
plot(sil)
table(t31_clussters$cluster,TTrain.y$ROItype )

par(mfrow=c(1, 1), mar=c(4, 4, 4, 2))
myColors <- c("darkblue","red","green","brown","pink","purple","yellow", "blue", "lightblue", "lightgreen")
barplot(t(diz_clussters$centers), beside = TRUE, xlab="cluster",
        ylab="value", col = myColors)
legend("top", ncol=2, legend = c("F1", "F2", "F3","F4", "F5", "F6", "F7", "F8", "F9", "F10"), fill = myColors)

TTrain$clusters<-t31_clussters$cluster
require(ggplot2)
ggplot(TTrain, aes(ROItype, X52), main="Factors") +
  geom_point(aes(colour = factor(clusters), shape=factor(clusters), stroke =
                   0.5), alpha=1) +
  theme_bw(base_size=25) +
  geom_text(aes(label=ifelse(clusters%in%1, as.character(clusters), ''), hjust=2, vjust=2, colour = factor(clusters)))+
  geom_text(aes(label=ifelse(clusters%in%2, as.character(clusters), ''), hjust=-2, vjust=2, colour = factor(clusters)))+
  geom_text(aes(label=ifelse(clusters%in%3, as.character(clusters), ''), hjust=2, vjust=-1, colour = factor(clusters))) +
  guides(colour = guide_legend(override.aes = list(size=3))) +
  theme(legend.position="top")