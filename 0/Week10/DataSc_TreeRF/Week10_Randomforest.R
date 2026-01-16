####---
#installed.packages("ggplot2")
install.packages("MASS")
install.packages("randomForest")

# I had an error in running randomForest
#https://cran.rstudio.com/bin/windows/contrib/4.4/
#download directly and copy over my R libarary
#C:\Users\gracekim\AppData\Local\Programs\R\R-4.4.2\library
# Random forest 
library(ggplot2)  
library(dplyr)

library(randomForest) 
rfNews()
#--- data from UCI

# https://archive.ics.uci.edu/dataset/45/heart+disease


data <- read.csv("C:/Users/gracekim/Documents/heart+disease/processed.cleveland.data", header=FALSE, sep = ",")

head(data)

colnames(data) <- c(
  "age", "sex",  "cp", "trestbps", "chol", "fbs", 
 "restecg", "thalach", "exang",  "oldpeak",
 "slope", "ca", "thal", "hd" )

str(data)

data[data$sex==0,]$sex <- "F"
data[data$sex==1,]$sex <- "M"
data$sex <- as.factor(data$sex)
data$cp <- as.factor(data$cp)
data$fbs <- as.factor(data$fbs)
data$exang <- as.factor(data$exang)
data$slope <- as.factor(data$slope)
data$slope <- as.factor(data$slope)

data$ca <- as.integer(data$ca)
data$ca <- as.factor(data$ca)
data$thal <- as.integer(data$thal)
data$thal <- as.factor(data$thal) # 3 = normal; 6 = fixed defect; 7 = reversable defect
data$hd <- ifelse(test=data$hd ==0, yes ="Healthy", no="Unhealthy")
data$hd <- as.factor(data$hd)
table(data$hd, data$thal )

str(data)  

###end of data labe/DM########

set.seed(71)
data.imputed <- rfImpute(hd ~ ., data=data, iter=6)

model <- randomForest(hd ~ . , data=data.imputed, proximity =TRUE)

oob.error.data <- data.frame(
  Trees =rep(1:nrow(model$err.rate), times=3),
  Type = rep(c("OOB", "Healthy", "Unhealthy"), each=nrow(model$err.rate)),
  Error = c(model$err.rate[, "OOB"],
            model$err.rate[, "Healthy"],
            model$err.rate[, "Unhealthy"])
            )

ggplot(data=oob.error.data, aes(x=Trees, y=Error)) + geom_line(aes(color=Type))


oob.values <- vector(length=10)
for(i in 1:10){
  temp.model <- randomForest(hd ~ ., data=data.imputed, mtry=i, ntree=1000)
  oob.values[i] <-temp.model$err.rate[nrow(temp.model$err.rate), 1]
}


tail(temp.model$err.rate)

oob.error.data <- data.frame(
  Trees =rep(1:nrow(model$err.rate), times=3),
  Type = rep(c("OOB", "Healthy", "Unhealthy"), each=nrow(model$err.rate)),
  Error = c(model$err.rate[, "OOB"],
            model$err.rate[, "Healthy"],
            model$err.rate[, "Unhealthy"])
)

ggplot(data=oob.error.data, aes(x=Trees, y=Error)) + geom_line(aes(color=Type))


distance.matrix <- dist(1-model$proximity)

mds.stuff <- cmdscale(distance.matrix, eig=TRUE, x.ret=TRUE)
mds.var.per <- round(mds.stuff$eig/sum(mds.stuff$eig)*100, 1)
mds.values <- mds.stuff$points

mds.data <-data.frame(Sample=rownames(mds.values),
                      X=mds.values[,1],
                      Y=mds.values[,2],
                      Status=data.imputed$hd)

ggplot(data=mds.data, aes(x=X, y=Y, label=Sample))+ geom_text(aes(color=Status)) +
   theme_bw() + 
  xlab(paste("MDS1`- ", mds.var.per[1], "%", sep="")) +
  ylab(paste("MDS2 - ", mds.var.per[2], "%", sep="")) +
  ggtitle("MDS plot using (1-Random Forest Proximities)")

head(mds.data)
out=filter(mds.data, mds.data$Status=="Healthy")
out=filter(out,  out$X < -1.8)

