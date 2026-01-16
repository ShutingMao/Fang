install.packages("ggplot2")
library("ggplot2")
# Lasso
#regularization (or shrinkage) to reduce the number of parameters
install.packages("glmnet")
library(glmnet)
require(stats) # for lowess, rpois, rnorm
require(graphics)
#-------------------
#observations
n <- 100  #training
n0 <- 25  #testing

#regressors
k <- 75

#------------------
# generate covariates and error series
e <- rnorm(n)
x <- matrix(rnorm(n*k), nrow=n, ncol=k)

e0 <- rnorm(n0)
x0 <- matrix(rnorm(n0*k), nrow=n0, ncol=k)


# first 5 coefficents are non-zeros
b0 <- exp(-(1:k)/2)
b0 <- 5*b0*(b0>0.05)
qplot(1:k, b0)

# generate y series
y <- x%*%b0 + e
y0 <- x0%*%b0 +e0

#------------------
#OLS estimates

ols <- lm(y ~x)
summary(ols)
ols.y0hat <- cbind(1+0*x0[,1],x0)%*%(as.matrix(coef(ols)))
ols.mspe <- sum((y0-ols.y0hat)^2)/n0
ols.mspe

#--------------------
# Ridge regression

ridge.reg <- glmnet(x, y, alpha=0, family ='gaussian')
print(ridge.reg)
plot(ridge.reg)
#coef(ridge.reg)

ridge.cv <-cv.glmnet(x,y, alpha=0)
#plot(ridge.cv)
ridge.cv.coef <- coef(ridge.cv)
ridge.cv.coef

ridge.optlam <-ridge.cv$lambda.min
ridge.optlam
log(ridge.optlam)

ridge.cv.optlam.coef <- coef(ridge.cv, s=ridge.optlam)

ridge.y0hat <- cbind(1+0*x0[,1],x0)%*%(as.matrix(ridge.cv.coef))
ridge.mspe <- sum((y0-ridge.y0hat)^2/n0)
ridge.mspe

ridge.y0hat.optlam <- cbind(1+0*x0[,1],x0)%*%(as.matrix(ridge.cv.optlam.coef))
ridge.mspe.optlam <- sum((y0-ridge.y0hat.optlam)^2/n0)
ridge.mspe.optlam

#MSPE comparison
cbind(ols.mspe, ridge.mspe, ridge.mspe.optlam)

#summary of coefficients
cbind(c(0,b0), coef(ols), ridge.cv.coef, ridge.cv.optlam.coef)
colSums(cbind(c(0,b0), coef(ols), ridge.cv.coef, ridge.cv.optlam.coef))
colSums(cbind(c(0,b0), coef(ols), ridge.cv.coef, ridge.cv.optlam.coef)!=0)


#------------------------------------
# Lasso regression


lasso.reg <- glmnet(x, y, alpha=1, family ='gaussian')
print(lasso.reg)
plot(lasso.reg)
#coef(ridge.reg)

lasso.cv <-cv.glmnet(x,y, alpha=1)
#plot(ridge.cv)
lasso.cv.coef <- coef(lasso.cv)
lasso.cv.coef

lasso.optlam <-lasso.cv$lambda.min
lasso.optlam
log(lasso.optlam)

lasso.cv.optlam.coef <- coef(lasso.cv, s=lasso.optlam)

lasso.y0hat <- cbind(1+0*x0[,1],x0)%*%(as.matrix(lasso.cv.coef))
lasso.mspe <- sum((y0-lasso.y0hat)^2/n0)
lasso.mspe

lasso.y0hat.optlam <- cbind(1+0*x0[,1],x0)%*%(as.matrix(lasso.cv.optlam.coef))
lasso.mspe.optlam <- sum((y0-lasso.y0hat.optlam)^2/n0)
lasso.mspe.optlam

#MSPE comparison
cbind(ols.mspe, lasso.mspe, lasso.mspe.optlam)

#summary of coefficients
cbind(c(0,b0), coef(ols), lasso.cv.coef, lasso.cv.optlam.coef)
colSums(cbind(c(0,b0), coef(ols), lasso.cv.coef, lasso.cv.optlam.coef))
colSums(cbind(c(0,b0), coef(ols), lasso.cv.coef, lasso.cv.optlam.coef)!=0)


#------------------------
# elastic net regression
elnet.reg <- glmnet(x,y, alpha=0.5, family="gaussian")
print(elnet.reg)
#plot(elnet.reg)

elnet.cv <- cv.glmnet(x,y, alpha=0.5, family="gaussian")
#print(elnet.cv)
#plot(elnet.cv)
elnet.cv.coef <- coef(elnet.cv)
elnet.cv.coef


elnet.optlam <-elnet.cv$lambda.min
elnet.optlam
log(elnet.optlam)

elnet.cv.optlam.coef <- coef(elnet.cv, s=elnet.optlam)

elnet.y0hat <- cbind(1+0*x0[,1],x0)%*%(as.matrix(elnet.cv.coef))
elnet.mspe <- sum((y0-elnet.y0hat)^2/n0)
elnet.mspe

elnet.y0hat.optlam <- cbind(1+0*x0[,1],x0)%*%(as.matrix(elnet.cv.optlam.coef))
elnet.mspe.optlam <- sum((y0-elnet.y0hat.optlam)^2/n0)
elnet.mspe.optlam

#MSPE comparison
cbind(ols.mspe, elnet.mspe, elnet.mspe.optlam)

#summary of coefficients
cbind(c(0,b0), coef(ols), elnet.cv.coef, elnet.cv.optlam.coef)
colSums(cbind(c(0,b0), coef(ols), elnet.cv.coef, elnet.cv.optlam.coef))
colSums(cbind(c(0,b0), coef(ols), elnet.cv.coef, elnet.cv.optlam.coef)!=0)

#------------------------
install.packages("e1071")
library(tidyverse)
library(e1071)
set.seed(1)

x2 <- matrix(rnorm(20*2), ncol=2)
y2 <- c(rep(-1, 10), rep(1, 10))
x2[y=1, ] <- x2[y2=1, ] +3
train_data <- data.frame(x2,y2)
train_data$y2 <- as.factor(y2)

X1 <-x2[,1]
X2 <-x2[,2]
ggplot(train_data, aes(x=X1, y=X2, color=y2))+geom_point(size=2)+labs(title="Binary Response")+theme(legend.position="top")

m <- svm (
  y2 ~ . ,
  data = train_data,
  kernel= "linear",
  type = "C-classification",
  cost = 10,
  scale= FALSE    #standarize a feature
)
plot(m, train_data)

m$index
summary(m)

m <- svm (
  y2 ~ . ,
  data = train_data,
  kernel= "radial",
  type = "C-classification",
  cost = 1,
  scale= FALSE
)
plot(m, train_data)

m$index
summary(m)

##-------tune
m_tune <- tune(
   svm,
   y2 ~. ,
   data = train_data,
  kernel= "linear",
  type = "C-classification",
  ranges = list(cost=c(0.001, 0.01, 0.1, 1, 5, 10)),
  scale= FALSE
  )
summary(m_tune)
  
m_best <-m_tune$best.model  
summary(m_best)

#------other kernels polynomial, radial, sigmoid

m3_tune <- tune(
  svm,
  y2 ~. ,
  data = train_data,
  kernel= "polynomial",
  type = "C-classification",
  ranges = list(cost=c(0.001, 0.01, 0.01, 0.1, 1, 5, 10)),
  degree= c(1, 2, 3)
)
summary(m3_tune)

m3_best <-m3_tune$best.model  
summary(m3_best)

plot(m3_best, train_data)

#----
m_best <-m_tune$best.model  
summary(m_best)

#------other kernels polynomial, radial, sigmoid

mr_tune <- tune(
  svm,
  y2 ~. ,
  data = train_data,
  kernel= "radial",
  type = "C-classification",
  ranges = list(cost=c(0.001, 0.01, 0.01, 0.1, 1, 5, 10),
                gamma=c(0.5, 1, 2, 3)),
  )
summary(mr_tune)

mr_best <-mr_tune$best.model  
summary(mr_best)

plot(mr_best, train_data)

