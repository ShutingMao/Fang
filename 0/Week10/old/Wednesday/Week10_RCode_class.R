getwd()
setwd("C:/Users/gracekim/Documents/R/Biostat203A/Week10/")


####10.1#########################

#load the dataset: 
#https://cran.r-project.org/web/packages/tm/vignettes/tm.pdf

install.packages("pdftools")
library(pdftools)

install.packages("stringr")
library(stringr) 

install.packages("rvest")
library(rvest) 

install.packages("tm")
library(tm)
install.packages("SnowballC")
library(SnowballC)

install.packages("wordcloud")
library(wordcloud)
install.packages("RColorBrewer")
library(RColorBrewer)

library(tm)
require(Matrix)

#For simple examples VectorSource is quite useful, as it can create a corpus from character vectors, e.g.:
docs <- c("This is a text.", "This another one.")
VCorpus(VectorSource(docs))

txt <- system.file("texts", "txt", package = "tm")
(ovid <- VCorpus(DirSource(txt, encoding = "UTF-8"), readerControl = list(language = "lat")))
writeCorpus(ovid)

reut21578 <- system.file("texts", "crude", package = "tm")
reuters <- VCorpus(DirSource(reut21578, mode = "binary"), readerControl = list(reader = readReut21578XMLasPlain))

reuters <- tm_map(reuters, stripWhitespace)
reuters <- tm_map(reuters, content_transformer(tolower))
reuters <- tm_map(reuters, removeWords, stopwords("english"))
reuters <- tm_map(reuters, stemDocument)


#Creating the Bag of Words model

dtm = DocumentTermMatrix(reuters)
dtm = removeSparseTerms(dtm, 0.98)
dataset = as.data.frame(as.matrix(dtm))


library(tm)
#dtm = removeSparseTerms(dtm, 0.999)
dataset = as.matrix(dtm)
v = sort(colSums(dataset), decreasing=TRUE)
myNames = names(v)
d = data.frame(word=myNames,freq=v)
head(d)
dtm.frequent <- removeSparseTerms(dtm, 0.999)
str(dtm.frequent)

library(wordcloud)
library(RColorBrewer)
wordcloud(d$word, colors=c(3,4),random.color=FALSE, d$freq, min.freq=30)
wordcloud(d$word, colors=c(3,5),random.color=FALSE, d$freq, min.freq=27)

wordcloud(words = d$word, freq = d$freq, min.freq = 35, max.words=200, random.order=FALSE, rot.per=0.15, colors=brewer.pal(8, "Dark2"))

# word association
View(dtm)


wordsarscov<- findAssocs(dtm,"oil",corlimit=0.05)
wordsarscov


dtm = DocumentTermMatrix(corpus)
dataset$series = factor(dataset$series, levels = c(0, 1))

###########Another Data Set###########-------------------

dataset_original = read.csv(file.choose(), stringsAsFactors = FALSE)
txt<-dataset_original$series 
#new lines 34-35#
corpus = VCorpus(VectorSource(dataset_original$series))
writeCorpus(corpus)

inspect(corpus[1:2])
lapply(corpus[1:2], as.character)
inspect(corpus[1:89])
lapply(corpus[88:89], as.character)


corpus <- tm_map(corpus, stripWhitespace)
corpus <- tm_map(corpus, content_transformer(tolower))
corpus = tm_map(corpus, removeNumbers)
corpus = tm_map(corpus, removePunctuation)
corpus = tm_map(corpus, removeWords, stopwords())
corpus = tm_map(corpus, stemDocument)


#Creating the Bag of Words model

dtm = DocumentTermMatrix(corpus)
dtm = removeSparseTerms(dtm, 0.98)
dataset = as.data.frame(as.matrix(dtm))



###########################

dataset$series = dataset_original$series
#Encoding the target feature as factor

dtm = DocumentTermMatrix(corpus)
dataset$series = factor(dataset$series, levels = c(0, 1))

require(Matrix)
#wordCloud
install.packages("wordcloud")
library(wordcloud)
install.packages("RColorBrewer")
library(RColorBrewer)
#install.packages("wordcloud2")
#library(wordcloud2)


library(tm)
#dtm = removeSparseTerms(dtm, 0.999)
dataset = as.matrix(dtm)
v = sort(colSums(dataset), decreasing=TRUE)
myNames = names(v)
d = data.frame(word=myNames,freq=v)
head(d)
dtm.frequent <- removeSparseTerms(dtm, 0.999)
str(dtm.frequent)

library(wordcloud)
library(RColorBrewer)
wordcloud(d$word, colors=c(3,4),random.color=FALSE, d$freq, min.freq=30)
wordcloud(d$word, colors=c(3,5),random.color=FALSE, d$freq, min.freq=27)

wordcloud(words = d$word, freq = d$freq, min.freq = 7, max.words=200, random.order=FALSE, rot.per=0.15, colors=brewer.pal(8, "Dark2"))

# word association
View(dtm)
wordsarscov<- findAssocs(dtm,"iot",corlimit=0.05)
wordsarscov

wordsarscov<- findAssocs(dtm,"oil",corlimit=0.05)
wordsarscov


wordcovid<- findAssocs(dtm,"covid",corlimit=0.20)
wordcovid

wordspike<- findAssocs(dtm,"spike",corlimit=0.05)
wordspike

wordinform<- findAssocs(dtm,"inform",corlimit=0.10)
wordinform



# findFreqTerms(dtm) # get frequency

# association of words and draw dendrogram
dtm_top <- removeSparseTerms(dtm,sparse=0.97) # distance between 0 and 1
df <- as.data.frame(inspect(dtm_top)) # if inspecting matrix is needed
dscale <- scale(df)
distance <- dist(dscale, method="euclidean") # distance matrix
fit <- hclust(distance, method="complete")
plot(fit)
summary(distance)
summary(fit)
table(distance)
View(df)


# K-Means clustering
# Visualization of view
library(cluster)   
kfit <- kmeans(distance, 4)   # Seems to be 3 clusters from dendrogram
clusplot(as.matrix(distance), kfit$cluster, color=T, shade=T, labels=2, lines=0) 
summary(kfit)
summary(distance)


### STOP  HERE





##########################Extra!!!!!!######################
#10. 1.0. R Speed and Simulating Data
long <- rep(c(1,-1),5000000)

#Non-Vectorized
abs_loop <- function(vec) {
  for(i in 1:length(vec)) {
    if(vec[i] < 0){
      vec[i] <- -vec[i]
    }
  }
  vec
}

system.time(abs_loop(long))

#Vectorized

abs_set <- function(vec) {
  negs <- vec < 0
  vec[negs] <- vec[negs] * -1
  vec
}

system.time(abs_set(long))
system.time(abs(long))

##
change_symbols <- function(vec) {
  for(i in 1:length(vec)) {
    if (vec[i] == "king") {
      vec[i] <- "K10"
    } else if (vec[i] == "queen"){
      vec[i] <- "Q10"
    } else if (vec[i] == "jack"){
      vec[i] <- "J10"
    } else if (vec[i] == "ace"){
      vec[i] <- "A01"
    } else if (vec[i] == "joker"){
      vec[i] <- "J00"
    }
  }
  vec
}

vec <- c("queen","ace","jack","queen","joker","ace","king","ace")

change_symbols(vec)

##
many <- rep(vec,1000000)
length(many)
system.time(change_symbols(many))


change_vec <- function(vec) {
  vec[vec == "king"] <- "K10"
  vec[vec == "queen"] <- "Q10"
  vec[vec == "jack"] <- "J10"
  vec[vec == "ace"] <- "A01"
  vec[vec == "joker"] <- "J00"
  vec
}

change_vec(vec)

#Let's test out the time savings:
system.time(change_vec(many))


##The vectorized code is an order of magnitude faster!

change_vec2 <- function(vec) {
  tb <- c("king" = "K10", "queen" = "Q10", "jack" = "J10",
          "ace" = "A01", "joker" = "J00")
  unname(tb[vec])
}
change_vec2(vec)

system.time(change_vec2(many))


##The Data Science Project
install.packages("tidyverse")
library("tidyverse")


as_tibble(iris)


newtibb <- tibble(
  `:)` = "smile",
  ` ` = "space",
  `2000` = "number"
)
newtibb

class(newtibb)
str(newtibb)
#tribble function makes data entry within R code 
tribble(
  ~x, ~y, ~z,
  "a", 2, 3.6,
  "b", 1, 8.5
)


table3
table1
table2



table1 %>%
  mutate(rate = cases / population * 10000) %>%
  group_by(year) %>%
  summarize(mean=mean(rate))


print(as_tibble(table4a))
print(table4a)

##Making Data Tidy
table4a %>%
  gather(`1999`, `2000`, key = "year", value = "cases")


anx <- read.csv("couples_anx.csv")
head(anx)



anxg<-anx %>%
  gather(`ANX_EXIT_CNVRTD`, `ANX_FU1_CNVRTD`,`ANX_FU2_CNVRTD`, `ANX_FU3_CNVRTD`,`ANX_PRE_CNVRTD`, key = "Visit", value = "ANX")
anxg

anxg1<-anx %>%
  gather(`ANX_EXIT_CNVRTD`:`ANX_PRE_CNVRTD`, key = "Visit", value = "ANX")
head(anxg1)


print(as_tibble(anxg))

table2
table3

table2 %>%
  spread(key=type, value=count)

table3 %>%
  separate(rate, into = c("cases", "population"))

convert = TRUE

print(table3 %>%
        separate(rate, into = c("cases", "population"), sep="/"))
print(table3 %>%
        separate(rate, into = c("cases", "population"), sep="/", convert=TRUE))


table3 %>%
  separate(year, into = c("century", "year"), sep = 2)


septable <- table3 %>%
  separate(year, into = c("century", "year"), sep = 2)

septable

#We can use unite to rejoin the century and year columns that we created in the last example:

septable %>%
  unite(new, century, year, sep = "")


#We could have chosed a different sep value, for instance a dash (-)
septable %>%
  unite(new, century, year, sep = "-")



##Chi-Square Tests in R

chisq.test(x, y = NULL, correct = TRUE,
           p = rep(1/length(x), length(x)), rescale.p = FALSE,
           simulate.p.value = FALSE, B = 2000)

A <- UCBAdmissions[,,1]
A
prop.table(A, margin=2)

chisq.test(A)

chisq.test(A)$observed
chisq.test(A)$expected

D <- c("A","B","C","D","E","F")
multtests <- matrix(NA,nrow=length(D),ncol=2)
for(i in 1:length(D)){
  multtests[i,] <- c(D[i],chisq.test(UCBAdmissions[,,i])$p.value)
}
multtests


COMB <- matrix(c(sum(UCBAdmissions[1,1,]),
                 sum(UCBAdmissions[1,2,]),
                 sum(UCBAdmissions[2,1,]),
                 sum(UCBAdmissions[2,2,])),byrow=T,nrow=2)
colnames(COMB) <- c("Male","Female")
rownames(COMB) <- c("Admitted","Rejected")

COMB

prop.table(COMB,margin=2)
chisq.test(COMB)






