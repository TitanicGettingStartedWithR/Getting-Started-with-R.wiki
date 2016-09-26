library(MASS)
library(pROC)
library(randomForest)
library(caret)
set.seed(123)
setwd('/Users/RichardChen/Desktop')
fulldata=read.csv('train.csv',header=TRUE,na.strings = '')
summary(fulldata) #fulldata$Sex=ifelse(fulldata$Sex=='male',1,0)
fulldata=fulldata[-c(1,4,9,11)]
summary(fulldata)
data=na.omit(fulldata)

data$Survived=as.factor(data$Survived)
data$Pclass=as.factor(data$Pclass)
data$Sex=as.factor(data$Sex)
data$Embarked=as.factor(data$Embarked)

samplesize=floor(0.6 * nrow(data))
train_ind = sample(seq_len(nrow(data)), size = samplesize)
train=data[train_ind, ]
test=data[-train_ind, ]

head(train)
pairs(~.,data=train)
logit=glm(Survived~.,data=train,family=binomial)
summary(logit)

step = stepAIC(logit, direction="both")
step$anova

pre=predict(step,test,type="response")
roccurve=roc(test$Survived, pre)
plot(roccurve)
coords(roccurve,x='best')
pre=ifelse(pre>0.5337720,1,0)
confusionMatrix(pre,test$Survived)

randomF=randomForest(Survived~.,data=train,importance=TRUE,ntree=2000)
varImpPlot(randomF)
pre2=predict(randomF,test)
confusionMatrix(pre2,test$Survived)

LDA=lda(Survived~.,data=train)
pre3=predict(LDA,test)
confusionMatrix(pre3$class,test$Survived)
histogram(train$Fare)
qqnorm(train$Fare)
qqline(train$Fare)