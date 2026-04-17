#### KNN #########
###### k-nearest neighbor (KNN)
my.ad<-read.csv("Advertising.csv")
### new scenario TV=100, Radio=50, Newspaper =25

train.X = my.ad[,2:4]
train.Y = my.ad[,5]

test.X = data.frame(TV=100, Radio=50, Newspaper =25)

###
install.packages("FNN")
library(FNN)
?knn.reg
knn.pred.k1=knn.reg(train.X,my.ad[1,2:4],train.Y,k=1)
knn.pred.k1

knn.pred.k3=knn.reg(train.X,test.X,train.Y,k=3)
knn.pred.k3

## use the first 190 rows as training data; 
## use the remaining as testing data

train.X = my.ad[1:190,2:4]
test.X = my.ad[191:200,2:4]
train.Y = my.ad[1:190,5]
test.Y= my.ad[191:200,5]

knn.pred=knn.reg(train.X,test.X,train.Y,k=3)
names(knn.pred)

### change data type

sqrt(mean((knn.pred$pred - test.Y)^2))

### another way to do it
attach(my.ad)
train.X = cbind(TV,Radio,Newspaper)[1:190,]
test.X = cbind(TV,Radio,Newspaper)[191:200,]
train.Y = Sales[1:190]
test.Y= Sales[191:200]
test.Y

knn.pred2=knn.reg(train.X,test.X,train.Y,k=2)
names(knn.pred2)

sqrt(mean((knn.pred2$pred - test.Y)^2))

#################


#### in-class exercise: GMAT, GPA
GMAT<-c(560,540,520,580,520,620,660,630,550,550,600,537)
GPA<-c(3.20,3.44,3.70,3.10,3.00,4.00,3.38,3.83,2.67,2.75,2.33,3.75)

library(FNN)
GPA.predict <- knn.reg(data.frame(GMAT), data.frame(GMAT.test=540), GPA, k=1)
GPA.predict$pred

## interesting observation
## why?
## how


### linear model
lm.GPA <- lm(GPA~GMAT)
GPA.predict.lm <- predict(lm.GPA, data.frame(GMAT=540))
GPA.predict.lm



##################
##KNN anlaysis####
## classification

library(ISLR)
attach(Smarket)
train=(Year<2005)

library(class)
train.X=cbind(Lag1,Lag2)[train,]
test.X=cbind(Lag1,Lag2)[!train,]
train.Direction=Direction[train]
Direction.2005=Direction[!train]

nearest1=knn(train.X,test.X,train.Direction,k=1)
nearest1

table(nearest1,Direction.2005)
mean(nearest1==Direction.2005)

set.seed(99)
nearest3=knn(train.X,test.X,train.Direction,k=2)
mean(nearest3==Direction.2005)
s