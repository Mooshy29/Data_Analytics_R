#HW3
#Q1
#a
set.seed(100)
rnorm(100) -> x
x

set.seed(200)
rnorm(100) -> e
e

#b
y=3+2*x+1*x^2+0.5*x^3+e
y

x2=x^2
x3=x^3
x4=x^4
x5=x^5
x6=x^6
x7=x^7
x8=x^8
x9=x^9
x10=x^10

#c
data.frame(x,x2,x3,x4,x5,x6,x7,x8,x9,x10,y) -> Q1.data
head(Q1.data)

#cp
library(leaps)
regsubsets(y~., data = Q1.data, nvmax=10) ->Q1.b
summary(Q1.b) -> Q1.sum.b
names(Q1.sum.b)
which.min(Q1.sum.b$cp)
coef(Q1.b, 3)
plot(Q1.sum.b$cp)

#BIC
which.min(Q1.sum.b$bic)
coef(Q1.b, 3)
plot(Q1.sum.b$bic)

#adjusted r-squared
which.max(Q1.sum.b$adjr2)
coef(Q1.b,8)
plot(Q1.sum.b$adjr2)

#coefficients
coef(Q1.b, 3)
coef(Q1.b, 3)
coef(Q1.b,8)


#d
#forward
Q1.fwd <- regsubsets(y ~ ., data = Q1.data, nvmax = 10, method = "forward")
Q1.sum.fwd <- summary(Q1.fwd)
#CP
which.min(Q1.sum.fwd$cp)
plot(Q1.sum.fwd$cp)
#BIC
which.min(Q1.sum.fwd$bic)
plot(Q1.sum.fwd$bic)
#adjr2
which.max(Q1.sum.fwd$adjr2)
plot(Q1.sum.fwd$adjr2)
#coef
coef(Q1.fwd, 3)
coef(Q1.fwd, 3)
coef(Q1.fwd,8)

#backward
Q1.bwd <- regsubsets(y ~ ., data = Q1.data, nvmax = 10, method = "backward")
Q1.sum.bwd <- summary(Q1.bwd)
which.min(Q1.sum.bwd$cp)
which.min(Q1.sum.bwd$bic)
which.max(Q1.sum.bwd$adjr2)
plot(Q1.sum.bwd$cp)
plot(Q1.sum.bwd$bic)
plot(Q1.sum.bwd$adjr2)

coef(Q1.bwd, 8)
coef(Q1.bwd, 4)
coef(Q1.bwd,8)


#Q2 

library(MASS)
head(Boston)
dim(Boston)

library(leaps)
regsubsets(medv~., data=Boston, nvmax = 13) -> BB #bb = boston best
summary(BB)

lm(medv~rm+ptratio+lstat, data=Boston) -> lm.Boston
summary(lm.Boston)
# Is your model significant?  Yes small p value
#How much variability can be explained by this linear model. (R-Squared)

#part c 
#Perform forward and backward stepwise subset selection
regsubsets(medv~., data=Boston, nvmax=13, method = 'forward') -> BB.f
regsubsets(medv~., data=Boston, nvmax=13, method = 'backward') -> BB.b
# Find the models with seven
predictors
coef(BB,7)
coef(BB.f,7)
coef(BB.b,7)
# If different, does the stepwise subset selection lose much in terms of proportion of variability explained by the model?
#R-squared
summary(BB) -> sum.BB
names(sum.BB)
sum.BB$rsq[7]

summary(BB.f) -> sum.BB.f
names(sum.BB.f)
sum.BB.f$rsq[7]


summary(BB.b) -> sum.BB.b
names(sum.BB.b)
sum.BB.b$rsq[7]
