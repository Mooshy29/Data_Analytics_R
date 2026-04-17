#HW5
library(ISLR)
head(OJ)
summary(OJ)
dim(OJ)

#a
set.seed(2)
sample(1:1070, 800) -> training #row 1  1070, sample 800
training
OJ[training, ] -> OJ.train # training set: 800 obs
OJ[-training,] -> OJ.test
dim(OJ.test)
dim(OJ.train)

#b
library(tree)
tree(Purchase~., data=OJ, subset=training) -> OJ.tree
plot(OJ.tree)
text(OJ.tree)
summary(OJ.tree)
#has 9 terminal nodes, error rate: 0.1588

#c
plot(OJ.tree)
text(OJ.tree)
#interpret: if true go left if false go right, etc..

#d
#confusion matrix
predict(OJ.tree, newdata=OJ.test, type="class") -> pred.P
table(pred.P,OJ.test$Purchase)
#error rate
(37+15)/(148+37+15+70)
#or
mean(pred.P != OJ.test$Purchase)

#e
prune.misclass(OJ.tree,best=4) ->OJ.tree.2
plot(OJ.tree.2)
text(OJ.tree.2)
predict(OJ.tree.2, newdata=OJ.test, type="class") -> pred.P.2
#error
mean(pred.P.2 != OJ.test$Purchase)

#f
#model is a little bit worse after prune

