#HW4

#Q1a
H <- 40      # hours studied
G <- 3.5     #GPA
q <- -6 + 0.05 * H + 1 * G        # linear predictor
p <- exp(q) / (1 + exp(q))
p

#Q1b
#Given GPA is 3.5
Gb <- 3.5

# When p = 0.5, left hand side becomes 0, so 0=−6+0.05HTarget+Gb
(6 - Gb) / 0.05 -> HTarget  
HTarget

#Q2
#a
library(ISLR)
head(Weekly)       
summary(Weekly)
plot(Today~Lag1, data=Weekly)

#b
glm(Direction~ Lag1+Lag2+Lag3+Lag4+Lag5+Volume, data=Weekly, family=binomial)->Q2
summary(Q2)
#Lag2 is significant

#c
predict(Q2, type="response")-> p.prob #(predicted probability)
dim(Weekly)

rep("Down", 1089) -> pred.d
pred.d[p.prob>0.5] = "Up"

table(pred.d, Weekly$Direction)
(54+557)/1089
mean(pred.d == Weekly$Direction)

#Mistake type: Predicting Up when the market actually goes Down (False Positive)
#Because the model predicts Up, it never catches any Down days.


#part d
training <- Weekly$Year <= 2008
Weekly[!training,] -> Weekly.test
head(Weekly.test)
Weekly.test$Direction -> D.test

glm(Direction~Lag2, data=Weekly, subset = training, family=binomial) ->Q2.d
summary(Q2.d)

predict(Q2.d, newdata=Weekly.test,type="response")-> p.prob.d
p.prob.d
ifelse(p.prob.d>0.5,"Up","Down")->p.D
table(p.D, D.test)
mean(p.D == D.test)
