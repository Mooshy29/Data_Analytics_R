#HW 2 Thomas S Zhang 
#Q1 (put all numbers here)
c(560,540,520,580,520,620,660,630,550,550,600,537) -> GMAT #create variable and call it GMAT, we are creating our own spreadsheet
c(3.2,3.44,3.7,3.10,3.00,4.00,3.38,3.83,2.67,2.75,2.33,3.75) -> GPA
#a)
lm(GPA~GMAT) -> Q1
summary(Q1)

#b)
fitted(Q1)[2]

#c)
summary(Q1)

#Q2
#answers on docx file

#Q3
set.seed(1)

#a)
rnorm(n=100, mean=0, sd=1) -> x
x

#b)
rnorm(100,0,0.5) -> e
e
#c)
y=-1+0.5*x+e
y
length(y)

#d
plot(y~x)

#e
lm(y~x) -> Q3e
summary(Q3e)

#f
x2=x^2
lm(y~x+x2) -> Q3f
summary(Q3f)

#g generate a new e (with less noise)
rnorm(100,0,0.1)-> newe #sd here should be lower than 0.5
newe
y=-1+0.5*x+newe
y
lm(y~x) -> Q3g
summary(Q3g)

#h
rnorm(100,0,0.8)-> newe2
newe2
y2=-1+0.5*x+newe2
y2
lm(y2~x) -> Q3h
summary(Q3h)

#i
confint(Q3h) #CI for "more noise"
confint(Q3g) #CI for "less noise"
confint(Q3e) #CI of original
