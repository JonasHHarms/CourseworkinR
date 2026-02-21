####################################################
#### Lab 2.3 #######################################
####################################################


#create a vector with 4 specific data points
x <- c(1,3,2,5)
x


#create two vectors with 3 specific data points - the former x-vector will be overwritten
x = c(1,6,2)
y = c(1,4,3)

#print the vectors
x
y

#show length of the vector
length(x)
length(y)

#add two vectors and print result
x+y

#add two vectors, store as vector z and print result
z=x+y
z


#list of all objects
ls()
#remove objects
rm(x,y)
rm(z)
#try again - should be empty
ls()

#remove all objects
rm(list=ls())

#create a matrix
x=matrix(data=c(1,2,3,4), nrow=2, ncol=2)
x=matrix(c(1,2,3,4),2,2)
x
#distribute by row
matrix(c(1,2,3,4),2,2,byrow=TRUE)

#math with matrices
sqrt(x)
x^2

#creating random variables
#vector with n values drawn from a normally distributed with mean=0 and sd=1
x=rnorm(50)
rnorm(1)
rnorm(1)
#mean and sd can be altered
#rnorm(1,mean=1000,sd=.1)
#x=rnorm(50,mean=1000,sd=.1)

#create vector y as a function of x + random variable
y = x + rnorm(50,mean=50,sd=.1)

#show correlation coefficient
cor(x,y)

#preview: create scatterplot
plot(x,y)


#set.seed ensures that the same random numbers are picked
set.seed(1303)
rnorm(50)

set.seed(5)
rnorm(1)
rnorm(1)


#calculating the descriptives of a sample
set.seed(3)
y=rnorm(100)
mean(y)
var(y)
sqrt(var(y))
sd(y)




#scatterplots
x=rnorm(100)
y=rnorm(100)
plot(x,y)
#adding labels
plot(x,y,xlab="this is the x-axis",ylab="this is the y-axis", main="Plot of X vs Y")

#saving plots - dev.off tells r where the saving ends
setwd("PATH WHERE YOU WANT TO SAVE THE FILE")
pdf("Figure.pdf")
plot(x,y,col="green")
dev.off()

#generating sequence of numbers and print the sequence
x=seq(1,10)
x
x=1:10
x
x=seq(-pi,pi,length=50)
x

#3D plots
y=x
f=outer(x,y,function(x,y)cos(y)/(1+x^2))
contour(x,y,f)
contour(x,y,f,nlevels=45,add=T)
fa=(f-t(f))/2
contour(x,y,fa,nlevels=15)

image(x,y,fa)
persp(x,y,fa)
persp(x,y,fa,theta=30)
persp(x,y,fa,theta=30,phi=20)
persp(x,y,fa,theta=30,phi=70)
persp(x,y,fa,theta=30,phi=40)

#Indexing data
A=matrix(1:16,4,4)
A
A[2,3]
A[1:2,]
A[,1:2]
A[1:3,2:4]
A[c(1,3),c(2,4)]
A[1,]
A[-c(1,3),]
dim(A)


#loading data
#setwd("PATH WHERE DATA IS STORED (IF DIFFERENT FROM CURRENT WORKING DIRECTORY)")
Auto=read.table("Auto.data")


View(Auto)
head(Auto)

Auto=read.table("Auto.data",header=T,na.strings="?", stringsAsFactors = T)
View(Auto)

#loading from csv: 
Auto=read.csv("Auto.csv",header=T,na.strings="?", stringsAsFactors = T)
View(Auto)
dim(Auto)
Auto[1:4,]

#drop rows with NAs and show new dimensions of the data
Auto=na.omit(Auto)
dim(Auto)

#display variable names
names(Auto)


#rm(list=ls())
#install.packages("ISLR2")
#library(ISLR2)
#Auto=Auto


# R requires the data frame name
plot(Auto$cylinders, Auto$mpg)
#Use attach command to avoid adding data frame name all the time
attach(Auto)
plot(cylinders, mpg)
Auto$cylinders=as.factor(cylinders)

plot(cylinders, mpg)
plot(cylinders, mpg, col="red")
plot(cylinders, mpg, col="red", varwidth=T)
plot(cylinders, mpg, col="red", varwidth=T,horizontal=T)
plot(cylinders, mpg, col="red", varwidth=T, xlab="cylinders",ylab="MPG")

hist(mpg)
hist(mpg,col=2)
hist(mpg,col=2,breaks=15)

#creating a scatterplot matrix
pairs(Auto)
#Problem: text variable in the last column - fix: use only first 8 columns
pairs(Auto[,1:8])
#identify datapoints from variables mpg and cylinder - show name of the observation
identify(mpg,cylinders,name)
#IMPORTANT: You have to end the identify modus (right-click or ESC)

#Alternative way to select variables
pairs(~ mpg + cylinders, Auto)
identify(mpg,cylinders, name)

summary(mpg)

