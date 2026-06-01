#2026-06-01

#(1: Time taken)
ptm <- proc.time()
set.seed(2025)

#Data: Table 1 (Course grades for a sample of 30 students)
x<-c(62, 67, 93, 71, 72, 96, 77, 51, 60, 63,
	88, 75, 76, 72, 62, 97, 77, 41, 81, 63,
	54, 67, 55, 59, 61, 45, 83, 72, 53 ,89)

#Function: Sample coefficient of variation 
CV <- function(x) 100*sd(x)/mean(x)

#Calculate the CV for the given sample data
CV(x)

#Bootstrap algorithm to estimate the variance of the CV statistic 
B <- 1000 #1000 replications
breps <- numeric(B)
xs <- list()
for(b in 1:B){ #Begin loop
	xs[[b]] <- sample(x,length(x),replace=TRUE) #Resample: Create bootstrap samples
	breps[b] <- CV(xs[[b]]) #Calculate bootstrap replicates
}
var(breps) #Calculate the variance of bootstrap replicates

#Histogram of bootstrap replicates
hist(breps,xlab="Bootstrap CV values",ylab="Frequency", main="")

#(2: Time taken)
cat("Time taken =",as.numeric((proc.time() - ptm)[3]),"seconds.")

#Create neat tables for the output
stargazer::stargazer(matrix(xs[[1]],ncol=10,byrow=TRUE))
stargazer::stargazer(matrix(xs[[2]],ncol=10,byrow=TRUE))
stargazer::stargazer(matrix(c(head(breps,20) , tail(breps,10)),ncol=10,byrow=TRUE))
