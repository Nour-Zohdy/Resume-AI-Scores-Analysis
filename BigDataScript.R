########################## Data Preprocessing #####################
# Read the dataset
df <- read.csv("D:/Downloads/archive/Resume_Data.csv")
summary(df)
#First 3 column are dropped
ds <- df[ , -c(1, 2, 3)]
ds


#Max abd min values [40033, 119999]
min(ds$Salary.Expectation...., na.rm = TRUE)
max(ds$Salary.Expectation...., na.rm = TRUE)




#No null values in dataset
colSums(is.na(ds))


#No duplicate values in resume_id
sum(duplicated(ds$Resume_ID))

#For categorical data (to be interpreted as categories non numeric)
ds$Education <- as.factor(ds$Education)
ds$Job.Role <- as.factor(ds$Job.Role)
ds$Recruiter.Decision <- as.factor(ds$Recruiter.Decision)
#ds$Ski <- as.factor(ds$Recruiter.Decision)
summary(ds)





######################### Hypothesis Testing #######################
library(lattice)
############## Anova ###########
# TEST 1
anova_model <- aov(Salary.Expectation.... ~ Education, data = ds)
summary(anova_model)
TukeyHSD(anova_model)

densityplot(~Salary.Expectation.... | Education, data=ds) 
densityplot(~ log10(Salary.Expectation....), group=Education, data=ds, 
            auto.key=T)
densityplot(~log10(Salary.Expectation....) | Education, data=ds)



#TEST 2
anova_result <- aov(AI.Score..0.100. ~ Certifications, data = ds)
summary(anova_result)
TukeyHSD(anova_result)

colnames(ds)

#densityPlot
densityplot(~ AI.Score..0.100., 
            group = Certifications, 
            data = ds, 
            auto.key = TRUE,
            main = "Density Plot of AI Score by Certification",
            xlab = "AI Score",
            plot.points = TRUE)




#TEST 3


anova_result <- aov(AI.Score..0.100. ~ Recruiter.Decision, data = ds)

summary(anova_result)

TukeyHSD(anova_result)

# Boxplot
boxplot(AI.Score..0.100. ~ Recruiter.Decision, data = ds,
        main = "Recruiter Decision by AI Score",
        xlab = "Recruiter Decision", ylab = "AI Score", col = "lightblue")


#densityPlot
densityplot(~ AI.Score..0.100., 
            group = Recruiter.Decision, 
            data = ds, 
            auto.key = TRUE,
            main = "Density Plot of AI Score by Recruiter Decision",
            xlab = "AI Score",
            plot.points = TRUE)



#TEST 4

colnames(ds)

anova_result <- aov(AI.Score..0.100. ~ Education, data = ds)

summary(anova_result)

TukeyHSD(anova_result)



#densityPlot
densityplot(~ AI.Score..0.100., 
            group = Education, 
            data = ds, 
            auto.key = TRUE,
            main = "Density Plot of AI Score by Education Level",
            xlab = "AI Score",
            plot.points = TRUE)



################ T-Statistics ##############

#t-statistics testing

# Separate the AIScores for each group
hire_scores <- ds$AI.Score..0.100.[ds$Recruiter.Decision == "Hire"]
reject_scores <- ds$AI.Score..0.100.[ds$Recruiter.Decision == "Reject"]

pooled.var = function(hire_scores, reject_scores){
  # Get sample sizes
  nx <- length(hire_scores)
  ny <- length(reject_scores)
  
  # Get standard deviations
  stdx <- sd(hire_scores)
  stdy <- sd(reject_scores)
  
  num = (nx-1)*stdx^2 + (ny-1)*stdy^2
  denom = nx+ny-2
  (num/denom) * (1/nx + 1/ny)
}

mx = mean(hire_scores)
print(mx)

my = mean(reject_scores)
print(my)

res1 = mx - my
print(res1)

res2 = pooled.var(hire_scores, reject_scores)
print(res2)

tstat = (res1)/sqrt(res2)
print(tstat)     #16.69037

t.test(hire_scores, reject_scores, var.equal = T)  #16.69



#--------BOXPLOTS----------

boxplot(ds$Projects.Count ~ ds$Recruiter.Decision,
        main = "Recruiter Decision vs. Projects Count",
        xlab = "Recruiter Decision",
        ylab = "Number of Projects",
        col = c("lightgreen", "pink"),
        pch = 2)


boxplot(ds$AI.Score..0.100. ~ ds$Recruiter.Decision,
        main = "Recruiter Decision vs. AI Score",
        xlab = "Recruiter Decision",
        ylab = "AI Score",
        col = c("lightgreen", "pink"),
        pch = 2)

boxplot(ds$AI.Score..0.100. ~ ds$Education,
        main = "AI Score vs. Education ",
        xlab = "Education",
        ylab = "AI Score",
        col = c("lightgreen", "pink"),
        pch = 2)


boxplot(ds$AI.Score..0.100. ~ ds$Certifications,
        main = "AI Score vs. Certifications",
        xlab = "Certifications",
        ylab = "AI Score",
        col = c("lightblue", "orange"),
        pch = 2)

boxplot(ds$Experience..Years. ~ ds$Recruiter.Decision,
        main = "Recruiter Decision vs. Years of Experience",
        xlab = "Recruiter Decision",
        ylab = "Years of Experience",
        col = c("green", "pink"),
        pch = 2)


#------------------------Dot Plot------------------------
library(dplyr)

# Average Scores of each job role
avg_scores <- ds %>%
  group_by(Job.Role) %>%
  summarise(Mean_AI_Score = mean(AI.Score..0.100., na.rm = TRUE)) %>%
  arrange(Mean_AI_Score)

dotchart(avg_scores$Mean_AI_Score,
         labels = avg_scores$Job.Role,
         cex = 0.7,
         main = "Average AI Score by Job Role",
         xlab = "Average AI Score of Each Job Role",
         ylab= "Job Role",
         pch=19)


# Average AI Scores of each Education Level 
avg_scores <- ds %>%
  group_by(Education) %>%
  summarise(Mean_AI_Score = mean(AI.Score..0.100., na.rm = TRUE)) %>%
  arrange(Mean_AI_Score)

dotchart(avg_scores$Mean_AI_Score,
         labels = avg_scores$Education,
         cex = 0.7,
         main = "Average AI Score by Job Role",
         xlab = "Average AI Score", pch=19)


# Average AI Scores of  Experience
avg_scores <- ds %>%
  group_by(Experience..Years.) %>%
  summarise(Mean_AI_Score = mean(AI.Score..0.100., na.rm = TRUE))

dotchart(avg_scores$Mean_AI_Score,
         labels = avg_scores$Experience..Years.,
         cex = 0.7,
         main = "Average AI Score by Exprience",
         xlab = "Average AI Score", 
         ylab = "Expeience (Years)",
         pch=19)




#-----------------Pie Chart----------------------
hired <- ds[ds$Recruiter.Decision == "Hire", ]
edu_counts <- table(hired$Education)
edu_percent <- round(100 * edu_counts / sum(edu_counts), 1)
labels <- paste(names(edu_counts), "-", edu_percent, "%")
pie(edu_counts, labels = labels, main = "Education Levels of Hired Candidates")

#Certifications don't indicate weather the applicant will be hired
#or rejected since all percentages are almost equal
# Create AI Score Ranges
# Create AI Score Ranges





hired <- ds[ds$Recruiter.Decision == "Hire", ]
cer_counts <- table(hired$Certifications)
cer_percent <- round(100 * cer_counts / sum(cer_counts), 1)
labels <- paste(names(cer_counts), "-", cer_percent, "%")
pie(cer_counts, labels = labels, main = "Certifications of Hired Candidates")


summary(resume.hire$Projects.Count)
summary(resume.reject$AI.Score..0.100.)
summary(resume.hire$AI.Score..0.100.)

table(ds$Recruiter.Decision)


#---------SCATTERPLOT-------------
plot(ds$AI.Score..0.100.,ds$Experience..Years., main='Experience vs. AI Score',
     xlab='AI',ylab='Experience',pch=19)



#-------------Density Plot--------------  (Skewed to the right)
hist(ds$Experience..Years., prob = TRUE, col="grey")
# prob=TRUE for probabilities not counts
lines(density(ds$Experience..Years.), col="blue", lwd=2)
# plot a probability density distribution
lines(density(ds$Experience..Years., adjust=2),
      lty="dotted", col="darkgreen", lwd=2)
# add another "smoother" density



###################### DECISION TREE ################################
install.packages("party")
library(party)

#checks if package exists
"randomForest" %in% rownames(installed.packages())
###Input(Job Role + AI Scores + Certifictaions)
#  A = 60.29%   P = 60.34%   R = 80.68%    F1 = 70.33%
names(ds) <- make.names(names(ds))
ds[] <- lapply(ds, function(x) if (is.character(x)) as.factor(x) else x)

ind<-sample(2,nrow(ds),prob=c(0.7,0.3),replace=TRUE)
train.data<-ds[ind==1,]
test.data<-ds[ind==2,]

ds.tree<-ctree(Recruiter.Decision~Education+AI.Score..0.100.,data=train.data)
print(ds.tree)
summary(ds.tree)

testPred <- predict(ds.tree, newdata = test.data)
testLabels <- test.data$Recruiter.Decision

cm <- table(Actual = testLabels, Predicted = testPred)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)
precision <- TP / (TP + FP)
recall <- TP / (TP + FN)
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1 Score :", round(f1_score, 4), "\n")


# All Fields
# A = 62.98  P = 62.44  R= 92.36   F1 = 74.51
ind<-sample(2,nrow(ds),prob=c(0.7,0.3),replace=TRUE)
train.data<-ds[ind==1,]
test.data<-ds[ind==2,]

#ds.tree<-ctree(Recruiter.Decision~ .,data=train.data)
ds.tree <- ctree(Recruiter.Decision ~ ., data = train.data)

print(ds.tree)
summary(ds.tree)

testPred <- predict(ds.tree, newdata = test.data)
testLabels <- test.data$Recruiter.Decision

cm <- table(Actual = testLabels, Predicted = testPred)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1 Score :", round(f1_score, 4), "\n")

###Input(AI Scores + Certifications + Experience)-> Highest Recall

ind<-sample(2,nrow(ds),prob=c(0.7,0.3),replace=TRUE)
train.data<-ds[ind==1,]
test.data<-ds[ind==2,]
ds.tree<-ctree(Recruiter.Decision~AI.Score..0.100.+Certifications+Experience..Years.,data=train.data)
print(ds.tree)
summary(ds.tree)

testPred <- predict(ds.tree, newdata = test.data)
testLabels <- test.data$Recruiter.Decision

cm <- table(Actual = testLabels, Predicted = testPred)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1 Score :", round(f1_score, 4), "\n")



###Input(AI Scores + Certifications + Education)-> Highest Recall

ind<-sample(2,nrow(ds),prob=c(0.7,0.3),replace=TRUE)
train.data<-ds[ind==1,]
test.data<-ds[ind==2,]
ds.tree<-ctree(Recruiter.Decision~AI.Score..0.100.+Certifications +Education,data=train.data)
print(ds.tree)
summary(ds.tree)

testPred <- predict(ds.tree, newdata = test.data)
testLabels <- test.data$Recruiter.Decision

cm <- table(Actual = testLabels, Predicted = testPred)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1 Score :", round(f1_score, 4), "\n")







############################ SVM #################################
install.packages("e1071")
library(e1071)
#All Fields
svm_model <- svm(Recruiter.Decision ~ ., data=train.data, kernel="radial")
pred = predict(svm_model,test.data)

cm <- table(Predicted=pred, Actual = test.data$Recruiter.Decision)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1 Score :", round(f1_score, 4), "\n")


#AI Score, Education
svm_model <- svm(Recruiter.Decision ~ AI.Score..0.100.+Education, data=train.data, kernel="radial")
pred = predict(svm_model,test.data)

cm <- table(Predicted=pred, Actual = test.data$Recruiter.Decision)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1 Score :", round(f1_score, 4), "\n")








######################## Naive Bayes ###########################
install.packages("caret")
library(caret)
# All dataset
classifier <- naiveBayes(Recruiter.Decision ~ ., data = train.data)
Output <- predict(classifier, test.data)

cm <- table(Predicted = Output, Actual = test.data$Recruiter.Decision)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "%\n")
cat("Precision:", round(precision, 4), "%\n")
cat("Recall   :", round(recall, 4), "%\n")
cat("F1 Score :", round(f1_score, 4), "%\n")

#Certifications, Experience, AI, Projects Count, Job Role
#A = 60.54%   P = 63.91%     R = 75.74%    F1 = 69.32%
classifier <- naiveBayes(Recruiter.Decision ~ Certifications  + Experience..Years.+ Job.Role+ Projects.Count + AI.Score..0.100., data = train.data)
Output <- predict(classifier, test.data)
cm <- table(Predicted = Output, Actual = test.data$Recruiter.Decision) 
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "%\n")
cat("Precision:", round(precision, 4), "%\n")
cat("Recall   :", round(recall, 4), "%\n")
cat("F1 Score :", round(f1_score, 4), "%\n")


#Certifications, AI Score  A = 60.84%   P = 63.86%  R = 75.96%  F1 = 69.39% 
classifier <- naiveBayes(Recruiter.Decision ~ ., data = train.data)
Output <- predict(classifier, test.data)

cm <- table(Predicted = Output, Actual = test.data$Recruiter.Decision)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm)*100
precision <- TP / (TP + FP)*100
recall <- TP / (TP + FN)*100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "%\n")
cat("Precision:", round(precision, 4), "%\n")
cat("Recall   :", round(recall, 4), "%\n")
cat("F1 Score :", round(f1_score, 4), "%\n")






########################### Random Forest #########################

#Hire class error: 0.312

install.packages("randomForest")  
library(randomForest)

#All Fields
rf_model <- randomForest(Recruiter.Decision ~ ., data = train.data, ntree = 100)
output <- predict(rf_model, test.data)

cm <- table(Predicted = output, Actual = test.data$Recruiter.Decision)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm) * 100
precision <- TP / (TP + FP) * 100
recall <- TP / (TP + FN) * 100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "%\n")
cat("Precision:", round(precision, 4), "%\n")
cat("Recall   :", round(recall, 4), "%\n")
cat("F1 Score :", round(f1_score, 4), "%\n")


#Certifications, AI SCores, Education
rf_model <- randomForest(Recruiter.Decision ~ Certifications + AI.Score..0.100. + Education, data=train.data, ntree=50)
output <- predict(rf_model, test.data)

cm <- table(Predicted = output, Actual = test.data$Recruiter.Decision)
print(cm)

TP <- cm["Hire", "Hire"]
TN <- cm["Reject", "Reject"]
FP <- cm["Reject", "Hire"]
FN <- cm["Hire", "Reject"]

accuracy <- (TP + TN) / sum(cm) * 100
precision <- TP / (TP + FP) * 100
recall <- TP / (TP + FN) * 100
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("Accuracy :", round(accuracy, 4), "%\n")
cat("Precision:", round(precision, 4), "%\n")
cat("Recall   :", round(recall, 4), "%\n")
cat("F1 Score :", round(f1_score, 4), "%\n")


print(test.data)
summary(test.data$Education)


###kmeans
cluster_data <- ds[, c("Experience..Years.", "Salary.Expectation....")]
scaled_data <- scale(cluster_data)
kc <- kmeans(scaled_data, 3)
kc
set.seed(1)
ds$Cluster <- as.factor(kc$cluster)
plot(cluster_data$Experience..Years., cluster_data$Salary.Expectation....,
     col = kc$cluster,
     
     main = "K-Means Clustering: Experience vs Salary",
     xlab = "Experience (Years)",
     ylab = "Salary Expectation")

