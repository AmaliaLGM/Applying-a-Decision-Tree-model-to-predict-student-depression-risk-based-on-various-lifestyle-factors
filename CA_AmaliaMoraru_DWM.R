#Loading the dataset
setwd("C:/Users/Amalia/OneDrive/Desktop/Data and Web Mining/Week 5 - Decision Tree and Random Forest")

#Read data file
CAdata = read.csv("CA_depression_dataset.csv")

#Checking Structure and summary
str(CAdata)

"
'data.frame':	5205 obs. of  14 variables:
 $ id                                   : int  2 8 26 30 32 33 52 56 59 62 ...
 $ Gender                               : chr  "Male" "Female" "Male" "Female" ...
 $ Age                                  : int  33 24 31 28 25 29 30 30 28 31 ...
 $ Academic.Pressure                    : int  5 2 3 3 4 2 3 2 3 2 ...
 $ CGPA                                 : num  8.97 5.9 7.03 5.59 8.13 5.7 9.54 8.04 9.79 8.38 ...
 $ Study.Satisfaction                   : int  2 5 5 2 3 3 4 4 1 3 ...
 $ Sleep.Duration                       : chr  "'5-6 hours'" "'5-6 hours'" "'Less than 5 hours'" "'7-8 hours'" ...
 $ Dietary.Habits                       : chr  "Healthy" "Moderate" "Healthy" "Moderate" ...
 $ Degree                               : chr  "B.Pharm" "BSc" "BA" "BCA" ...
 $ Have.you.ever.had.suicidal.thoughts..: chr  "Yes" "No" "No" "Yes" ...
 $ Work.Study.Hours                     : int  3 3 9 4 1 4 1 0 12 2 ...
 $ Financial.Stress                     : chr  "1" "2" "1" "5" ...
 $ Family.History.of.Mental.Illness     : chr  "No" "Yes" "Yes" "Yes" ...
 $ Depression                           : int  1 0 0 1 0 0 0 0 1 1 ...
"
summary(CAdata)
"       id           Gender               Age       Academic.Pressure      CGPA       
 Min.   :    2   Length:5205        Min.   :18.0   Min.   :0.000     Min.   : 0.000  
 1st Qu.: 6752   Class :character   1st Qu.:21.0   1st Qu.:2.000     1st Qu.: 6.360  
 Median :13278   Mode  :character   Median :26.0   Median :3.000     Median : 7.800  
 Mean   :13149                      Mean   :25.8   Mean   :3.145     Mean   : 7.693  
 3rd Qu.:19556                      3rd Qu.:30.0   3rd Qu.:4.000     3rd Qu.: 8.950  
 Max.   :26279                      Max.   :58.0   Max.   :5.000     Max.   :10.000  
 Study.Satisfaction Sleep.Duration     Dietary.Habits        Degree         
 Min.   :0.000      Length:5205        Length:5205        Length:5205       
 1st Qu.:2.000      Class :character   Class :character   Class :character  
 Median :3.000      Mode  :character   Mode  :character   Mode  :character  
 Mean   :2.933                                                              
 3rd Qu.:4.000                                                              
 Max.   :5.000                                                              
 Have.you.ever.had.suicidal.thoughts.. Work.Study.Hours Financial.Stress  
 Length:5205                           Min.   : 0.000   Length:5205       
 Class :character                      1st Qu.: 4.000   Class :character  
 Mode  :character                      Median : 8.000   Mode  :character  
                                       Mean   : 7.198                     
                                       3rd Qu.:10.000                     
                                       Max.   :12.000                     
 Family.History.of.Mental.Illness   Depression    
 Length:5205                      Min.   :0.0000  
 Class :character                 1st Qu.:0.0000  
 Mode  :character                 Median :1.0000  
                                  Mean   :0.5887  
                                  3rd Qu.:1.0000  
                                  Max.   :1.0000 
"

#Checking number of rows and columns
dim(CAdata)
#[1] 5205   14

#Checking for missing data
colSums(is.na(CAdata))
"                                   id                                Gender 
                                    0                                     0 
                                  Age                     Academic.Pressure 
                                    0                                     0 
                                 CGPA                    Study.Satisfaction 
                                    0                                     0 
                       Sleep.Duration                        Dietary.Habits 
                                    0                                     0 
                               Degree Have.you.ever.had.suicidal.thoughts.. 
                                    0                                     0 
                     Work.Study.Hours                      Financial.Stress 
                                    0                                     0 
     Family.History.of.Mental.Illness                            Depression 
                                    0                                     0 
"

#Making the dependent variable a factor
CAdata$Depression <- as.factor(CAdata$Depression)

#Splitting data into validation and training (30%-70%)
training_data <- sort(sample(nrow(CAdata), nrow(CAdata) * 0.7))
train <- CAdata[training_data, ]
ValidatedData <- CAdata[-training_data, ]

#Checking number of rows in training data
nrow(train)
#[1] 3643

#Building Decision Tree Model
library(rpart)
DT_model <- rpart(Depression ~ ., data = train, method = "class", model = TRUE)
print(DT_model)
"
n= 3643 

node), split, n, loss, yval, (yprob)
      * denotes terminal node

 1) root 3643 1482 1 (0.4068076 0.5931924)  
   2) Have.you.ever.had.suicidal.thoughts..=No 1322  311 0 (0.7647504 0.2352496)  
     4) Academic.Pressure< 3.5 962  138 0 (0.8565489 0.1434511) *
     5) Academic.Pressure>=3.5 360  173 0 (0.5194444 0.4805556)  
      10) Financial.Stress=1,2 157   41 0 (0.7388535 0.2611465) *
      11) Financial.Stress=3,4,5 203   71 1 (0.3497537 0.6502463) *
   3) Have.you.ever.had.suicidal.thoughts..=Yes 2321  471 1 (0.2029298 0.7970702)  
     6) Academic.Pressure< 2.5 512  251 1 (0.4902344 0.5097656)  
      12) Financial.Stress=1,2 184   49 0 (0.7336957 0.2663043) *
      13) Financial.Stress=3,4,5 328  116 1 (0.3536585 0.6463415) *
     7) Academic.Pressure>=2.5 1809  220 1 (0.1216142 0.8783858) *
"
#Plotting the Decision Tree model
install.packages("rattle",dependencies = TRUE)
library(rattle)
library(rpart.plot)
library(RColorBrewer)

plot(DT_model)
text(DT_model)
#Plot attached in the word doc

#View of prp - attached in word doc
prp(DT_model, faclen = 0, cex = 0.8, extra = 1)


#Plot 3
fancyRpartPlot(DT_model)

#Prune Tree
printcp(DT_model)
"Classification tree:
rpart(formula = Depression ~ ., data = train, method = "class", 
    model = TRUE)

Variables actually used in tree construction:
[1] Academic.Pressure                    
[2] Financial.Stress                     
[3] Have.you.ever.had.suicidal.thoughts..

Root node error: 1482/3643 = 0.40681

n= 3643 

        CP nsplit rel error  xerror     xstd
1 0.472335      0   1.00000 1.00000 0.020007
2 0.029015      1   0.52767 0.52767 0.016722
3 0.020580      3   0.46964 0.46964 0.016011
4 0.010000      5   0.42848 0.42848 0.015451
"

#Best parameter
BestCP <- DT_model$cptable[which.min(DT_model$cptable[,"xerror"]), "CP"]
print(BestCP)
#[1] 0.0107095

PruneTree<- prune(DT_model, cp = BestCP)

#Plotting Prune Tree
prp(PruneTree, faclen = 0, cex = 0.8, extra = 1)

#Confusion Matrix 
DL_matrix <- table(train$Depression, predict(PruneTree, type = "class"))
rownames(DL_matrix) <- paste("Observed", rownames(DL_matrix), sep = ":")
colnames(DL_matrix) <- paste("Predicted", colnames(DL_matrix), sep = ":")
print(DL_matrix)

"             Predicted:0 Predicted:1
  Observed:0        1075         407
  Observed:1         228        1933
"

table(train$Depression)
"
0    1 
1482 2161 
"

#Scoring
library(ROCR)
#After trying to run the predict function, it wouldn't work because of "?" character
CAdata[CAdata == "?"] <- NA
CAdata <- na.omit(CAdata)

validated_pred <- predict(PruneTree, ValidatedData, type = "prob")
head(validated_pred)
"
0         1
1 0.1216142 0.8783858
2 0.8565489 0.1434511
3 0.8565489 0.1434511
4 0.1216142 0.8783858
7 0.8565489 0.1434511
9 0.1216142 0.8783858
"

head(ValidatedData$Depression)
"[1] 1 0 0 1 0 1
Levels: 0 1"

#Checking for AUC value
pred_val <- prediction(validated_pred[, 2], ValidatedData$Depression)
PerformanceMetrics <- performance(pred_val, "auc")
auc_value <- as.numeric(PerformanceMetrics@y.values)
print(auc_value)
#[1] 0.8536832

plot(performance(pred_val, measure = "lift", x.measure = "rpp"), colorize = TRUE)

#ROC Curve
PerformanceMetrics <- performance(pred_val, "tpr", "fpr")
plot(PerformanceMetrics, col = "blue", lwd = 2, main = "ROC Curve")

#Checking the KS statistics 
ks_stat <- max(attr(PerformanceMetrics, "y.values")[[1]] - attr(PerformanceMetrics, "x.values")[[1]])
print(ks_stat)
#[1] 0.6116707

