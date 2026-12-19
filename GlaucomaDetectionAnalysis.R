#Libraries
library(readxl)
library(Matrix)
library(lmerTest)
library(pROC)
library(randomForest)
library(caret)

#Load Data --------------------------------------------------
setwd("Set Path here")

Data <- read_xlsx("") #Enter data
DataTrain = Data[which(Data$Sets=="Train"), ]
DataTest = Data[which(Data$Sets=="Test"), ]

#Random Forest ------------------------------------------
rf_model <- randomForest(Answer ~ , data = DataTrain, #Enter specific model here
  ntree = 5000,        # Number of trees to grow
  mtry = 3,           # Number of variables randomly sampled at each split
  importance = TRUE   # Calculate variable importance
)

predictions <- predict(rf_model, newdata = DataTest)
roc_object <- roc(DataTest$Answer, predictions)

auc(roc_object)
ci.auc(roc_object)
coords(roc_object, "best", ret = c("threshold", "sensitivity", "specificity"))

Importance = rf_model$importance[,2]*100/max(rf_model$importance[,2])

#Validation
ctrl <- trainControl(
  method = "repeatedcv",
  number = 10,       # Number of folds (k)
  repeats = 3,       # Number of full repetitions
  classProbs = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
)

rf_caret <- train(
  Answer ~ , #Enter specific model here 
  data = DataTrain, 
  method = "rf", 
  trControl = ctrl,
  metric = "ROC",
  ntree = 500        # Number of trees to grow
)

#Regression Models -----------------------------------------------
Reg1 = glm(Answer~Age+Race+Gender+IOP+CCT, data=DataTrain)
Prediction1 = predict(Reg1, DataTest, type="response")
roc_object1 <- roc(DataTest$Answer, Prediction1)
auc(roc_object1)

Reg7 = glm(Answer~Age+Race+Gender+IOP+CCT+PD+RNFL+VCD+CNN, data=DataTrain)
Prediction7 = predict(Reg7, DataTest, type="response")
roc_object7 <- roc(DataTest$Answer, Prediction7)
auc(roc_object7)