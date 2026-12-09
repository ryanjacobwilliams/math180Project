####### Intialization

# Data set being used is in Git Hub repository: "https://github.com/ryanjacobwilliams/math180Project/blob/main/Data/Latest%20data%20as%20of%2011.20.csv"
# Data -> Split by Players -> Latest Data as of 11.20.csv

# In these comments when I use single quotation marks 'Variable Example' I am 
# referring to a variable, double quotes when it is an item within that variable
# "Inside Variable", and double double quotes for an object inside an item 
# inside a variable (for example a value in a data frame being stored in a list)
# ""Inside Inside Variable"". An item in double quotation marks will be an item
# from the last variable that appeared in single quotations marks in the 
# comments (i.e. 'Example1', "Example2", 'Example3': Example2 is an item within
# Example 1)

DataSet = read.csv("E:\\Math 180 hw\\Math 180 Project\\Latest Data as of 11.20.csv",
                   na.strings = "#N/A", stringsAsFactors = TRUE)

# Removing player names and season as we will not use them as predictors, they
# are stored as a matrix with their original row names from 'DataSet'. Row names 
# are stored throughout each subsection of 'DataSet' for frame of reference

PlayerNames = cbind(row.names(DataSet), as.vector(DataSet$Player))
Season = cbind(row.names(DataSet), as.vector(DataSet$Season))
DataSet = DataSet[,-c(1,2)]

# Setting seed for reproducability and installing necessary libraries 
set.seed(1)
library(tree)
library(randomForest)
library(gbm3)
library(ggplot2)
library(rpart.plot)
library(rpart)


# Initializing all variables that need it
Bags = ncol(DataSet[,-1])
W = "Whole"
P = "Position"
TR = "Tree"
BA = "Bagged"
BO = "Boosted"
Positions = c("Center", "Point Gaurd", "Power Forward", "Shooting Gaurd",
              "Small Forward")
CheckSumsYN = vector()
CheckSumsY = vector()
CheckSumsN = vector()
CheckSumsWholeY = vector()
CheckSumsWholeN = vector()
PosDataYes = list()
PosDataNo = list()
YESIndexList = list()
SplitY = list()
SplitY2 = list()
SplitN = list()
SplitN2 = list()
PosTrainY = list()
PosTestY = list()
PosHoldY = list()
PosTrainN = list()
PosTestN = list()
PosHoldN = list()
PosTest = list()
PosTrain = list()
PosHold = list()
PosTrainTrees = list()
TrainPreds = list()
TestPreds = list()
TrainTables = list()
TestTables = list()
TrainMisclasses = list()
TestMisclasses =  list()
TrainPrecs = list()
TestPrecs =  list()
HoldPrecs = list()
PosBagTrainTrees = list()
MatrixNames = list(c("Misclassification", "Percision", "Recall"), c("Train ", "Test"))
TrainTestData = matrix(nrow = 3, ncol = 2, dimnames = MatrixNames)
TestRecs = list()
TrainRecs = list()
Index = 0
PosTrainTestData = list()
cols = c("#00008b", "#8b0000", "#ff0000", "black", "blue")


# Dividing 'DataSet' into subsections determined by "Position" 
Center = DataSet[DataSet$Position == "C",]
PointG = DataSet[DataSet$Position == "PG",]
PowerF = DataSet[DataSet$Position == "PF",]
ShootG = DataSet[DataSet$Position == "SG",] 
SmallF = DataSet[DataSet$Position == "SF",] 

# Combining each subsection of 'DataSet' by "Position" into a list (a list of 
# data frames)
PosDataSets = list(Center, PointG, PowerF, ShootG, SmallF)


####### Splitting the whole data set 'DataSet' and the position data sets 
####### 'PosDataSets' into All Stars and Non-All Stars

# Splitting the whole data set 'DataSet' into "Yes" and "No"

WholeYes = DataSet[DataSet$AllStar == "Yes",]
WholeNo = DataSet[DataSet$AllStar == "No",]

# The for loop (f) below loops through the list 'PosDataSets' (Where 
# length(PosDataSets) is the number of items in the list and is 5) and for each 
# dataframe in the list it loops through the third column of each row, checks if 
# ""YES"" occurs in (""YES"" meaning the player was an All Star). If "YES" does 
# appear, the row number is stored in 'YESIndex' (a vector), then the first item
# is removed from 'YESIndex' (as when initialized the first item is NA). Then 
# all the rows in the data frame 'PosDataSets[[f]]' with ""YES"" in column 3 are
# stored in 'PosDataYes[[f]]' (a new list of data frames) by indexing rows with 
# 'YESIndex'. Finally, 'YESIndex' is stored in a list, 'YESIndexList'.

# 'YESIndex' is a vector, 'YESIndexList' is a list of vectors, 'PosDataYes' 
# is a list of dataframes

for( f in 1:length(PosDataSets) ){
  YESIndex = vector()
  for( r in 1:nrow( PosDataSets[[f]] ) ){
    if( PosDataSets[[f]][r,1] == "Yes" ){
      YESIndex = append(YESIndex, r)
    }
  }
  YESIndex[-1] 
  PosDataYes[[f]] = PosDataSets[[f]][ YESIndex, ]
  YESIndexList[[f]] = YESIndex
}

# Gets every row in 'PosDataSets' that has "No" in column 3 and stores it in 
# 'PosDataNo'. It is the subset of 'PosDataSets' derived from the items not in
# 'YESIndexList'

# 'PosDataNo' is a list of data frames

for( f in 1:length(PosDataSets) ){
  PosDataNo[[f]] = PosDataSets[[f]][ -YESIndexList[[f]], ]
}

# Checking the sums of the rows of each data frame in 'PosDataNo' and 
# 'PosDataYes' to make sure they match the number of rows in 'PosDataSets'. 
# CheckSunsYN a logical (TRUE/FALSE) vector with TRUE meaning the sum of the
# split number of rows equals the original 

for( f in 1:length(PosDataSets) ){
  if( nrow(PosDataYes[[f]]) + nrow(PosDataNo[[f]]) == 
      nrow(PosDataSets[[f]])){
    CheckSumsYN[f] = TRUE
  } else
    CheckSumsYN[f] = FALSE
}

if(!all(CheckSumsYN)){
  stop("YES and NO data sets do not match orginal")
}

####### Splitting the position data sets 'PosDataSets' and the whole data set 
####### 'DataSet into 1/3s for train, test, holdout data sets

# The for loop below (f) loops through each of the five data frames in the lists 
# 'PosDataYes' and 'PosDataNo'. I will explain what happens to 'PosDataYes', 
# with identical steps being taken for 'PosDataNo'.

# First a sample of two-thirds of the rows are taken and stored in 'SplitY[[f]]'
# Then 'SplitY[[f]]' is sampled to get half of the values, which is now 
# one-third of the original 'PosDataYes'. Now there 3 equal subsections, these 
# are stored then stored in 'PosTrainY', 'PosTestY', and 'PosHoldY' for 
# training, testing, and holdout respectively 

for( f in 1:length(PosDataSets) ){
  
  SplitY[[f]] = sample(1:nrow(PosDataYes[[f]]),
                       2 * round( nrow( PosDataYes[[f]] ) / 3 ) )
  SplitN[[f]] = sample(1:nrow(PosDataNo[[f]]),
                       2 * round( nrow( PosDataNo[[f]] ) / 3 ) )
  
  SplitY2[[f]] = sample(SplitY[[f]], length(SplitY[[f]]) / 2)
  SplitN2[[f]] = sample(SplitN[[f]], length(SplitN[[f]]) / 2)
  
  PosTrainY[[f]] = PosDataYes[[f]][-SplitY[[f]],]
  PosTrainN[[f]] = PosDataNo[[f]][-SplitN[[f]],]
  
  PosTestY[[f]] = PosDataYes[[f]][SplitY2[[f]],]
  PosTestN[[f]] = PosDataNo[[f]][SplitN2[[f]],]
  
  PosHoldY[[f]] = PosDataYes[[f]][SplitY[[f]][-which( SplitY[[f]] %in% SplitY2[[f]] )] , ]
  PosHoldN[[f]] = PosDataNo[[f]][SplitN[[f]][-which( SplitN[[f]] %in% SplitN2[[f]] )], ]
}

# These next lines of code do the same job as the for loop above, but for the 
# two All Stars and non-All Stars subsections of the whole data set 'DataSet' 
# and splits them into training, testing, and holdout, 'WholeTrain', 
# 'WholeTest', and 'WholeHold' respectively

SplitWY = sample(1:nrow(WholeYes), 2 * round(nrow(WholeYes) / 3))
SplitWN = sample(1:nrow(WholeNo), 2 * round(nrow(WholeNo) / 3))


SplitWY2 = sample(SplitWY, length(SplitWY) / 2)
SplitWN2 = sample(SplitWN, length(SplitWN) / 2)


WholeTrainY = WholeYes[-SplitWY,]
WholeTrainN = WholeNo[-SplitWN,]

WholeTestY = WholeYes[SplitWY2,]
WholeTestN = WholeNo[SplitWN2,]

WholeHoldY = WholeYes[SplitWY[ -which(SplitWY %in% SplitWY2)], ]
WholeHoldN = WholeNo[SplitWN[ -which(SplitWN %in% SplitWN2)], ]

#######  Below are some checks to see if the code is working correctly

for( f in 1:length( PosDataYes ) ){
  
  # Checking that the sum of the rows for the 3 splits for PosDataYes adds up to 
  # the same number of rows as the PosDataYes data set
  
  if( nrow( PosTrainY[[f]] ) + nrow( PosTestY[[f]] ) + nrow( PosHoldY[[f]] ) == 
      nrow(PosDataYes[[f]])){
    CheckSumsY[f] = TRUE
  } else
    CheckSumsY[f] = FALSE  
  
  # Checking that the sum of the rows for the 3 splits for PosDataNo adds up to 
  # the same number of rows as the PosDataNO data set
  
  if( nrow( PosTrainN[[f]] ) + nrow( PosTestN[[f]] ) + nrow( PosHoldN[[f]] ) == 
      nrow(PosDataNo[[f]])){
    CheckSumsN[f] = TRUE
  } else
    CheckSumsN[f] = FALSE  
}


# Checking that the sum of the rows for the 3 splits for the All Star and 
# non-All Star whole data set ('WholeYes' and 'WholeNo') adds up to the same 
# number of rows as 'DataSet'

if(nrow(WholeTrainY) + nrow(WholeTestY) + nrow(WholeHoldY) == nrow(WholeYes)){
  CheckSumsWholeY = TRUE
} else
  CheckSumsWholeY = FALSE  


if(nrow(WholeTrainN) + nrow(WholeTestN) + nrow(WholeHoldN) == nrow(WholeNo)){
  CheckSumsWholeN = TRUE
} else
  CheckSumsWholeN = FALSE  

# Verifying all data sets splits match their original

if(!all(CheckSumsY)){
  
  stop("'Yes' position data set splits do not match orginal")
  
} else if(!all(CheckSumsN)){

  stop("'No' position data set splits do not match orginal")

} else if(!CheckSumsWholeY){
  
  stop("'Yes' whole data set split does not match orginal")
  
}else if(!CheckSumsWholeN){
  
  stop("'No' whole data set split does not match orginal")
  
}

####### Re-combining All Star and non-All Star data for the whole data set and 
####### position subsections

WholeTrain = rbind(WholeTrainY, WholeTrainN)
WholeTest = rbind(WholeTestY, WholeTestN)
WholeHold = rbind(WholeHoldY, WholeHoldN)

for (f in 1:length(PosDataSets)){
  PosTest[[f]] = rbind(PosTestY[[f]], PosTestN[[f]])
  PosTrain[[f]] = rbind(PosTrainY[[f]], PosTrainN[[f]])
  PosHold[[f]] = rbind(PosHoldY[[f]], PosHoldN[[f]])
}

# For comparison the train, test, and holdout data sets need to be the same 
# length so this code below removed a few rows to make them equal (all data 
# removed are non-All Stars)

WholeTrain = WholeTrain[-1786,]
PosTest[[1]] = PosTest[[1]][-c(348,349),]
PosHold[[1]] = PosHold[[1]][-c(348,349),]
PosTrain[[2]] = PosTrain[[2]][-342,]
PosTrain[[5]] = PosTrain[[5]][-c(346,347),]

# Verifying all combined data sets are the same length for position subsections
# and whole data set

for (f in 1:length(PosDataSets)){
  if(!(nrow(PosTest[[f]]) == nrow(PosTrain[[f]]) & 
       nrow(PosTest[[f]]) == nrow(PosHold[[f]]))){
    stop("Train, test, hold position data sets are unequal lengths")
  }
}

if(!(nrow(WholeTest) == nrow(WholeTrain) & nrow(WholeHold) == nrow(WholeTest))){
  stop("Train, test, and hold splits are unequal lengths for whole data set ")
}

####### Function to print summary statistics of variables


PrintInfo = function(Tree, Train, Test, TreeType, DataSplit, f = 1){
  PosTrainTestData = list()
  Index = 0
  if(class(Tree)[1] == "tree" |class(Tree)[1] == "randomForest.formula"){
    
    TrainPred = predict(Tree, Train, type = "class")
    TestPred = predict(Tree, Test, type = "class")
    
    TrainTable = table(TrainPred, Train$AllStar)
    TestTable = table(TestPred, Test$AllStar)
    
    
    # Train Misclassification
    TrainTestData[1,1] <<- round( (TrainTable[1,2] + TrainTable[2,1]) / sum(TrainTable), 4)
    
    # Test Misclassification
    TrainTestData[1,2] <<- round( (TestTable[1,2] + TestTable[2,1]) / sum(TestTable), 4)
    
    # Train Precision
    TrainTestData[2,1] <<- round(TrainTable[2,2] / sum(TrainTable[2,]), 4)
    
    # Test Precision
    TrainTestData[2,2] <<- round( TestTable[2,2] / sum(TestTable[2,]), 4)
    
    # Train Recall
    TrainTestData[3,1] <<- round(TrainTable[2,2] / sum(TrainTable[,2]), 4)
    
    # Test Recall
    TrainTestData[3,2] <<- round(TestTable[2,2] / sum(TestTable[,2]), 4)
    
    PosTrainTestData[[f]] <<- TrainTestData
    
    cat(DataSplit, TreeType, "Train misclassification:", TrainTestData[1,1], "% \n",
        DataSplit, TreeType, "Test misclassification:", TrainTestData[1,2], "% \n",
        DataSplit, TreeType, "Train precision:", TrainTestData[2,1], "% \n",
        DataSplit, TreeType, "Test precision:", TrainTestData[2,2], "% \n",
        DataSplit, TreeType, "Train recall:", TrainTestData[3,1], "% \n",
        DataSplit, TreeType, "Test recall:", TrainTestData[3,2], "% \n"
    )
    
    
  }else {
    Index <<-  Index + 1
    TrainPreds[[f]] = predict(Tree[[f]], Train[[f]], type = "class")
    TestPreds[[f]] = predict(Tree[[f]], Test[[f]], type = "class")

    TrainTables[[f]] = table(TrainPreds[[f]], Train[[f]]$AllStar)
    TestTables[[f]] = table(TestPreds[[f]], Test[[f]]$AllStar)

    # Train Missclassification
    TrainTestData[1,1] <<- round( (TrainTables[[f]][1,2] + TrainTables[[f]][2,1]) / sum(TrainTables[[f]]), 4)
    
    # Test Missclassification
    TrainTestData[1,2] <<- round( (TestTables[[f]][1,2] + TestTables[[f]][2,1]) / sum(TestTables[[f]]), 4)
    
    # Train Precision
    TrainTestData[2,1] <<- round(TrainTables[[f]][2,2] / sum(TrainTables[[f]][2,]), 4)
    
    # Test Precision
    TrainTestData[2,2] <<- round( TestTables[[f]][2,2] / sum(TestTables[[f]][2,]), 4)
    
    # Train Recall
    TrainTestData[3,1] <<- round(TrainTables[[f]][2,2] / sum(TrainTables[[f]][,2]), 4)
    
    # Test Recall
    TrainTestData[3,2] <<- round(TestTables[[f]][2,2] / sum(TestTables[[f]][,2]), 4)
    
    TrainTestData <<- TrainTestData
    
    cat("###############################################", DataSplit[[f]], "\n",
         TreeType,  "Train misclassification:", TrainTestData[1,1], "% \n",
         TreeType, "Test misclassification:", TrainTestData[1,2], "% \n",
         TreeType, "Train precision:", TrainTestData[2,1], "% \n",
         TreeType, "Test precision:", TrainTestData[2,2], "% \n",
         TreeType, "Train recall:", TrainTestData[3,1], "% \n",
         TreeType, "Test recall:", TrainTestData[3,2], "% \n"
    )

  }
  TrainTestData <<- TrainTestData
  
}


####### Training models, starting with basic trees on the whole data and 
####### position subsets respectively, then bagged models, then boosted


# Whole training data set tree
WTrainTree = tree(AllStar ~., WholeTrain)

# Whole training data set plot
WTrainRpart = rpart(AllStar ~ ., data = WholeTrain, method = "class") 

plot(WTrainRpart)

rpart.plot(
  WTrainRpart,
  type = 4,
  extra = 102,
  box.palette = "blue",
  shadow.col = "gray80",
  branch.lty = 3,
  fallen.leaves = F,
  branch.lwd = 3,
  cex = 0.45,
  col = "white",
  split.col = "red",
  split.cex = 0.75,
  main = "Whole Dataset Training Tree",
  varlen = 15,
  digits = 3
)

# Important statistics for the basic tree models for the whole training data
# compared to the test whole data

PrintInfo(Tree = WTrainTree, Train = WholeTrain, Test = WholeTest, 
          DataSplit = W, TreeType = TR)


# Training the basic trees for the position subsets of the data, and making five 
# nice plots with rpart.plot

par(mfrow = c(3,2))
for(f in 1:length(PosDataSets)){
  PosTrainTrees[[f]] = tree(PosTrain[[f]]$AllStar ~., PosTrain[[f]])
  
  PTrainRpart = rpart(PosTrain[[f]]$AllStar ~., PosTrain[[f]])
  print(PTrainRpart$frame)
  rpart.plot(
    PTrainRpart,
    type = 4,
    extra = 102,
    box.palette = "blue",
    shadow.col = "gray80",
    branch.lty = 3,
    fallen.leaves = F,
    branch.lwd = 3,
    cex = 0.45,
    col = "white",
    split.col = "red",
    split.cex = 0.75,
    main = paste(Positions[[f]], " Dataset Training Tree"),
    varlen = 15,
    digits = 3
   
  )
}

# Important statistics for the basic tree models for the position subset of the
# training data compared to the testing data 

for(f in 1:length(PosDataSets)){
  PrintInfo(Tree = PosTrainTrees, Train = PosTrain, Test = PosTest, 
            TreeType = TR, DataSplit = Positions, f = f)
}


# Training the bagged tree on the whole training data, and a variable 
# importance plot

BagTrainTree = randomForest(WholeTrain$AllStar ~., WholeTrain, mtry = Bags)

varImpPlot(BagTrainTree, color = "black", bg = "orange", 
           main = paste("Var Importance for Unopt Bagged Tree \n 
                        Whole Training Data Set"))


# Important statistics for the bagged tree model for the whole training data 
# compared to testing data
PrintInfo(Tree = BagTrainTree, Train = WholeTrain, Test = WholeTest, 
          TreeType = BA, DataSplit = W)


# Training the bagged trees on the position subsets training data, and the five
# variable importances plot

for(f in 1:length(PosDataSets)){
  PosBagTrainTrees[[f]] = randomForest(PosTrain[[f]]$AllStar ~., PosTrain[[f]], mtry = Bags)
  varImpPlot(PosBagTrainTrees[[f]], color = "black", bg = "orange", main = paste("Variable Importance for Unoptimized Bagged Tree \n", Positions[f], "Training Data Set"))
  
}



# Important statistics for the bagged tree models for the position training data 
# compared to position testing data
for(f in 1:length(PosDataSets)){
  PrintInfo(Tree = PosBagTrainTrees, Train = PosTrain, Test = PosTest, TreeType = BA, DataSplit = Positions, f = f)
}

# Bagged tree models are now run with different values for cutoff, which
# determines what percentage of the tree votes are needed to output classifier
# normally this is 50% but since so much of our data sets is non-All Stars, I 
# decided to see if changing the cutoff would change the precision

WBagTrainTrees = list()
CutOffPrec = seq(.1, .9, .05)

WBagTreesMiss = vector(length = length(CutOffPrec))
WBagTreesPrec = vector(length = length(CutOffPrec))
WBagTreesRec = vector(length = length(CutOffPrec))
CutOffPrec = seq(.1, .9, .05)


for(g in 1:length(CutOffPrec)){
  WBagTrainTrees = randomForest(AllStar ~ ., data = WholeTrain, mtry = Bags , cutoff = c(CutOffPrec[g], 1 - CutOffPrec[g]))
  PrintInfo(Tree = WBagTrainTrees, Train = WholeTrain, Test = WholeTest, TreeType = BA, DataSplit = W)
  WBagTreesMiss[g] = TrainTestData[1,2]
  WBagTreesPrec[g] = TrainTestData[2,2]
  WBagTreesRec[g] = TrainTestData[3,2]
}

plot(x = WBagTreesRec, y = WBagTreesPrec, xlab = "Recall", ylab = "Precison", 
     main = "P-R Curve for Bagged Whole Test Data")

lines(WBagTreesRec, WBagTreesPrec, type = "b", pch = 19, col = cols[f], lwd = 2)
text(WBagTreesRec, WBagTreesPrec, labels = 1- CutOffPrec, pos = 1)


plot(y = WBagTreesMiss ,x = WBagTreesPrec, ylab = "Missclassification", xlab = "Precison", 
     main = "Perc - Missclass Curve for Bagged Whole Test Data")

lines(WBagTreesPrec, WBagTreesMiss, type = "b", pch = 19, col = cols[f], lwd = 2)
text(WBagTreesPrec, WBagTreesMiss, labels = 1- CutOffPrec, pos = 2)

# Using the optimal cutoff to train a new model

BestBagTreeW = randomForest(AllStar ~ ., data = WholeTrain, mtry = Bags , cutoff = c(CutOffPrec[2], 1 - CutOffPrec[2]))


varImpPlot(BestBagTreeW, color = "black", bg = "orange", 
           main = paste("Var Importance for Opt Bagged Tree \n 
                        Whole Training Data Set"))

PrintInfo(Tree = BestBagTreeW, Train = WholeTrain, Test = WholeTest, 
          TreeType = BA, DataSplit = W)

HoldPredW = predict(BestBagTreeW, WholeHold, type = "class")

HoldTableW = table(HoldPredW, WholeHold$AllStar)

HoldPrecW = round(HoldTableW[2,2] / sum(HoldTableW[2,]), 4)
################################################################################
PBagTrainTrees = list()

PBagTreesMiss = matrix(nrow = length(CutOffPrec), ncol = length(PosDataSets), dimnames = list(paste(round(1 - CutOffPrec, 2), "Cutoff for All star"), Positions))
PBagTreesPrec = matrix(nrow = length(CutOffPrec), ncol = length(PosDataSets), dimnames = list(paste(round(1 - CutOffPrec, 2), "Cutoff for All star"), Positions))
PBagTreesRec = matrix(nrow = length(CutOffPrec), ncol = length(PosDataSets), dimnames = list(paste(round(1 - CutOffPrec, 2), "Cutoff for all star"), Positions))

for(g in 1:length(CutOffPrec)){
  for(f in 1:length(PosDataSets)){
    PBagTrainTrees[[f]] = randomForest(AllStar ~ ., data = PosTrain[[f]], mtry = Bags , cutoff = c(CutOffPrec[g], 1 - CutOffPrec[g]))
    PrintInfo(Tree = PBagTrainTrees, Train = PosTrain, Test = PosTest, TreeType = BA, DataSplit = Positions, f = f)
    PBagTreesMiss[g,f] = TrainTestData[1,2]
    PBagTreesPrec[g,f] = TrainTestData[2,2]
    PBagTreesRec[g,f] = TrainTestData[3,2]
  }
}


# plotting p - r curve for Pos data sets
plot(x = PBagTreesRec,y = PBagTreesPrec, xlab = "Recall", ylab = "Precison", 
      main = "P-R Curve for Bagged Pos Test Data Sets")
 
for (f in 1:ncol(PBagTreesRec)) {
  lines(PBagTreesRec[, f], PBagTreesPrec[, f], type = "b", pch = 19, col = cols[f], lwd = 2)
}
  
legend("bottomleft", legend = colnames(PBagTreesRec), col = cols, pch = 19, lty = 1, lwd = 2, cex = 0.7)  
  

  
# plotting p - m curve for Pos data sets

plot(y = PBagTreesMiss,x = PBagTreesPrec, ylab = "Missclassification", xlab = "Precison", 
      main = "Prec - Misclass Curve for Bag Pos Test Data")
  
 
for (f in 1:ncol(PBagTreesMiss)) {
  lines( PBagTreesPrec[,f], PBagTreesMiss[,f], type = "b", pch = 19, col = cols[f], lwd = 2)
}
  
legend("topright", legend = colnames(PBagTreesRec), col = cols, pch = 19, lty = 1, lwd = 2, cex = 0.7)  
  

# Creating optimized tree
BestPosBagTrainTrees = list()

par(mfrow = c(2,3))
for(f in 1:length(PosDataSets)){
  BestPosBagTrainTrees[[f]] = randomForest(PosTrain[[f]]$AllStar ~., PosTrain[[f]], mtry = Bags, cutoff = c(CutOffPrec[2], 1 - CutOffPrec[2]))
  varImpPlot(BestPosBagTrainTrees[[f]], color = "black", bg = "orange", main = paste("Var Impor for Optimized Bagged Tree \n", Positions[f], "Training Data Set"))
  
}

HoldPredP = list()
HoldTableP = list()
HoldPrecP = list()
for(f in 1:length(PosDataSets)){
  PrintInfo(Tree = BestPosBagTrainTrees, Train = PosTrain, Test = PosTest, TreeType = BA, DataSplit = Positions, f = f)
  
  HoldPredP[[f]] = predict(BestPosBagTrainTrees[[f]], PosHold[[f]], type = "class")
  
  HoldTableP[[f]] = table(HoldPredP[[f]], PosHold[[f]]$AllStar)
  
  HoldPrecP[[f]] = round(HoldTableP[[f]][2,2] / sum(HoldTableP[[f]][2,]), 4)
  
}



#######

testPrecison = mean(0.75, 1, 1, 1, .5714)

holdPrecison = mean(0.6667, 1, 0.9231, 1, 1)
