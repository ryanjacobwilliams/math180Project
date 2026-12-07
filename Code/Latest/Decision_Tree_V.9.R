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

# Initializing all variables that need it
Bags = ncol(DataSet[,-1])
W = "Whole"
P = "Position"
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
PTrainPreds = list()
PTestPreds = list()
PHoldPreds = list()
PTrainTables = list()
PTestTables = list()
PTHoldTables = list()
PTrainMisclasses = list()
PTestMisclasses =  list()
PHoldMisclasses = list()
PTrainPrecs = list()
PTestPrecs =  list()
PHoldPrecs = list()


# Dividing 'DataSet' into subsections determined by "Position" 
Center = DataSet[DataSet$Position == "C",]
PointG = DataSet[DataSet$Position == "PG",]
PowerF = DataSet[DataSet$Position == "PF",]
ShootG = DataSet[DataSet$Position == "SG",] 
SmallF = DataSet[DataSet$Position == "SF",] 

# Combining each subsection of 'DataSet' by "Position" into a list (a list of 
# data frames)
PosDataSets = list(Center, PointG, PowerF, ShootG, SmallF)
Positions = c("Center", "Point Gaurd", "Power Forward", "Shooting Gaurd",
              "Small Forward")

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
  
  SplitY[[f]] = sample(1:nrow(PosDataYes[[f]]), 2 * round( nrow( PosDataYes[[f]] ) / 3 ) )
  SplitN[[f]] = sample(1:nrow(PosDataNo[[f]]), 2 * round( nrow( PosDataNo[[f]] ) / 3 ) )
  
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
  if(!(nrow(PosTest[[f]]) == nrow(PosTrain[[f]]) & nrow(PosTest[[f]]) == nrow(PosHold[[f]]))){
    stop("Train, test, hold position data sets are unequal lengths")
  }
}

if(!(nrow(WholeTest) == nrow(WholeTrain) & nrow(WholeHold) == nrow(WholeTest))){
  stop("Train, test, and hold splits are unequal lengths for whole data set ")
}


PrintInfo = function(Tree, Train, Test, Hold, TreeType, DataSplit, f){
  if(is(Tree) == "tree" |is(Tree) == "randomForest.formula"){
    
    TrainPred = predict(Tree, Train, type = "class")
    TestPred = predict(Tree, Test, type = "class")
    HoldPred = predict(Tree, Hold, type = "class")
    
    TrainTable = table(TrainPred, Train$AllStar)
    TestTable = table(TestPred, Test$AllStar)
    HoldTable = table(HoldPred, Hold$AllStar)
    
    TrainMisclass = (TrainTable[1,2] + TrainTable[2,1]) / sum(TrainTable)
    TestMisclass =  (TestTable[1,2] + TestTable[2,1]) / sum(TestTable)
    HoldMisclass = (HoldTable[1,2] + HoldTable[2,1]) / sum(HoldTable)
    
    TrainPrec = TrainTable[2,2] / sum(TrainTable[,2])
    TestPrec = TestTable[2,2] / sum(TestTable[,2])
    HoldPrec = HoldTable[2,2] / sum(HoldTable[,2])
    
    cat(TreeType, DataSplit, "Train misclassification:", round(TrainMisclass, 4), "% \n",
        TreeType, DataSplit, "Test misclassification:", round(TestMisclass, 4), "% \n",
        TreeType, DataSplit, "Hold misclassification:", round(HoldMisclass, 4), "% \n",
        TreeType, DataSplit, "Train precision:", round(TrainPrec, 4), "% \n",
        TreeType, DataSplit, "Test precision:", round(TestPrec, 4), "% \n",
        TreeType, DataSplit, "Hold precision:", round(HoldPrec, 4), "% \n"
        
    )
    
  }else {
    TrainPred[[f]] = predict(Tree[[f]], Train[[f]], type = "class")
    TestPred[[f]] = predict(Tree[[f]], Test[[f]], type = "class")
    HoldPred[[f]] = predict(Tree[[f]], Hold[[f]], type = "class")
    
    TrainTable[[f]] = table(TrainPred[[f]], Train[[f]]$AllStar)
    TestTable[[f]] = table(TestPred[[f]], Test[[f]]$AllStar)
    HoldTable[[f]] = table(HoldPred[[f]], Hold[[f]]$AllStar)
    
    TrainMisclass[[f]] = (TrainTable[[f]][1,2] + TrainTable[[f]][2,1]) / sum(TrainTable[[f]])
    TestMisclass[[f]] =  (TestTable[[f]][1,2] + TestTable[[f]][2,1]) / sum(TestTable[[f]])
    HoldMisclass[[f]] = (HoldTable[[f]][1,2] + HoldTable[[f]][2,1]) / sum(HoldTable[[f]])
    
    TrainPrec[[f]] = TrainTable[[f]][2,2] / sum(TrainTable[[f]][,2])
    TestPrec[[f]] = TestTable[[f]][2,2] / sum(TestTable[[f]][,2])
    HoldPrec[[f]] = HoldTable[[f]][2,2] / sum(HoldTable[[f]][,2])
    
    cat(TreeType, DataSplit, "Train misclassification:", round(TrainMisclass[[f]], 4), "% \n",
        TreeType, DataSplit, "Test misclassification:", round(TestMisclass[[f]], 4), "% \n",
        TreeType, DataSplit, "Hold misclassification:", round(HoldMisclass[[f]], 4), "% \n",
        TreeType, DataSplit, "Train precision:", round(TrainPrec[[f]], 4), "% \n",
        TreeType, DataSplit, "Test precision:", round(TestPrec[[f]], 4), "% \n",
        TreeType, DataSplit, "Hold precision:", round(HoldPrec[[f]], 4), "% \n"
        
    )
  }
}


WTrainTree = tree(AllStar ~., WholeTrain)
plot(WTrainTree)
text(WTrainTree, pretty = 1, srt = 10, cex = .65, col = "red")

PrintInfo(Tree = WTrainTree, Train = WholeTrain, Test = WholeTest, Hold = WholeHold, DataSplit = )

WTrainPred = predict(WTrainTree, WholeTrain, type = "class")
WTestPred = predict(WTrainTree, WholeTest, type = "class")
WHoldPred = predict(WTrainTree, WholeHold, type = "class")

WTrainTable = table(WTrainPred, WholeTrain$AllStar)
WTestTable = table(WTestPred, WholeTrain$AllStar)
WTHoldTable = table(WHoldPred, WholeHold$AllStar)

WTrainMisclass = (WTrainTable[1,2] + WTrainTable[2,1]) / sum(WTrainTable)
WTestMisclass =  (WTestTable[1,2] + WTestTable[2,1]) / sum(WTestTable)
WHoldMisclass = (WTHoldTable[1,2] + WTHoldTable[2,1]) / sum(WTHoldTable)

WTrainPrec = WTrainTable[2,2] / sum(WTrainTable[2,])
WTestPrec =  WTestTable[2,2] / sum(WTestTable[2,])
WHoldPrec = WTHoldTable[2,2] / sum(WTHoldTable[2,])

cat("Train misclassification: ", round(WTrainMisclass, 4), "% \n",
    "Test misclassification: ", round(WTestMisclass, 4), "% \n",
    "Hold misclassification: ", round(WHoldMisclass, 4), "% \n",
    "Test precision: ", round(WTrainPrec, 4), "% \n",
    "Train precision: ", round(WTestPrec, 4), "% \n",
    "Hold precision: ", round(WHoldPrec, 4), "% \n",
    sep =""
    )


for( f in 1:length(PosDataSets)){
  PosTrainTrees[[f]] = tree(PosTrain[[f]]$AllStar ~., PosTrain[[f]])
  
  PTrainPreds[[f]] = predict(PosTrainTrees[[f]], PosTrain[[f]], type = "class")
  PTestPreds[[f]] = predict(PosTrainTrees[[f]], PosTest[[f]], type = "class")
  PHoldPreds[[f]] = predict(PosTrainTrees[[f]], PosHold[[f]], type = "class")
  
  PTrainTables[[f]] = table(PTrainPreds[[f]], PosTrain[[f]]$AllStar)
  PTestTables[[f]] = table(PTestPreds[[f]], PosTest[[f]]$AllStar)
  PTHoldTables[[f]] = table(PHoldPreds[[f]], PosHold[[f]]$AllStar)
  
  PTrainMisclasses[[f]] = (PTrainTables[[f]][1,2] + PTrainTables[[f]][2,1]) / sum(PTrainTables[[f]])
  PTestMisclasses[[f]] =  (PTestTables[[f]][1,2] + PTestTables[[f]][2,1]) / sum(PTestTables[[f]])
  PHoldMisclasses[[f]] = (PTHoldTables[[f]][1,2] + PTHoldTables[[f]][2,1]) / sum(PTHoldTables[[f]])
  
  PTrainPrecs[[f]] = PTrainTables[[f]][2,2] / sum(PTrainTables[[f]][2,])
  PTestPrecs[[f]] =  PTestTables[[f]][2,2] / sum(PTestTables[[f]][2,])
  PHoldPrecs[[f]] = PTHoldTables[[f]][2,2] / sum(PTHoldTables[[f]][2,])
  
  
  cat("################################################ ", Positions[[f]], "\n",
      "Train misclassification: ", round(PTrainMisclasses[[f]], 4), "% \n",
      "Test misclassification: ", round(PTestMisclasses[[f]], 4), "% \n",
      "Hold misclassification: ", round(PHoldMisclasses[[f]], 4), "% \n",
      "Test precision: ", round(PTrainPrecs[[f]], 4), "% \n",
      "Train precision: ", round(PTestPrecs[[f]], 4), "% \n",
      "Hold precision: ", round(PHoldPrecs[[f]], 4), "% \n", sep = ""
  )
  
}


WBagTrainTree = randomForest(AllStar ~ ., data = WholeTrain, mtry = Bags)
varImpPlot(WBagTrainTree)


WBagTrainPred = predict(WBagTrainTree, WholeTrain, type = "class")
WBagTestPred = predict(WBagTrainTree, WholeTest, type = "class")
WBagHoldPred = predict(WBagTrainTree, WholeHold, type = "class")

WBagTrainTable = table(WBagTrainPred, WholeTrain$AllStar)
WBagTestTable = table(WBagTestPred, WholeTest$AllStar)
WBagHoldTable = table(WBagHoldPred, WholeHold$AllStar)

WBagTrainMisclass = (WBagTrainTable[1,2] + WBagTrainTable[2,1]) / sum(WBagTrainTable)
WBagTestMisclass =  (WBagTestTable[1,2] + WBagTestTable[2,1]) / sum(WBagTestTable)
WHoldMisclass = (WBagHoldTable[1,2] + WBagHoldTable[2,1]) / sum(WBagHoldTable)

WTrainPrec = WBagTrainTable[2,2] / sum(WBagTrainTable[2,])
WTestPrec =  WBagTestTable[2,2] / sum(WBagTestTable[2,])
WHoldPrec = WBagHoldTable[2,2] / sum(WBagHoldTable[2,])

cat("Bag Train misclassification: ", round(WTrainMisclass, 4), "% \n",
    "Bag Test misclassification: ", round(WTestMisclass, 4), "% \n",
    "Bag Hold misclassification: ", round(WHoldMisclass, 4), "% \n",
    "Bag Test precision: ", round(WTrainPrec, 4), "% \n",
    "Train precision: ", round(WTestPrec, 4), "% \n",
    "Hold precision: ", round(WHoldPrec, 4), "% \n",
    sep =""
)




PrintInfo(Tree = WBagTrainTree, Train = WholeTrain, Test = WholeTest, Hold = WholeHold, TreeType = "Bagged", DataSplit = "Whole")