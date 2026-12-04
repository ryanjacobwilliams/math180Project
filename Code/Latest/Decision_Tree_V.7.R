####### Intialization

# Data set being used is "Latest Data as of 11.20 in Git Hub
DataSet = read.csv("C:\\Users\\Cyrus\\Documents\\Math_180_project\\Latest Data as of 11.20.csv",
                   na.strings = "#N/A", stringsAsFactors = TRUE)

PlayerNames = DataSet$Player
Season = DataSet$Season

# Removing player names and season as we will not use them as predictors
DataSet = DataSet[,-c(1,2)]

# Individual data set selected by position 
Center = DataSet[DataSet$Position == "C",]
PointG = DataSet[DataSet$Position == "PG",]
PowerF = DataSet[DataSet$Position == "PF",]
ShootG = DataSet[DataSet$Position == "SG",] 
SmallF = DataSet[DataSet$Position == "SF",] 


set.seed(1)
library(tree)
library(randomForest)
library(gbm3)

CheckSumsYN = vector()
CheckSumsY = vector()
CheckSumsN = vector()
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


# Combining the position data sets into a list (a list of data frames)
PosDataSets = list(Center, PointG, PowerF, ShootG, SmallF)


####### Splitting the data up into All Stars and Non-All Stars for train, test
####### validation splits

# The for loop below loops through the list 'PosDataSets' and for each data 
# frame in the list it loops through each row, checks if "YES" occurs in column 
# 3 (All Star "YES" or "NO"). If "YES" does appear, the row number is stored in 
# 'YESIndex', then the first row is removed from 'YESIndex' (as when initialized
# the first row is NA). Then all the rows with "YES" from PosDataSets[[f]] are 
# stored in 'PosDataYes[[f]]' by indexing by 'YESIndex. Finally, the 
# 'YESIndex' is stored in a list, 'YESIndexList' for use later.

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
# 'PosDataNo'. Taken from 'YESIndexList'

for( f in 1:length(PosDataSets) ){
  PosDataNo[[f]] = PosDataSets[[f]][ -YESIndexList[[f]], ]
}

# Checking the rowsums of 'PosDataNo' and 'PosDataYes' to make sure they 
# match the total rows in 'PosDataSets'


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

####### Splitting position data set and the whole data set into 1/3s for train, 
####### test, holdout 

# The for loop below loops through each of the five positions in the lists 
# 'PosDataYes' and 'PosDataNo', first a sample of 2/3s of the data is taken and
# stored in SplitY, then 

for( f in 1:length(PosDataSets) ){
  
  SplitY[[f]] = sample(1:nrow(PosDataYes[[f]]), 2 * nrow( PosDataYes[[f]] ) / 3)
  SplitN[[f]] = sample(1:nrow(PosDataNo[[f]]), 2 * nrow( PosDataNo[[f]] ) / 3)
  
  SplitY2[[f]] = sample(SplitY[[f]], length(SplitY[[f]]) / 2)
  SplitN2[[f]] = sample(SplitN[[f]], length(SplitN[[f]]) / 2)
  
  PosTrainY[[f]] = PosDataYes[[f]][-SplitY[[f]],]
  PosTrainN[[f]] = PosDataNo[[f]][-SplitN[[f]],]
  
  PosTestY[[f]] = PosDataYes[[f]][SplitY2[[f]],]
  PosTestN[[f]] = PosDataNo[[f]][SplitN2[[f]],]
  
  PosHoldY[[f]] = PosDataYes[[f]][SplitY[[f]][-which( SplitY[[f]] %in% SplitY2[[f]] )] , ]
  PosHoldN[[f]] = PosDataNo[[f]][SplitN[[f]][-which( SplitN[[f]] %in% SplitN2[[f]] )], ]
}

SplitW = sample(1:nrow(DataSet), 2 * nrow(DataSet) / 3)
SplitW2 = sample(SplitW, length(SplitW) / 2)

WholeTrain = DataSet[-SplitW,]
WholeTest = DataSet[SplitW2,]
WholeHold = DataSet[SplitW[ -which(SplitW %in% SplitW2)], ]



# Checking that the sum of the rows for the 3 splits for PosDataYes adds up to 
# the same number of rows as the PosDataYes data set

for( f in 1:length( PosDataYes ) ){
  if( nrow( PosTrainY[[f]] ) + nrow( PosTestY[[f]] ) + nrow( PosHoldY[[f]] ) == 
      nrow(PosDataYes[[f]])){
    CheckSumsY[f] = TRUE
  } else
    CheckSumsY[f] = FALSE
}

if(!all(CheckSumsY)){
  stop("'Yes' position data set splits do not match orginal")
}

# Checking that the sum of the rows for the 3 splits for PosDataNo adds up to 
# the same number of rows as the PosDataNO data set

for( f in 1:length( PosDataNo ) ){
  if( nrow( PosTrainN[[f]] ) + nrow( PosTestN[[f]] ) + nrow( PosHoldN[[f]] ) == 
      nrow(PosDataNo[[f]])){
    CheckSumsN[f] = TRUE
  } else
    CheckSumsN[f] = FALSE
}

if(!all(CheckSumsN)){
  stop("'No' position data set splits do not match orginal")
}

# Checking that the sum of the rows for the 3 splits for the whole data set adds
# up to the same number of rows as 'DataSet'

if( nrow( WholeTrain ) + nrow( WholeTest ) + nrow( WholeHold ) != 
    nrow( DataSet )){
  stop("Data set splits does not match orginal")
}


TrainTreeW = tree(AllStar ~., WholeTrain)
plot(BTree)
text(BTree, pretty = 1, srt = 10, cex = .65, col = "red")

TrMSE = mean((DataSet$AllStar - predict(TrainTreeW, WholeTrain))^2)
TeMSE = mean((Carseats.te$Sales - predict(CSTree.tr, Carseats.te))^2)

