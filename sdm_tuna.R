here::i_am("sdm_tuna.R")
library(readr)
library(dplyr)
library(dismo)
library(gbm)
library(ggplot2)
library(caTools)
library(mapview)
library(SciViews)
#
dir_data <- here::here()
#YFT_data<- read.csv("2016_2019_fish_ocg_arabian_sea_full.csv")
YFT_data<- read_csv("2016_2019_fish_ocg_data_updated.csv")

#crop data to the arabian sea based on lon
YFT_data1<-YFT_data[YFT_data$lon<=70,]
str(YFT_data)

YFT_data2<-data_frame(YFT_data1)

#add projection to plot the points
coordinates(YFT_data2) <- ~ lon + lat
proj4string(YFT_data2) <- "epsg:4326"
mapview(YFT_data2)

#YFT_data<- read.csv("HSI.csv",header = T)
str(YFT_data)
head(YFT_data)

hist(YFT_data1$mean_cpue)
hist(log(YFT_data1$mean_cpue+1))
#hist(ln(YFT_data$mcpue)+1)

boxplot(log(YFT_data1$mean_cpue))

head(YFT_data1)
eke<-0.5*(YFT_data1$u^2+YFT_data1$v^2)

YFT_data1$eke<-eke
#summary(YFT_data1$eke)

YFT_data1$ln_cpue<-ln(YFT_data1$mean_cpue+1)

hist(YFT_data1$ln_cpue)

YFT_data3<-YFT_data1%>%dplyr::select(c("ln_cpue","sss","mld","zsd","ssh","sst",
                                      "zeu","oxy","chl","eke"))

##remove outlier
#outlier removed from ribbonfish catch in ribbon.tot data frame
library(data.table)
outlierReplace = function(dataframe, cols, rows, newValue = NA) {
  if (any(rows)) {
    set(dataframe, rows, cols, newValue)
  }
}

outlierReplace(YFT_data3, "ln_cpue", which(YFT_data3$ln_cpue> 1.5), NA)

YFT_data3<-na.omit(YFT_data3)
hist(YFT_data3$ln_cpue)
summary(YFT_data3)

#############plt histo cpue##########
# Histogram bin width
install.packages("ggplot2")
library(ggplot2)
ggplot(YFT_data3, aes(x = ln_cpue)) + 
  geom_histogram(colour = 4, fill = "white", 
                 binwidth = 0.1)

#####correlation among variables
#install.packages("Hmisc")
library(Hmisc)
library(ggcorrplot)

flattenCorrMatrix <- function(cormat, pmat) {
  ut <- upper.tri(cormat)
  data.frame(
    row = rownames(cormat)[row(cormat)[ut]],
    column = rownames(cormat)[col(cormat)[ut]],
    cor  =(cormat)[ut],
    p = pmat[ut]
  )
}

var.correlation<-rcorr(as.matrix (YFT_data3))
var.correlation
#a<-flattenCorrMatrix(var.correlation$r,var.correlation$P)
#write.csv(var.correlation$P, 'var.correlation_p.csv')

corr <- round(cor(YFT_data3),2)
set.seed(124)
corr.plot<-ggcorrplot(corr,tl.cex = 15,lab_size = 5, lab = T, digits = 2,legend.title = "Correlation",
           type="lower",outline.col = "white")

fil1 <- here::here("CMS data", "corr.plot.jpg")
jpeg(file = fil1,res = 600,height = 7,width = 9,units = "in")
corr.plot
dev.off()

###########data split######

#split the rdata1 in to training data (70%) and validation data (30%)
set.seed(123)
split=sample.split(YFT_data3$ln_cpue,SplitRatio = 0.7)
traindata<-subset(YFT_data3,split==TRUE)
validata<-subset(YFT_data3,split==FALSE)

#split with geo-tag
set.seed(123)
split=sample.split(YFT_data1$ln_cpue,SplitRatio = 0.7)
traindata_geo<-subset(YFT_data1,split==TRUE)
validata_geo<-subset(YFT_data1,split==FALSE)


head(validata_geo)
head(validata)
traindata<-na.omit(traindata)
summary(traindata)

fil <- here::here("CMS data", "validata_geo.csv")
write.csv(validata_geo, file = fil, row.names = FALSE)

write.csv(validata_geo, "D:/conference and training/INCOIS training/Training/BRT/validata_geo.csv")
###########RUN BRT###############
library(gbm)
library(caret)
library(tidymodels)
traindata1 <- read_csv("CMS data/traindata1.csv")
traindata1<-data.frame(traindata1)
head(traindata1)

yft.tc4.lr01 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                         tree.complexity =4,learning.rate = 0.01, bag.fraction = 0.6)
yft.tc5.lr005 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                         tree.complexity =5,learning.rate = 0.005, bag.fraction = 0.6)
set.seed(456)
a1 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                          tree.complexity =4,learning.rate = 0.001, bag.fraction = 0.5)
set.seed(456)
a2 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =4,learning.rate = 0.005, bag.fraction = 0.5)
set.seed(456)
a3 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =4,learning.rate = 0.01, bag.fraction = 0.5)
set.seed(456)
a4 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =5,learning.rate = 0.001, bag.fraction = 0.5)
set.seed(456)
a5 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =5,learning.rate = 0.005, bag.fraction = 0.5)
set.seed(456)
a6 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =5,learning.rate = 0.01, bag.fraction = 0.5)
set.seed(456)
a7 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =2,learning.rate = 0.001, bag.fraction = 0.5)
set.seed(456)
a8 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =2,learning.rate = 0.005, bag.fraction = 0.5)
set.seed(456)
a9 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =2,learning.rate = 0.01, bag.fraction = 0.5)
set.seed(456)
a10 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =7,learning.rate = 0.001, bag.fraction = 0.5)
set.seed(456)
a11 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =7,learning.rate = 0.005, bag.fraction = 0.5)
set.seed(456)
a12 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =7,learning.rate = 0.01, bag.fraction = 0.5)

set.seed(456)
a13 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =4,learning.rate = 0.01, bag.fraction = 0.6)
set.seed(456)
a14 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
               tree.complexity =5,learning.rate = 0.01, bag.fraction = 0.6)
set.seed(456)
a15 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                tree.complexity =7,learning.rate = 0.01, bag.fraction = 0.6)

set.seed(456)
a16 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                tree.complexity =4,learning.rate = 0.01, bag.fraction = 0.7)
set.seed(456)
a17 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                tree.complexity =5,learning.rate = 0.01, bag.fraction = 0.7)
set.seed(456)
a18 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                tree.complexity =7,learning.rate = 0.01, bag.fraction = 0.7)

set.seed(456)
a19 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                tree.complexity =7,learning.rate = 0.005, bag.fraction = 0.7)
set.seed(456)
a20 <- gbm.step(data=traindata1, gbm.x = 2:10, gbm.y = 1,family = "gaussian", 
                tree.complexity =7,learning.rate = 0.001, bag.fraction = 0.7)
a18$contributions

######model simplify to remove least important variables#########
head(traindata1)
set.seed(456)
a18.simply <- gbm.step(data=traindata1, gbm.x = c(2:4,6,8,9), gbm.y = 1,family = "gaussian", 
                tree.complexity =7,learning.rate = 0.01, bag.fraction = 0.7)
a18.simply$contributions
gbm.plot.fits(a18.simply)
gbm.plot(a18.simply,smooth=TRUE)

set.seed(456)
a12.simply <- gbm.step(data=traindata1, gbm.x = c(2:4,6,8,9), gbm.y = 1,family = "gaussian", 
                       tree.complexity =7,learning.rate = 0.01, bag.fraction = 0.5)
a12.simply$contributions
gbm.plot.fits(a12.simply)

#########plots#######
fil1 <- here::here("CMS data", "brt.vari.influence.jpg")
jpeg(file = fil1,res = 600,height = 7,width = 9,units = "in")
par(mfrow=c(3,3))
gbm.plot(a12.simply,n.plots=6, smooth=TRUE)
dev.off()

par(mfrow=c(1,1))
gbm.plot(a12.simply, variable.no=2,smooth=TRUE)

#variable nos: 1=sss, 2=mld, 3=zsd,4=sst,5=oxy, 6=chl 

gbm.perspec(a12.simply,6,3,z.range=c(0,0.8), x.label = "", 
            y.label = "", z.label = "", cex.lab=1, cex.axis=1)


#######validate##########
validata1 <- read_csv("CMS data/validata1.csv")
#(2:4,6,8,9)
validata1<-data.frame(validata1)
validata1.a12.simply<-validata1[,-c(1,5,7,10)]
head(validata1)

preds.a12.simply <- predict.gbm(a12.simply, validata1.a12.simply,
                     n.trees=a12.simply$gbm.call$best.trees, type="response")

rmse.brt <- sqrt(mean((validata1$ln_cpue - preds.a12.simply)^2))
cat("Root Mean Squared Error (RMSE):", rmse, "\n")
se.brt<-sd(validata1$ln_cpue - preds.a12.simply)


cv.a12.simply<- train(ln_cpue~zsd+oxy+sss+chl+sst+mld, 
                      data= traindata1, method = "gbm",distribution="gaussian",
                      bag.fraction= 0.5,
                      tuneGrid=expand.grid(n.trees = c(50,75,100),  # Example: Tune number of trees
                                           interaction.depth = c(3,5,7),  # Example: Tune tree depth
                                           shrinkage = c(0.01,0.005,0.001),# Example: Tune learning rate,
                                           n.minobsinnode = c(1, 5)),  # Example: Tune minimum observations in a node),  
                      trControl = trainControl(method = "cv",  number = 10, verboseIter = TRUE))
cv.a12.simply$resample

ffd<- train(ln_cpue~zsd+oxy+sss+chl+sst+mld, data= traindata1, method = "gbm",distribution="gaussian",
            bag.fraction= 0.5, 
            trControl = trainControl(method = "cv",  number = 10, verboseIter = TRUE))

mean(cv.a12.simply$resample$RMSE)
mean(ffd$resample$RMSE)
################
traindata1<- data.frame(traindata)
head(traindata1)

tree_complexity_values <- c(2, 3, 4, 5, 6)
learning_rate_values <- c(0.05, 0.01, 0.005, 0.001,0.0005)
bag_fraction_values <- c(0.4, 0.5, 0.6, 0.7, 0.8)

predictor_names <- colnames(traindata1)[2:10]  # Adjust predictor column names as needed
response_name <- colnames(traindata1)[1]       # Adjust response column name as needed

traindata1[,predictor_names, drop = FALSE]
num_folds <- 10  # Adjust as needed

best_rmse <- Inf
best_params <- NULL
cv_errors_res <- data.frame(params="tc lr bf", mean.cv=NA)

for (tc in tree_complexity_values) {
  for (lr in learning_rate_values) {
    for (bf in bag_fraction_values) {
      print(paste(tc, lr, bf))
      # tc=tree_complexity_values[2]
      # lr=learning_rate_values[2]
      # bf=bag_fraction_values[2]
      # Fit the model with the current hyperparameters
      set.seed(123)
      temp_model <- gbm.step(data = traindata1,
                             gbm.x = predictor_names,
                             gbm.y = response_name,
                             family = "gaussian",
                             tree.complexity = tc,
                             learning.rate = lr,
                             bag.fraction = bf,
                             verbose = FALSE)
      #cat(str(traindata1), "\n")
      #cat(str(temp_model), "\n")
      cat(names(temp_model),"\n")
      
      # Perform cross-validation and calculate RMSE
      cv_results <- train(traindata1[,-1], temp_model$fit, method = "gbm", 
                          trControl = trainControl(method = "cv", number = num_folds))
      cv_error <- sqrt(cv_results$results$RMSE)  # RMSE is a typical evaluation metric for regression
      cv_error_res <- rbind(cv_error_res, 
                            data.frame(params=paste(tc, lr, bf), mean.cv=mean(cv_error)))
      
      # Check if this combination of hyperparameters is better
      if (mean(cv_error) < best_rmse) {
        best_rmse <- mean(cv_error)
        best_params <- list(tree_complexity = tc, learning_rate = lr, bag_fraction = bf)
      }
    }
  }
}