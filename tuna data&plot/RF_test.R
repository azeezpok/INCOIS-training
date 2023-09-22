library(randomForest)
library(dplyr)
set.seed(123) 

# Load your fisheries data (replace 'train_data.csv' and 'validate_data.csv' with your actual data files)
train_data <- read.csv("~/SDM_TUNA/CMS data/traindata1.csv")
validate_data <- read.csv("~/SDM_TUNA/CMS data/validata1.csv")
head(validate_data)

# Check the structure of your data
str(train_data)

head(validate_data)

# Replace 'CPUE' with your actual response variable name
set.seed(456)
rf_model.500 <- randomForest(ln_cpue ~ ., data = train_data, ntree = 500)
rf_model.250 <- randomForest(ln_cpue ~ ., data = train_data, ntree = 250)
rf_model.750 <- randomForest(ln_cpue ~ ., data = train_data, ntree = 750)
?randomForest
print(rf_model.750)

#####model rf simplify######
head(train_data)
train_data.rf<-train_data[,-c(5,7,10)]
set.seed(500)
rf_model.500.simply <- randomForest(ln_cpue ~ ., data = train_data.rf, ntree = 500)

mtry <- tuneRF(train_data.rf[-1],train_data.rf$ln_cpue, ntreeTry=500,
               stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
best.m <- mtry[mtry[, 2] == min(mtry[, 2]), 1]
print(mtry)
print(best.m)

set.seed(456)
rf.500.simply <-randomForest(ln_cpue~.,data=train_data.rf, mtry=best.m, 
                      importance=TRUE,ntree=500)
print(rf.500.simply)


#Evaluate variable importance
importance(rf.500.simply)
varImpPlot(rf.500.simply)

# Make predictions on the validation data
validate_data.rf<-validate_data[,-1]
set.seed(123)
preds.rf_model <- predict(rf.500, newdata = validate_data)

rmse.rf <- sqrt(mean((validata1$ln_cpue - preds.rf_model)^2))
cat("Root Mean Squared Error (RMSE):", rmse, "\n")



plot(rf.500.simply)

plot(rf.500.simply, log="y")

#############CV##########
set.seed(51)
# Training using ‘random forest’ algorithm
rf.cv.simply <- train(ln_cpue~., # Survived is a function of the variables we decided to include
               data = train_data.rf, # Use the train data frame as the training data
               method = 'rf',# Use the 'random forest' algorithm
               trControl = trainControl(method = 'cv', # Use cross-validation
                                        number = 10)) # Use 5 folds for cross-validation
summary(rf.cv)
rf.cv$resample

###########plot######
plot(rf.500.simply)
#install.packages("pdp")
library(pdp)
library(ggplot2)
library(cowplot)
# Single Variable
rf.par.oxy <- partial(rf.500.simply, pred.var = c("oxy"), chull = TRUE)
plot.rf.par.oxy <- autoplot(rf.par.oxy, contour = TRUE)

rf.par.sss <- partial(rf.500.simply, pred.var = c("sss"), chull = TRUE)
plot.rf.par.sss <- autoplot(rf.par.sss, contour = TRUE)

rf.par.chl <- partial(rf.500.simply, pred.var = c("chl"), chull = TRUE)
plot.rf.par.chl <- autoplot(rf.par.chl, contour = TRUE)

rf.par.zsd <- partial(rf.500.simply, pred.var = c("zsd"), chull = TRUE)
plot.rf.par.zsd <- autoplot(rf.par.zsd, contour = TRUE)

rf.par.sst <- partial(rf.500.simply, pred.var = c("sst"), chull = TRUE)
plot.rf.par.sst <- autoplot(rf.par.sst, contour = TRUE)

rf.par.mld <- partial(rf.500.simply, pred.var = c("mld"), chull = TRUE)
plot.rf.par.mld <- autoplot(rf.par.mld, contour = TRUE)


plot_grid(plot.rf.par.oxy,plot.rf.par.sss,plot.rf.par.chl,plot.rf.par.zsd,
             plot.rf.par.sst,plot.rf.par.mld)

rf.par.all.best2 <- partial(rf.500.simply, pred.var = c("oxy", "sss"), chull = TRUE)
plot.rf.par.all.best2 <- autoplot(rf.par.all.best2, contour = TRUE, 
                                  legend.title = "Partial\ndependence")

rf.par.all.best3 <- partial(rf.500.simply, pred.var = c("oxy", "chl"), chull = TRUE)
plot.rf.par.all.best3 <- autoplot(rf.par.all.best3, contour = TRUE, 
                                  legend.title = "Partial\ndependence")
#save plot
fil1 <- here::here("CMS data", "rf_partial depended.jpg")
jpeg(file = fil1,res = 600,height = 7,width = 9,units = "in")
plot_grid(plot.rf.par.oxy,plot.rf.par.sss,plot.rf.par.chl,plot.rf.par.zsd,
          plot.rf.par.sst,plot.rf.par.mld)
dev.off()



fil1 <- here::here("CMS data", "rf_partial_depended2.jpg")
jpeg(file = fil1,res = 600,height = 7,width = 9,units = "in")
autoplot(rf.par.all.best2, contour = TRUE, 
         legend.title = "Partial\ndependence")
dev.off()
###########

#################CPUE prediction on Grid####################
#Improt the raster image for spatial prediction
library(raster)
SST<-raster("CMS data/sst_01_2023.asc")
chl<-raster("CMS data/chl_01_2023.asc")
o2<-raster("CMS data/o2_01_2023.asc")
sss<-raster("CMS data/sss_01_2023.asc")
mld<-raster("CMS data/mld_01_2023.asc")
zsd<-raster("CMS data/zsd_25_01_2023.asc")

# Create an extent object with the desired extent
new_extent <- extent(c(50, 70.25, 0, 25.5))

# Update the extent of the raster
SST1 <- setExtent(SST, new_extent)
mld1 <- setExtent(mld, new_extent)
sss1 <- setExtent(sss, new_extent)

plot(mld1)

#resample the raster image to get same geographical extent and resolution and also made NA to <0
sst.resam= resample(SST1,SST1,resample='bilinear')
sst.r=sst.resam; sst.resam[sst.resam<0]<-NA
sst.r

mld.resam= resample(mld1,SST1,resample='bilinear')
mld.r=mld.resam; mld.resam[mld.resam<0]<-NA
mld.r

sss.resam= resample(sss1,SST1,resample='bilinear')
sss.r=sss.resam; sss.resam[sss.resam<0]<-NA
sss.r

zsd.resam= resample(zsd,SST1,resample='bilinear')
zsd.r=zsd.resam; zsd.resam[zsd.resam<0]<-NA
zsd.r

o2.resam= resample(o2,SST1,resample='bilinear')
o2.r=o2.resam; o2.resam[o2.resam<0]<-NA
o2.r

chl.resam= resample(chl,SST1,resample='bilinear')
chl.r=chl.resam; chl.resam[chl.resam<0]<-NA
chl.r

head(train_data.rf)
envi_grid<-stack(sss.r,mld.r,zsd.r,sst.r,o2.r,chl.r)
names(envi_grid)<-c("sss","mld","zsd","sst", "oxy","chl")
envi_grid

#plot envi grids
plot(envi_grid)
spplot(mld.r,colorkey=TRUE,scales = list(draw = TRUE), 
       xlab = "Longitude (E)", ylab = "Latitude (N)",
       par.settings = list(fontsize = list(text = 12)), at = seq(10, 110, 1),cex.lab=1.5, cex.axis=1.5)

#fil1 <- here::here("CMS data", "chl map.jpg")
jpeg(file = fil1,res = 300,height = 7,width =5,units = "in")
spplot(chl.r,colorkey=TRUE,scales = list(draw = TRUE), 
       xlab = "Longitude (E)", ylab = "Latitude (N)",
       par.settings = list(fontsize = list(text = 12)), at = seq(0.01, 0.7, 0.01),cex.lab=1.5, cex.axis=1.5)
dev.off()

?spplot
library(ggplot2)
library(sf)
library(raster)
library(rnaturalearth)
library(rnaturalearthdata)

#Getting base map
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

#plot predicted grid
plot(predict_grid)

spplot(predict_grid,colorkey=TRUE,scales = list(draw = TRUE), 
       xlab = "Longitude (E)", ylab = "Latitude (N)",
       par.settings = list(fontsize = list(text = 12)), at = seq(0.1, 1, 0.01),cex.lab=1.5, cex.axis=1.5)
#save
fil1 <- here::here("CMS data", "predicted CPUE map.jpg")
jpeg(file = fil1,res = 600,height = 9,width = 7,units = "in")
spplot(predict_grid,colorkey=TRUE,scales = list(draw = TRUE), 
       xlab = "Longitude (E)", ylab = "Latitude (N)",
       par.settings = list(fontsize = list(text = 12)), at = seq(0.1, 1, 0.01),cex.lab=1.5, cex.axis=1.5)
dev.off()