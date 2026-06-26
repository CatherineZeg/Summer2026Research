library(terra)
library(dplyr)


# Image merge ---------

dirP <- "F:/geo1940s/predictions/model2/tiles_256_1"


forestImg <- list()
forestImg_files <- list.files(paste0(dirP,"/forest"))
for(i in 1:length(forestImg_files)) {
  forestImg[[i]] <- rast(paste0(dirP,"/forest/", forestImg_files[[i]]))
}

forestAll <- vrt(sprc(forestImg))
plot(forestAll)
writeRaster(forestAll, "F:/geo1940s/predictions/forestAll_1.tif")

woodlandImg <- list()
woodlandImg_files <- list.files(paste0(dirP,"/woodland"))
for(i in 1:length(woodlandImg_files)) {
  woodlandImg[[i]] <- rast(paste0(dirP,"/woodland/", woodlandImg_files[[i]]))
}

woodlandAll <- vrt(sprc(woodlandImg))
plot(woodlandAll)
writeRaster(woodlandAll, "F:/geo1940s/predictions/woodlandAll_1B.tif", gdal = c("BIGTIFF=YES"))


imperviousImg <- list()
imperviousImg_files <- list.files(paste0(dirP,"/impervious"))
for(i in 1:length(imperviousImg_files)) {
  imperviousImg[[i]] <- rast(paste0(dirP,"/impervious/", imperviousImg_files[[i]]))
}
imperviousAll <- vrt(sprc(imperviousImg))

plot(imperviousAll)
writeRaster(imperviousAll, "F:/geo1940s/predictions/imperviousAll_1B.tif", gdal = c("BIGTIFF=YES"))


# Image merge tile 2 ---------

dirP2 <- "F:/geo1940s/predictions/model2/tiles_256_2"

forestImg2 <- list()
forestImg2_files <- list.files(paste0(dirP2,"/forest"))
for(i in 1:length(forestImg2_files)) {
  forestImg2[[i]] <- rast(paste0(dirP2,"/forest/", forestImg2_files[[i]]))
}
forestAll2 <- vrt(sprc(forestImg2))
plot(forestAll2)
writeRaster(forestAll2, "F:/geo1940s/predictions/forestAll_2.tif", gdal = c("BIGTIFF=YES"))


woodlandImg2 <- list()
woodlandImg2_files <- list.files(paste0(dirP2,"/woodland"))
for(i in 1:length(woodlandImg2_files)) {
  woodlandImg2[[i]] <- rast(paste0(dirP2,"/woodland/", woodlandImg2_files[[i]]))
}

woodlandAll2 <- vrt(sprc(woodlandImg2))
plot(woodlandAll2)
writeRaster(woodlandAll2, "F:/geo1940s/predictions/woodlandAll_2.tif", gdal = c("BIGTIFF=YES"))


imperviousImg2 <- list()
imperviousImg2_files <- list.files(paste0(dirP2,"/impervious"))
for(i in 1:length(imperviousImg2_files)) {
  imperviousImg2[[i]] <- rast(paste0(dirP2,"/impervious/", imperviousImg2_files[[i]]))
}
imperviousAll2 <- vrt(sprc(imperviousImg2))

plot(imperviousAll2)
writeRaster(imperviousAll2, "F:/geo1940s/predictions/imperviousAll_2.tif", gdal = c("BIGTIFF=YES"))


# Image merge tile 3 ---------
dirP3 <- "F:/geo1940s/predictions/tiles_256_3"

forestImg3 <- list()
forestImg3_files <- list.files(paste0(dirP3,"/forest"))
for(i in 1:length(forestImg3_files)) {
  forestImg3[[i]] <- rast(paste0(dirP3,"/forest/", forestImg3_files[[i]]))
}
forestAll3 <- vrt(sprc(forestImg3))

writeRaster(forestAll3, "F:/geo1940s/predictions/forestAll_3.tif", gdal = c("BIGTIFF=YES"))


woodlandImg3 <- list()
woodlandImg3_files <- list.files(paste0(dirP3,"/woodland"))
for(i in 1:length(woodlandImg3_files)) {
  woodlandImg3[[i]] <- rast(paste0(dirP3,"/woodland/", woodlandImg3_files[[i]]))
}

woodlandAll3 <- vrt(sprc(woodlandImg3))
plot(woodlandAll3)
writeRaster(woodlandAll3, "F:/geo1940s/predictions/woodlandAll_3.tif", gdal = c("BIGTIFF=YES"))


imperviousImg3 <- list()
imperviousImg3_files <- list.files(paste0(dirP3,"/impervious"))
for(i in 1:length(imperviousImg3_files)) {
  imperviousImg3[[i]] <- rast(paste0(dirP3,"/impervious/", imperviousImg3_files[[i]]))
}
imperviousAll3 <- vrt(sprc(imperviousImg3))

plot(imperviousAll3)
writeRaster(imperviousAll3, "F:/geo1940s/predictions/imperviousAll_3.tif", gdal = c("BIGTIFF=YES"))

##################################
##################################
# read in data part 2


# Merge tile offsets ------


woodlandAll <- rast("D:/1940s_backup/predictions/woodlandAll_1B.tif")
woodlandAll2 <- rast("F:/geo1940s/predictions/woodlandAll_2.tif")
woodlandAll3 <- rast("D:/1940s_backup/predictions/woodlandAll_3.tif")

woodland2rs <- resample(woodlandAll2, woodlandAll, gdal = c("BIGTIFF=YES"))
woodland3rs <- resample(woodlandAll3, woodlandAll,  gdal = c("BIGTIFF=YES"))

woodlandStack <- c(woodlandAll, woodland2rs, woodland3rs)
woodlandLayer <- max(woodlandStack, na.rm=TRUE)

woodlandDf <- values(woodlandAll, mat = FALSE)
woodlandDf2 <- values(woodland2rs, mat = FALSE)
woodlandDf3 <- values(woodland3rs, mat = FALSE)
hasValues(woodlandAll)
sum(!is.na(values))

woodlandMatrix <- cbind(woodlandDf, woodlandDf2, woodlandDf3)

values <- rowMeans(woodlandMatrix, na.rm = TRUE)

woodlandLayer <- woodlandAll
values(woodlandLayer) <- values

plot(woodlandLayer)

writeRaster(woodlandLayer, "F:/geo1940s/predictions/woodlandLayerF.tif", gdal = c("BIGTIFF=YES"))

woodlandMatrix3 <- cbind(woodlandDf, woodlandDf3)

values3 <- rowMeans(woodlandMatrix3, na.rm = TRUE)

woodlandLayer3 <- woodlandAll
values(woodlandLayer3) <- values3
plot(woodlandLayer3)

writeRaster(woodlandLayer3, "D:/1940s_backup/predictions/woodlandLayer3.tif", gdal = c("BIGTIFF=YES"))


forestAll <- rast("D:/1940s_backup/predictions/forestAll_1.tif")
#forestAll2 <- rast("D:/1940s_backup/predictions/forestAll_2.tif")
forestAll3 <- rast("D:/1940s_backup/predictions/forestAll_3.tif")

plot(forestAll)
forest2rs <- resample(forestAll2, forestAll, gdal = c("BIGTIFF=YES"))
forest3rs <- resample(forestAll3, forestAll, gdal = c("BIGTIFF=YES"))

forestDf <- values(forestAll, mat = FALSE)
forestDf2 <- values(forest2rs, mat = FALSE)
forestDf3 <- values(forest3rs, mat = FALSE)

forestMatrix <- cbind(forestDf, forestDf2, forestDf3)

values <- rowMeans(forestMatrix, na.rm = TRUE)

forestLayer <- forestAll
values(forestLayer) <- values

plot(forestLayer)

writeRaster(forestLayer, "F:/geo1940s/predictions/forestLayer.tif", gdal = c("BIGTIFF=YES"))


forestMatrix3 <- cbind(forestDf, forestDf3)

values3 <- rowMeans(forestMatrix3, na.rm = TRUE)

forestLayer3 <- forestAll
values(forestLayer3) <- values3
plot(forestLayer3)

writeRaster(forestLayer3, "D:/1940s_backup/predictions/forestLayer3.tif", gdal = c("BIGTIFF=YES"))



imperviousAll <- rast("D:/1940s_backup/predictions/imperviousAll_1B.tif")
imperviousAll2 <- rast("F:/geo1940s/predictions/imperviousAll_2.tif")
imperviousAll3 <- rast("D:/1940s_backup/predictions/imperviousAll_3.tif")

impervious2rs <- resample(imperviousAll2, imperviousAll, gdal = c("BIGTIFF=YES"))
impervious3rs <- resample(imperviousAll3, imperviousAll, gdal = c("BIGTIFF=YES"))


imperviousDf <- values(imperviousAll, mat = FALSE)
imperviousDf2 <- values(impervious2rs, mat = FALSE)
imperviousDf3 <- values(impervious3rs, mat = FALSE)

imperviousMatrix <- cbind(imperviousDf, imperviousDf2, imperviousDf3)

values <- rowMeans(imperviousMatrix, na.rm = TRUE)

imperviousLayer <- imperviousAll
values(imperviousLayer) <- values
plot(imperviousLayer)

writeRaster(imperviousLayer, "F:/geo1940s/predictions/imperviousLayer.tif", gdal = c("BIGTIFF=YES"))

imperviousMatrix3 <- cbind(imperviousDf, imperviousDf3)

values3 <- rowMeans(imperviousMatrix3, na.rm = TRUE)

imperviousLayer3 <- imperviousAll
values(imperviousLayer3) <- values3
plot(imperviousLayer3)

writeRaster(imperviousLayer3, "D:/1940s_backup/predictions/imperviousLayer3.tif", gdal = c("BIGTIFF=YES"))




# Make final map cover -------------

# remove noise below set threshold

woodlandLayer <- rast("F:/geo1940s/predictions/woodlandLayer.tif")
forestLayer <- rast("F:/geo1940s/predictions/forestLayer.tif")
imperviousLayer <- rast("F:/geo1940s/predictions/imperviousLayer.tif")


# version 2
forestMap <- ifel(forestLayer <= 0.5, 0, forestLayer)
woodlandMap <- ifel(woodlandLayer <= 0.5, 0, woodlandLayer)
imperviousMap <- ifel(imperviousLayer <= 0.4, 0, imperviousLayer)

forestDF <- values(forestMap, mat = FALSE)
woodlandDF <- values(woodlandMap, mat = FALSE)
imperviousDf <- values(imperviousMap, mat = FALSE)
otherDf <- rep(0.25, length(woodlandDF))


allMatrix <- cbind(forestDF, woodlandDF, imperviousDf, otherDf)
maxValues <- max.col(allMatrix)

classMap <- forestLayer
values(classMap) <- maxValues
plot(classMap)

plot(forestLayer)


writeRaster(classMap, "F:/geo1940s/predictions/classLayer.tif", gdal = c("BIGTIFF=YES"))


# binary map of above

treeMapB <- ifel(treeLayer <= 0.3, 0, 1)
waterMapB <- ifel(waterLayer <= 0.95, 0, 1)
shrubMapB <- ifel(shrubLayer <= 0.7, 0, 1)




# need to filter so only one class for each pixel
# take the highest probability

coverStack <- c(treeMap, waterMap, shrubMap)

classR <- which.max(coverStack)

max.col

plot(classR)

#now need to make a rule for determining if the class has a high enough threshold
# need to muliply by binary so turns to zero if too low

treeCalc <- ifel(classR ==1,1,0)
treeClass <- treeMapB*treeCalc
plot(treeClass)

waterCalc <- ifel(classR ==2,1,0)
waterClass <- waterMapB*waterCalc


shrubCalc <- ifel(classR ==3,1,0)
shrubClass <- shrubMapB*shrubCalc



plot(treeClass)
plot(waterClass)
plot(shrubClass)



waterClass2 <- waterClass*2
shrubClass2 <- shrubClass*3


# other will be zero, trees =1, water =2, shrub =3, low =4
finalClass <- treeClass+waterClass2+shrubClass2

plot(finalClass)



writeRaster(finalClass, "/media/hkropp/research/Kolyma_Data/predictions/v2/maps/class2020_k3_v3.tif", filetype="GTiff" )