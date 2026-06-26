#install.packages(c("terra", "dplyr"))
library(terra)
library(dplyr)


imgDir = "D:/geo1940s/aerial_40s"
imgs = list.files(imgDir, pattern=".tif")
imgs = imgs[-grep(".xml", imgs)]
imgs = imgs[-grep(".ovr", imgs)]


img_org <- list()
dims <- list()
for(i in 1:length(imgs)){
  img_org[[i]] = rast(paste0(imgDir,"/",imgs[i]))
  dims[[i]] <- dim(img_org[[i]])[1:2]
}


dimCrop2 <- 2500
img_org[[13]] <- img_org[[13]][dimCrop2:(dims[[13]][1]-dimCrop2),dimCrop2:(dims[[13]][2]-dimCrop2), drop=FALSE]
plot(img_org[[13]], col=grey(1:100/100))

dimCropR2 <- 2650
dimCropC2 <- 3000

img_crop2 = list()
resL = list()
dims = list()
xminV = numeric()
xmaxV = numeric()
yminV = numeric()
ymaxV = numeric()
for(i in 1:length(imgs)){
  dims[[i]] = dim(img_org[[i]])[1:2]
  resL[[i]] = res(img_org[[i]])
  xminV[i] = ext(img_org[[i]])[1]
  xmaxV[i] = ext(img_org[[i]])[2]
  yminV[i] = ext(img_org[[i]])[3]
  ymaxV[i] = ext(img_org[[i]])[4]
  if(i != 13){
    img_crop2[[i]] = img_org[[i]][dimCropR2:(dims[[i]][1]-dimCropR2),dimCropC2:(dims[[i]][2]-dimCropC2), drop=FALSE]
  }else{
    img_crop2[[i]] = img_org[[i]][1400:(dims[[i]][1]-1400),1400:(dims[[i]][2]-1400), drop=FALSE]}
}

#create raster
res_rast <- rast(xmin=min(xminV),xmax=max(xmaxV), ymin=min(yminV),ymax=max(ymaxV),
                 crs="epsg:32619",
                 res=c(0.5,0.5))

plot(res_rast)
for(i in 1:length(imgs)){
  plot(img_crop2[[i]],col=grey(1:100/100),add=TRUE,legend=FALSE)
} 


resamp_img <- list()
for(i in 1:length(imgs)){
  resamp_img[[i]] <- resample(img_crop2[[i]], res_rast)
}

plot(resamp_img[[1]])

# Repeat previous code with new photos
imgDirB = "D:/geo1940s/aerial_40sc"
imgsB = list.files(imgDirB, pattern=".tif")
imgsB = imgsB[-grep(".xml", imgsB)]
imgsB = imgsB[-grep(".ovr", imgsB)]


img_orgB <- list()
dimsB <- list()
crs_B <- list()
for(i in 1:length(imgsB)){
  img_orgB[[i]] = rast(paste0(imgDirB,"/",imgsB[i]))
  crs_B[[i]] = crs(img_orgB[[i]])
  dimsB[[i]] <- dim(img_orgB[[i]])[1:2]
}

# Check that the reference system is the same
for(i in 1:length(crs_B)){
  if(crs_B[[i]] == crs(img_orgB[[21]])){
    print(paste(i, ": true"))
  }
  else{
    print(paste(i, ": false"))
  }
  
}

print(imgsB)

dimCropR2B <- 2650
dimCropC2B <- 3000

img_crop2B = list()
resLB = list()
dimsB = list()
xminVB = numeric()
xmaxVB = numeric()
yminVB = numeric()
ymaxVB = numeric()
for(i in 1:length(imgsB)){
  dimsB[[i]] = dim(img_orgB[[i]])[1:2]
  resLB[[i]] = res(img_orgB[[i]])
  xminVB[i] = ext(img_orgB[[i]])[1]
  xmaxVB[i] = ext(img_orgB[[i]])[2]
  yminVB[i] = ext(img_orgB[[i]])[3]
  ymaxVB[i] = ext(img_orgB[[i]])[4]
  
  if(i >= 1 && i <= 17){
    dimCropR2B <- 2650
    dimCropC2B <- 3500
  }
  else if(i == 49 || i == 51){
    dimCropR2B <- 2000
    dimCropC2B <- 3000
  }
  else if(i == 50){
    dimCropR2B <- 1800
    dimCropC2B <- 3000
  }
  else{
    dimCropR2B <- 2650
    dimCropC2B <- 3000
  }
  img_crop2B[[i]] = img_orgB[[i]][dimCropR2B:(dimsB[[i]][1]-dimCropR2B),dimCropC2B:(dimsB[[i]][2]-dimCropC2B), drop=FALSE]
}

# Create raster
res_rastB <- rast(xmin=min(xminVB),xmax=max(xmaxVB), ymin=min(yminVB),ymax=max(ymaxVB),
                  crs="epsg:32619",
                  res=c(0.5,0.5))
# Plot second set of photos
plot(res_rastB)
for(i in 1:length(imgsB)){
  plot(img_crop2B[[i]],col=grey(1:100/100),add=TRUE,legend=FALSE)
} 

# Resample second group of photos
resamp_imgB <- list()
for(i in 1:length(imgsB)){
  resamp_imgB[[i]] <- resample(img_crop2B[[i]], res_rastB)
}

plot(resamp_imgB[[1]], legend = FALSE)

# Resample all photos
resamp_imgAB <- list()
for(i in 1:(length(imgs) + length(imgsB))){
  if(i <= length(imgs)) {
    resamp_imgAB[[i]] <- resample(img_crop2[[i]], res_rast)
  }
  else{
    resamp_imgAB[[i]] <- resample(img_crop2B[[i - length(imgs)]], res_rastB)
  }
}

# replace above if resampled separately
#resamp_imgAB = c(resamp_img, resamp_imgB)

# test merge
img_resampAB <- do.call(merge, resamp_imgAB)

# mosaic
rsrcAB <- sprc(resamp_imgAB)

img_mosAB <- mosaic(rsrcAB, fun="max")
#plot(img_mosAB,col=grey(1:100/100))

#plot(img_resampAB,col=grey(1:100/100))
#plot(img_mosAB,col=grey(1:100/100))

#writeRaster(img_resampAB,"D:/geo1940s/aerial_40s_merge/merge_testAB.tif")
writeRaster(img_mosAB,"D:/geo1940s/aerial_40s_merge/mos_testC.tif")



