##########################################################
###### convert shapefiles to raster for masks        ####
###### runs r v4.3.0                                 #####
##########################################################
library(terra)
library(dplyr)

dirD <- "D:/1940s_backup"

# names of all shapefiles
img <- list.files("D:/1940s_backup/training_samples",pattern=".tif")
imgXML <- grepl(".xml",img)
img <- img[imgXML == FALSE ] 


shp_files <- list.files(paste0(dirD, "/shp2"),pattern=".shp")
#XML <- grepl(".xml",shp_files)
#features <- shp_files[XML == FALSE ] 


# my code ----
# grabing only shape files
ends_with_shp <- grepl("\\.shp$", shp_files)
shape_only <- shp_files[ends_with_shp == TRUE]

#grab all forest files
forest_files <- grepl("forest_",shape_only)
forest <- shape_only[forest_files == TRUE]

#grab all impervious files
impervious_files <- grepl("impervious_",shape_only)
impervious <- shape_only[impervious_files == TRUE]

#grab all orchard files
#orchard_files <- grepl("orchard_",shape_only)
#orchard <- shape_only[orchard_files == TRUE]

#grab all shrubland files
#shrubland_files <- grepl("shrubland_",shape_only)
#shrubland <- shape_only[shrubland_files == TRUE]

#grab all woodland files
woodland_files <- grepl("woodland_",shape_only)
woodland <- shape_only[woodland_files == TRUE]

#Kropp code ----
#forest_XML <- grepl(".xml",forest)
#forest <- forest[forest_XML == FALSE ] 


#shrubs <- list.files(paste0(dirD, "/shapefiles/shrub"),pattern=".shp")
#shrubsXML <- grepl(".xml",shrubs)
#shrubs <- shrubs[shrubsXML == FALSE ] 

#trees <- list.files(paste0(dirD, "/shapefiles/taiga"),pattern=".shp")
#treesXML <- grepl(".xml",trees)
#trees <- trees[treesXML == FALSE ] 



# extract numbers and naming info ----
imgNumber <- as.numeric(gsub("\\D","", img))

forestNumber <- as.numeric(gsub("\\D","", forest))
forestName <- gsub(".shp", ".tif",forest)
imperviousNumber <- as.numeric(gsub("\\D","", impervious))
imperviousName <- gsub(".shp", ".tif", impervious) 
#orchardNumber <- as.numeric(gsub("\\D","", orchard))
#orchardName <- gsub(".shp", ".tif", orchard) 
#shrublandNumber <- as.numeric(gsub("\\D","", shrubland))
#shrublandName <- gsub(".shp", ".tif", shrubland) 
woodlandNumber <- as.numeric(gsub("\\D","", woodland))
woodlandName <- gsub(".shp", ".tif", woodland) 



# read in all images ----
imgL <- list()
for(i in 1:length(img)){
  imgL[[i]] <- rast(paste0("D:/1940s_backup/training_samples/",img[i]))
}

#### Water ----
# read in shapefiles
forestL <- list()
for(i in 1:length(forest)){
  forestL[[i]] <- vect(paste0(dirD, "/shp2/",forest[i]))
}  

#plotRGB(imgL[[3]], stretch="lin")

# pull out the corresponding image and convert shapefile to raster
imgPos <- numeric()
forestR <- list()
for(i in 1:length(forest)){
  imgPos <- which(imgNumber == forestNumber[i])
  forestR[[i]] <- rasterize(forestL[[i]], imgL[[imgPos]], background=0)
}

for(i in 1:length(forest)){
  writeRaster(forestR[[i]], paste0("D:/1940s_backup/masks_img/forest/", forestName[i] ))
}

#### shrubland ----
# read in shapefiles
shrublandL <- list()
for(i in 1:length(shrubland)){
  shrublandL[[i]] <- vect(paste0(dirD, "/shp2/", shrubland[i]))
}  

# pull out the corresponding image and convert shapefile to raster
imgPos <- numeric()
shrublandR <- list()
for(i in 1:length(shrubland)){
  imgPos <- which(imgNumber == shrublandNumber[i])
  shrublandR[[i]] <- rasterize(shrublandL[[i]], imgL[[imgPos]], background=0)
}

for(i in 1:length(shrubland)){
  writeRaster(shrublandR[[i]], paste0("D:/GeoRef/masks_img/shrubland/", shrublandName[i] ))
}

#### impervious ----
imperviousL <- list()
for(i in 1:length(impervious)){
  imperviousL[[i]] <- vect(paste0(dirD, "/shp2/", impervious[i]))
}  

# pull out the corresponding image and convert shapefile to raster
imgPos <- numeric()
imperviousR <- list()
for(i in 1:length(impervious)){
  imgPos <- which(imgNumber == imperviousNumber[i])
  imperviousR[[i]] <- rasterize(imperviousL[[i]], imgL[[imgPos]], background=0)
}

for(i in 1:length(impervious)){
  writeRaster(imperviousR[[i]], paste0("D:/1940s_backup/masks_img/impervious/", imperviousName[i] ))
}

#### orchard ----
orchardL <- list()
for(i in 1:length(orchard)){
  orchardL[[i]] <- vect(paste0(dirD, "/shp2/", orchard[i]))
}  

# pull out the corresponding image and convert shapefile to raster
imgPos <- numeric()
orchardR <- list()
for(i in 1:length(orchard)){
  imgPos <- which(imgNumber == orchardNumber[i])
  orchardR[[i]] <- rasterize(orchardL[[i]], imgL[[imgPos]], background=0)
}

for(i in 1:length(orchard)){
  writeRaster(orchardR[[i]], paste0("D:/GeoRef/masks_img/orchard/", orchardName[i] ))
}
#### woodland ----
woodlandL <- list()
for(i in 1:length(woodland)){
  woodlandL[[i]] <- vect(paste0(dirD, "/shp2/", woodland[i]))
}  

# pull out the corresponding image and convert shapefile to raster
imgPos <- numeric()
woodlandR <- list()
for(i in 1:length(woodland)){
  imgPos <- which(imgNumber == woodlandNumber[i])
  woodlandR[[i]] <- rasterize(woodlandL[[i]], imgL[[imgPos]], background=0)
}

for(i in 1:length(woodland)){
  writeRaster(woodlandR[[i]], paste0("D:/1940s_backup/masks_img/woodland/", woodlandName[i] ))
}

#### Taiga ----
# read in shapefiles
treesL <- list()
for(i in 1:length(trees)){
  treesL[[i]] <- vect(paste0(dirD, "/shapefiles/taiga/",trees[i]))
}  

# pull out the corresponding image and convert shapefile to raster
imgPos <- numeric()
treesR <- list()
for(i in 1:length(trees)){
  imgPos <- which(imgNumber == treesNumber[i])
  treesR[[i]] <- rasterize(treesL[[i]], imgL[[imgPos]], background=0)
}


treesName[1]
plotRGB(imgL[[which(imgNumber == treesNumber[8])]], stretch="lin")
plot(treesR[[8]], add=TRUE, legend=FALSE, breaks=c(-0.1,0.9,1.3),
     col=c(NA,"#FF634799"))


for(i in 1:length(trees)){
  writeRaster(treesR[[i]], paste0("/media/hkropp/research/Kolyma_Data/training/Kolyma/v2/u_net_20v2/masks_img/taiga/", treesName[i] ))
}