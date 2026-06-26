library(terra)
library(dplyr)
library(readxl)
library(sf)
library(caret)
library(ggplot2)
library(yardstick)
library(raster)

validation <- read_excel("D:/1940s_backup/training/Validation_TableToExcel_with_coords.xlsx")

classLayer <- rast("F:/geo1940s/predictions/classLayer.tif")
crs(classLayer)

#rewrite class labels to match the raster data
# 1 = forest, 2 = woodland, 3 = impervious, 4 = other/field
validation$Class[validation$Class == "fi"] <- 4
validation$Class[validation$Class == "i"] <- 3
validation$Class[validation$Class == "w"] <- 2
validation$Class[validation$Class == "f"] <- 1

validation$Class <- as.numeric(validation$Class)

validation_sf_points <- st_as_sf(
  validation,
  coords = c("X", "Y"),
  crs = crs(classLayer)
)

validation_vect <- vect(validation_sf_points)

extracted_vals <- extract(classLayer, validation_vect)


validation$PredictedClass <- extracted_vals$forest_predict__2088
validation$PredictedClass <- as.numeric(validation$PredictedClass)

write.csv(validation, "F:/geo1940s/predictions/validation.csv")

matrix <- confusionMatrix(factor(validation$PredictedClass, levels = c(1, 2, 3, 4)), 
                          factor(validation$Class, levels = c(1, 2, 3, 4)))

print(matrix)

matrix_df <- as.data.frame(matrix$table)


ggplot(data = matrix_df, aes(x = Reference, Y = Prediction, fill = Freq)) +
  geom_tile(color = "black") +
  scale_fill_gradient(low = "lightblue", high = "darkblue")


table <- table(validation$PredictedClass, validation$Class)
plot(table)

typeof(validation$PredictedClass)

heatmap(table)

cm <- conf_mat(matrix_df, Reference, Prediction)

autoplot(cm, type = "heatmap") +
  scale_fill_gradient(low = "lightblue", high = "darkblue")



test <- rast("C:/Users/czeglars/Downloads/img_1.tif")
cropped_classLayer_extent <- extent(463355.8, 463868.3, 4768104, 4768617)
cropped_classLayer <- crop(classLayer, cropped_classLayer_extent)
plot(cropped_classLayer)


writeRaster(cropped_classLayer, "F:/geo1940s/predictions/test_classLayer.tif")

values(cropped_classLayer_no_field) <- ifelse(values(cropped_classLayer_no_field) == 4, NA, values(cropped_classLayer_no_field))
plot(cropped_classLayer_no_field, add = TRUE)

plot(test, legend = FALSE)

training_img_1 <- rast("F:/GeoRef/training_samples/img_1.tif")
cropped_classLayer_extent_training <- extent(463355.8, 463483.8, 4768489, 4768617)
cropped_traing_classLayer <- crop(classLayer, cropped_classLayer_extent_training)

plot(training_img_1, legend = FALSE)
cropped_traing_classLayer_nf <- cropped_traing_classLayer
values(cropped_traing_classLayer_nf) <- ifelse(values(cropped_traing_classLayer_nf) == 4, NA, values(cropped_traing_classLayer_nf))
plot(cropped_traing_classLayer_nf, add = TRUE)
writeRaster(cropped_traing_classLayer, "F:/geo1940s/predictions/training_classLayer.tif", overwrite=TRUE)
