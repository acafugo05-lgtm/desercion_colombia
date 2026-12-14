# Desercion ~ confArmVio + transfCond + econIleg + EmbAdolec + PAE + 


rm(list = ls())
dev.off()

# librerias y base ------------------------------------------
library(plm)
library(lmtest)
library(sandwich)
library(corrplot)


#cargar datos y acerca de ellos ----
datos <- read.csv(file.choose(), fileEncoding = "UTF-8",
                  colClasses = c(cod_municipio = "character"),
                  na.strings = c("", "NA", "NaN"), strip.white = TRUE)

variables_sin_indice <- c("desercion","desercion_secundaria", "desercion_media", "tasa_desplazamiento", "tasa_homicidios", "tasa_familias_accion",
                          "coca_ha","tasa_fecundidad_15_19",
                          "sgp_alimentacion","sgp_alimentacion_est", "prop_subsidiado", "sedes_conectadas_internet")

variables_full <- c("cod_municipio", "anio", variables_sin_indice)

datos <- datos[order(datos$cod_municipio, datos$anio), ]

#NA
print(colSums(is.na(datos[variables_full])))


#datos limpios sinNA
datos_sinNA <- datos[complete.cases(datos[variables_full]), ] 
datos_sinNA<- datos_sinNA[order(datos_sinNA$cod_municipio, datos_sinNA$anio), ]



graphics.off()
corrplot(mat_cor, method = "square", type = "upper",
         order = "hclust", addCoef.col = "black", number.cex = 0.5,
         tl.col = "black", tl.cex = 0.7,
         col = colorRampPalette(c("darkblue", "#F7F7F7", "lightblue"))(200))


panel <- pdata.frame(datos_sinNA, index = c("cod_municipio", "anio"))


print(pdim(panel))
print(pvar(panel[variables_sin_indice]))


#estimación ----
#estimar diferentes formas funcionales de modelos por EF

desercion<- desercion ~ tasa_homicidios + tasa_desplazamiento + 
  tasa_familias_accion + coca_ha + tasa_fecundidad_15_19

desercion_media <- desercion_media ~ tasa_homicidios + tasa_desplazamiento + 
  tasa_familias_accion + coca_ha + tasa_fecundidad_15_19

desercion_secundaria <- desercion_secundaria ~ tasa_homicidios + tasa_desplazamiento + 
  tasa_familias_accion + coca_ha + tasa_fecundidad_15_19

# Efectos fijos individuales

fijos <- plm(desercion, data = panel, model = "within", effect = "individual")
fijos_media <- plm(desercion, data = panel, model = "within", effect = "individual")
fijos_secundaria <- plm(desercion, data = panel, model = "within", effect = "individual")




fijos2 <- plm(desercion, data = panel1, model = "within", effect = "twoways")
coeftest(fijos2, vcov = vcovHC(fijos2, cluster = "group", type = "HC1"))




print(summary(fijos))
print(summary(fijos_media))
print(summary(fijos_secundaria))



