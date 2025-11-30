library(leaflet)
library(corrplot)

measurement = read.csv("openaq.csv", sep = ";")

norway_PM25 = measurement[measurement$Country.Label == "Norway" & measurement$Pollutant == "PM2.5", ]
all_info_PM25 = norway_PM25[, c("Pollutant", "Value", "Unit", "Last.Updated")]
coordonnees_PM25 = unique(norway_PM25$Coordinates)
temps = strptime(all_info_PM25$Last.Updated, format = "%Y-%m-%dT%H:%M:%S")



N_PM25 = length(unique(norway_PM25$Location))
co_PM25 = matrix(0, N_PM25, 2)
for (k in 1:N_PM25) {
  co_PM25[k, 1:2] = as.numeric(unlist(strsplit(coordonnees_PM25[k], ",")))
}

#Par rapport aux reglementations europeennes pm2.
colors = matrix(c(
  0, "#F0FFF4",    # Très bonne qualité
  2, "#DCFFE4",    # Bonne
  5, "#C8F7D0",   # Moyenne
  7, "#A3E9B4",   # Médiocre
  10, "#81D996",   # Mauvaise
  12, "#66CC7F", # Très mauvaise
  15, "#4CAF6A",   # Critique (valeur limite)
  30, "#3D8B55",   # Alerte modérée
  40, "#2E7D40",   # Alerte élevée
  50, "#1B5E20"    # Alerte maximale
), ncol = 2, byrow = TRUE)


seuil_critique = 15


all_info_matrix_PM25_F = matrix(0, nrow = N_PM25, ncol = 7)
nb_capteur_critique = 0

#On prend les mesures du 31 janvier
for (k in 1:N_PM25) {
  if (!is.na(co_PM25[k, 1]) & !is.na(co_PM25[k, 2])) {
    if (format(temps[k], "%Y") == "2025" & format(temps[k], "%m") == "01" & format(temps[k], "%d") == "31" & as.numeric(all_info_PM25$Value[k])>=0) {
      all_info_matrix_PM25_F[k, 1] = as.numeric(co_PM25[k, 1])
      all_info_matrix_PM25_F[k, 2] = as.numeric(co_PM25[k, 2])
      all_info_matrix_PM25_F[k, 3] = as.character(all_info_PM25$Pollutant[k])
      all_info_matrix_PM25_F[k, 4] = as.numeric(all_info_PM25$Value[k])
      all_info_matrix_PM25_F[k, 5] = as.character(all_info_PM25$Unit[k])
      all_info_matrix_PM25_F[k, 6] = as.character(temps[k])
      print(as.character(temps[k]))
      
      if (as.numeric(all_info_PM25$Value[k]) >= seuil_critique) {
        nb_capteur_critique = nb_capteur_critique + 1
      }
      
      if (as.numeric(all_info_PM25$Value[k]) >= as.numeric(colors[10, 1])) {
        all_info_matrix_PM25_F[k, 7] = colors[10, 2]  # Cas ≥ 50 µg/m³
      } else {
        for (i in 1:10) {
          if (as.numeric(all_info_PM25$Value[k]) < as.numeric(colors[i, 1])) {
            all_info_matrix_PM25_F[k, 7] = colors[i, 2]
            break
          }
        }
      }
    }
  }
}
nb_capteur_critique
all_info_matrix_PM25_F = all_info_matrix_PM25_F[apply(all_info_matrix_PM25_F, 1, function(x) all(!is.na(x) & x != 0)), ] #Sup toutes les lignes avec une valeur vide


m <- leaflet() %>%
  addTiles() %>% 
  addCircleMarkers(
    lng = as.numeric(all_info_matrix_PM25_F[,2]),
    lat = as.numeric(all_info_matrix_PM25_F[,1]),
    popup = paste(all_info_matrix_PM25_F[, 3], " : ", round(as.numeric(all_info_matrix_PM25_F[, 4]), 2), " ", all_info_matrix_PM25_F[, 5]),
    stroke = TRUE,                       
    color = "grey",                     
    weight = 2,                         
    opacity = 0.2,                         
    fillColor = all_info_matrix_PM25_F[,7],
    fillOpacity = 0.8,
    radius = 7
  )%>%
  addLegend(
    position = "bottomright",
    colors = colors[,2],
    labels = c("0-2: Très bonne", "2-5", "5-7",
               "7-10: Dégradée", "10-12",
               "12-15", "15-30: Seuil OMS",
               "30-40", "40-50", ">50: Alerte Pollution UE"),
    title = "Qualité de l'air (PM2.5) (µg/m³)",
    opacity = 1
  )%>% addControl(
    html = paste0("<b>Pourcentage des capteurs qui dépassent le seuil critique : </b>", round((nb_capteur_critique * 100) / nrow(all_info_matrix_PM25_F), 1), "%"),
    position = "topright"
  )
m
