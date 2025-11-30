library(leaflet)
library(corrplot)

measurement = read.csv("openaq.csv", sep = ";")

norway_PM10 = measurement[measurement$Country.Label == "India" & measurement$Pollutant == "PM10", ]
all_info_PM10 = norway_PM10[, c("Pollutant", "Value", "Unit", "Last.Updated")]
coordonnees_PM10 = unique(norway_PM10$Coordinates)
temps = strptime(norway_PM10$Last.Updated, format = "%Y-%m-%dT%H:%M:%S")
N_PM10 = length(unique(norway_PM10$Location))



co_PM10 = matrix(0, N_PM10, 2)
for (k in 1:N_PM10) {
  co_PM10[k, 1:2] = as.numeric(unlist(strsplit(coordonnees_PM10[k], ",")))
}


#Par rapport aux reglementations europeennes pm2.
colors = matrix(c(
  0, "#F0F9FF",    # Très bonne qualité
  7, "#D0EBFF",   # Bonne
  16, "#A5D8FF",   # Moyenne
  25, "#74C0FC",   # Médiocre
  32, "#4DABF7",   # Mauvaise
  40, "#339AF0",   # Très mauvaise
  45, "#228BE6",   # Critique (seuil d'information)
  100, "#1C7ED6",   # Alerte modérée
  200, "#1971C2",   # Alerte élevée
  300, "#1864AB"    # Alerte maximale (seuil d'alerte)
), ncol = 2, byrow = TRUE)
seuil_critique = 45


all_info_matrix_PM10_F = matrix(0, nrow = N_PM10, ncol = 7)
nb_capteur_critique = 0

#On prend les mesures du 31 janvier
for (k in 1:N_PM10) {
  if (!is.na(co_PM10[k, 1]) & !is.na(co_PM10[k, 2])) {
    if (format(temps[k], "%Y") == "2022" & format(temps[k], "%m") == "10" & format(temps[k], "%d") == "31" & as.numeric(all_info_PM10$Value[k])>=0){
      all_info_matrix_PM10_F[k, 1] = as.numeric(co_PM10[k, 1])
      all_info_matrix_PM10_F[k, 2] = as.numeric(co_PM10[k, 2])
      all_info_matrix_PM10_F[k, 3] = as.character(all_info_PM10$Pollutant[k])
      all_info_matrix_PM10_F[k, 4] = as.numeric(all_info_PM10$Value[k])
      all_info_matrix_PM10_F[k, 5] = as.character(all_info_PM10$Unit[k])
      all_info_matrix_PM10_F[k, 6] = as.character(temps[k])
      print(as.character(temps[k]))
  
      if (as.numeric(all_info_PM10$Value[k]) >= seuil_critique) {
        nb_capteur_critique = nb_capteur_critique + 1
      }
      
      if (as.numeric(all_info_PM10$Value[k]) >= as.numeric(colors[10, 1])) {
        all_info_matrix_PM10_F[k, 7] = colors[10, 2]  # Cas ≥ 50 µg/m³
      } else {
        for (i in 1:10) {
          if (as.numeric(all_info_PM10$Value[k]) < as.numeric(colors[i, 1])) {
            all_info_matrix_PM10_F[k, 7] = colors[i, 2]
            break
          }
        }
      }
    }
  }
}
nb_capteur_critique
all_info_matrix_PM10_F = all_info_matrix_PM10_F[apply(all_info_matrix_PM10_F, 1, function(x) all(!is.na(x) & x != 0)), ] #Sup toutes les lignes avec une valeur vide


m <- leaflet() %>%
  addTiles() %>% 
  addCircleMarkers(
    lng = as.numeric(all_info_matrix_PM10_F[,2]),
    lat = as.numeric(all_info_matrix_PM10_F[,1]),
    popup = paste(all_info_matrix_PM10_F[, 3], " : ", round(as.numeric(all_info_matrix_PM10_F[, 4]), 2), " ", all_info_matrix_PM10_F[, 5]),
    stroke = TRUE,                       
    color = "grey",                     
    weight = 2,                         
    opacity = 0.2,                         
    fillColor = all_info_matrix_PM10_F[,7],
    fillOpacity = 0.8,
    radius = 7
  )%>%
  addLegend(
    position = "bottomright",
    colors = colors[,2],  
    labels = c("0-7: Très bonne", "7-16", "16-25",
               "25-32: Dégradée", "32-40",
               "40-45", "45-100: Seuil OMS",
               "100-200", "200-300", ">300: Alerte Pollution UE"),
    title = "Qualité de l'air (PM10) (µg/m³)",
    opacity = 1
  )%>% addControl(
    html = paste0("<b>Pourcentage des capteurs qui dépassent le seuil critique : </b>", round((nb_capteur_critique * 100) / nrow(all_info_matrix_PM10_F), 1), "%"),
    position = "topright"
  )

m
