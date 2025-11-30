library(leaflet)
library(corrplot)

measurement = read.csv("openaq.csv", sep = ";")

unique(measurement$Country.Label)

norway_NO2 = measurement[measurement$Country.Label == "India" & measurement$Pollutant == "NO2", ]

all_info_NO2 = norway_NO2[, c("Pollutant", "Value", "Unit", "Last.Updated")]

coordonnees_NO2 = unique(norway_NO2$Coordinates)

temps = strptime(norway_NO2$Last.Updated, format = "%Y-%m-%dT%H:%M:%S")

N_NO2 = length(unique(norway_NO2$Location))

co_NO2 = matrix(0, N_NO2, 2)
for (k in 1:N_NO2) {
  co_NO2[k, 1:2] = as.numeric(unlist(strsplit(coordonnees_NO2[k], ",")))
}

#Par rapport aux reglementations europeennes pm2.
colors = matrix(c(
  0, "#F3E5FF",    # Très bonne qualité
  4, "#D1C4E9",   # Bonne
  8, "#B39DDB",   # Moyenne
  12, "#9575CD",  # Médiocre
  16, "#7E57C2",  # Mauvaise
  20, "#673AB7",  # Très mauvaise
  25, "#512DA8",  # Critique (seuil d'information)
  50, "#4527A0",  # Alerte modérée
  75, "#311B92",  # Alerte élevée
  100, "#1A0F5F"   # Alerte maximale (seuil d'alerte)
), ncol = 2, byrow = TRUE)
seuil_critique = 25
nb_capteur_critique = 0

all_info_matrix_NO2_F = matrix(0, nrow = N_NO2, ncol = 7)


#On prend les mesures du 31 janvier
for (k in 1:N_NO2) {
  if (!is.na(co_NO2[k, 1]) & !is.na(co_NO2[k, 2])) {
    if (format(temps[k], "%Y") == "2022" & format(temps[k], "%m") == "10" & format(temps[k], "%d") == "31" & as.numeric(all_info_NO2$Value[k])>=0){
      all_info_matrix_NO2_F[k, 1] = as.numeric(co_NO2[k, 1])
      all_info_matrix_NO2_F[k, 2] = as.numeric(co_NO2[k, 2])
      all_info_matrix_NO2_F[k, 3] = as.character(all_info_NO2$Pollutant[k])
      all_info_matrix_NO2_F[k, 4] = as.numeric(all_info_NO2$Value[k])
      all_info_matrix_NO2_F[k, 5] = as.character(all_info_NO2$Unit[k])
      all_info_matrix_NO2_F[k, 6] = as.character(temps[k])
      print(as.character(temps[k]))
      
      if (as.numeric(all_info_NO2$Value[k]) >= seuil_critique) {
        nb_capteur_critique = nb_capteur_critique + 1
      }
      
      if (as.numeric(all_info_NO2$Value[k]) >= as.numeric(colors[10, 1])) {
        all_info_matrix_NO2_F[k, 7] = colors[10, 2]  # Cas ≥ 50 µg/m³
      } else {
        for (i in 1:10) {
          if (as.numeric(all_info_NO2$Value[k]) < as.numeric(colors[i, 1])) {
            all_info_matrix_NO2_F[k, 7] = colors[i, 2]
            break
          }
        }
      }
    }
  }
}
all_info_matrix_NO2_F = all_info_matrix_NO2_F[apply(all_info_matrix_NO2_F, 1, function(x) all(!is.na(x) & x != 0)), ] #Sup toutes les lignes avec une valeur vide


m <- leaflet() %>%
  addTiles() %>% 
  addCircleMarkers(
    lng = as.numeric(all_info_matrix_NO2_F[,2]),
    lat = as.numeric(all_info_matrix_NO2_F[,1]),
    popup = paste(all_info_matrix_NO2_F[, 3], " : ", round(as.numeric(all_info_matrix_NO2_F[, 4]), 2), " ", all_info_matrix_NO2_F[, 5]),
    stroke = TRUE,                       
    color = "grey",                     
    weight = 2,                         
    opacity = 0.2,                         
    fillColor = all_info_matrix_NO2_F[,7],
    fillOpacity = 0.8,
    radius = 7
  )%>%
  addLegend(
    position = "bottomright",
    colors = colors[,2],
    labels = c("0-4: Très bonne", "4-8", "8-12",
               "12-16: Dégradée", "16-20",
               "20-25", "25-50: Seuil OMS",
               "50-75", "75-100", ">100: Alerte Pollution UE"),
    title = "Qualité de l'air (NO2) (µg/m³)",
    opacity = 1
  )%>% addControl(
    html = paste0("<b>Pourcentage des capteurs qui dépassent le seuil critique : </b>", round((nb_capteur_critique * 100) / nrow(all_info_matrix_NO2_F), 1), "%"),
    position = "topright"
  )
m
