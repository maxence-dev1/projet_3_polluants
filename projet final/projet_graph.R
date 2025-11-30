

#-----------------------Matrice de corrélation
#D'abord on regardes quelles sont les dates les plus représentées
a = unique(all_info_matrix_NO2_F[,6])
unique(all_info_matrix_PM10_F[,6])
unique(all_info_matrix_PM25_F[,6])


#On choisit la plus représentée (a peu pret) sur les trois polluants
for (date in a) {
  print(paste("NO2", date, nrow(all_info_matrix_NO2_F[all_info_matrix_NO2_F[,6] == date, , drop = FALSE])))
  print(paste("PM10", date, nrow(all_info_matrix_PM10_F[all_info_matrix_PM10_F[,6] == date, , drop = FALSE])))
  print(paste("PM25", date, nrow(all_info_matrix_PM25_F[all_info_matrix_PM25_F[,6] == date, , drop = FALSE])))
  print('__________________________')
}
#On recup dans x,y,z les lignes juste avec cette date (replacer la date)
y = all_info_matrix_PM10_F[all_info_matrix_PM10_F[,6] == "2022-10-16 18:00:00", , drop = FALSE]
x = all_info_matrix_NO2_F[all_info_matrix_NO2_F[,6] == "2022-10-16 18:00:00", , drop = FALSE][1:nrow(y),]

z = all_info_matrix_PM25_F[all_info_matrix_PM25_F[,6] == "2022-10-16 18:00:00", , drop = FALSE][1:nrow(y),]

#On fait la matrice

 a = as.matrix(cbind(
   as.numeric(x[,4]),
   as.numeric(y[,4]),
   as.numeric(z[,4])
 ))


colnames(a) = c('NO2', 'PM10', 'PM25')


#On fait le rendu

library(corrplot)
cor_matrix <- cor(a, use = "complete.obs")
cor_matrix

corrplot(cor_matrix,
         method = "circle",
         type = "full",
         order = "hclust",
         tl.cex = 1.2,
         tl.col = "black",
         col = colorRampPalette(c("#B2182B", "white", "#2166AC"))(200),
         addCoef.col = "black",  # Affiche les valeurs de corrélation
         number.cex = 0.7,
         mar = c(0, 0, 1, 0))    # Réduit les marges

title("Matrice de Corrélation Norvege", line = 4)





