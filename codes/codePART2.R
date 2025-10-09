
donnees <- read.csv(file = "datagenus.csv", sep = "\t", dec = ",")
View(donnees)

# 1 ---- calculs de var

# a/ var Y

donnees$treedensity <- rowSums(donnees[, 2:28]) / donnees$surface

# b/ var explicatives


vars_geo <- c("lat", "lon", "altitude", "pluvio_yr", paste0("pluvio_", 1:12))

donnees[paste0(vars_geo, "_root")] <- donnees[vars_geo]^2

donnees$geology <- as.factor(donnees$geology)
indics_geology <- model.matrix(~ geology - 1, data = donnees)
colnames(indics_geology) <- paste0("geo_indic_", levels(donnees$geology))
donnees <- cbind(donnees, indics_geology)

vars_evi <- paste0("evi_", 1:23)

vars_geo_root <- paste0(vars_geo, "_root")
indics_geology_names <- grep("^geo_indic_", names(donnees), value = TRUE)
vars_exp <- c(vars_geo, vars_geo_root, indics_geology_names, vars_evi)

donnees_exp <- donnees[, vars_exp]


View(donnees_exp)



# 2 ---- regression sur composantes principales

# a/ ACP réduite globale des var explicatives

acp <- prcomp(donnees_exp, scale. = TRUE)
summary(acp)
plot(acp, type = "l", main = "Scree plot - Variance expliquée")


library(factoextra)
fviz_eig(acp, addlabels = TRUE, ylim = c(0, 50), xlab=" ", ylab="Pourcentage de variance expliquée")
# on retient les 4 premières composantes

# b/ modélisation de la densité à partir des compos principales

donnees_acp <- as.data.frame(acp$x[, 1:4])
names(donnees_acp) <- c("PC1", "PC2", "PC3", "PC4")

donnees_acp$treedensity <- donnees$treedensity

modele <- lm(treedensity ~ PC1 + PC2 + PC3 + PC4, data = donnees_acp)
summary(modele)


Y_obs <- donnees_acp$treedensity
Y_pred <- predict(modele)

plot(Y_obs, Y_pred,
     xlab = "Y observé (treedensity)",
     ylab = "Y prédit (Ŷ)",
     main = "Comparaison Y observé vs Y prédit")
abline(a = 0, b = 1, col = "red", lwd = 2)


abline(lm(Y_pred ~ Y_obs), col = "blue", lwd = 2, lty = 2)
legend("topright",
       legend = c("Parfaite prédiction", "Tendance réelle"),
       col = c("red", "blue"),
       lty = c(1, 2), lwd = 2)


# c/  Retrouver les coefficients des variables originelles dans le prédicteur linéaire 

# Coefficients de la régression sur les composantes
coef_modele <- coef(modele)[-1]  # (on enlève l’intercept)

# Coefficients de l'ACP (les loadings)
loadings <- acp$rotation[, 1:4]  # les 3 premières composantes

# Calcul des coefficients des variables originales
coef_originaux <- as.matrix(loadings) %*% as.matrix(coef_modele)

# Créer un tableau clair
coef_vars <- data.frame(
  Variable = rownames(loadings),
  Coefficient = coef_originaux[,1]
)

coef_vars


library(ggplot2)

coef_vars_sorted <- coef_vars[order(abs(coef_vars$Coefficient), decreasing = TRUE),]

ggplot(coef_vars_sorted, aes(x = reorder(Variable, Coefficient), y = Coefficient)) +
  geom_col() +
  coord_flip() +
  ylab("Coefficient dans le prédicteur") +
  xlab("Variable originale") +
  ggtitle("Importance relative des variables dans le modèle final")

#################

library(factoextra)


fviz_pca_var(acp, 
             col.var = "cos2",    
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,    
             title = "Cercle des corrélations (variables)")


fviz_pca_var(acp, 
             axes = c(3, 4),      
             col.var = "cos2",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,
             title = "Cercle des corrélations (axes 3 et 4)")


#################

# d/ corriger la linéarité de la liaison

#donnees_acp$treedensity_log <- ifelse(donnees_acp$treedensity > 0, log(donnees_acp$treedensity),0)
#summary(donnees_acp$treedensity_log)
#hist(donnees_acp$treedensity_log, main = "Distribution de log(treedensity)", xlab = "log(Y)")
#modele_log <- lm(treedensity_log ~ PC1 + PC2 + PC3, data = donnees_acp)
#summary(modele_log)
#Y_hat_log <- predict(modele_log)
#Y_hat <- ifelse(Y_hat_log > 0, exp(Y_hat_log), 0)
#plot(donnees_acp$treedensity, Y_hat,
     #xlab = "Y observé (treedensity)",
     #ylab = "Y prédit transformé log->original",
     #main = "Prédiction après transformation log",
     #pch = 19, col = "black")
#abline(a = 0, b = 1, col = "red", lwd = 2)

