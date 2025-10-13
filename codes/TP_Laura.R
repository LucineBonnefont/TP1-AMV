library(readr)
library(dplyr)
library(tidyr)
library(ade4)
library(pls)
library(FactoMineR)
library(factoextra)

data <- read_delim("Datagenus.csv", col_names = TRUE)

for(name in names(data)){
  if(typeof(data[[name]]) == "character"){
    data[[name]] <- lapply(data[[name]], function(x) as.numeric(gsub(",", ".", x)))
  }
  if(typeof(data[[name]])=="list"){
    data[[name]] <- unlist(data[[name]])
  }
}

colSums(is.na(data))

data <- data[-31] # "forest" removed

## Calculs de variables

treedensity <- rowSums(data[, 2:28]) / data[, 69]
names(treedensity) <- "treedensity"

carre_geo <- data.frame(lapply(data[c(29:42, 67, 68)], function(x) x^2))
names(carre_geo) <- lapply(names(carre_geo), function(x) paste0(x,"_carre"))

indic_geo <- acm.disjonctif(data.frame(data$geology)) # 5 factors because levels 1 2 3 5 6 (no 4)
names(indic_geo) <- lapply(names(indic_geo), function(x) gsub("data.", "", x))

explicatives <- data.frame(data[c(29:42, 67, 68)], carre_geo, indic_geo, data[,44:66])

data <- data.frame(treedensity, explicatives)

# https://www.projectpro.io/recipes/check-multicollinearity-r

model <- lm(treedensity ~ ., data=data)
summary(model)

ld.vars <- attributes(alias(model)$Complete)$dimnames[[1]] # https://stackoverflow.com/questions/28885160/vifs-returning-aliased-coefficients-in-r
data <- data[-38] # "geology.6" removed, redundancy in indicators (linear dependance)

library(car)
model <- lm(treedensity ~ ., data=data)
summary(model) # R2 = 0.3285, R2a = 0.2863
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

var <- cor(data)
var_inv <- ginv(var) 
colnames(var_inv) <- colnames(data)
rownames(var_inv) <- colnames(data)
corrplot(var_inv,method='number',is.corr = F)   

data_no_multicol <- data[-c(2,19)] # pluvio_yr and pluvio_yr_carre removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.3283, R2a = 0.2876
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(30,31)] # lat_carre and lon_carre removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.3256, R2a = 0.2863
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(26,27)] # pluvio_9_carre and pluvio_10_carre (and pluvio_9 and pluvio_10) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.3129, R2a = 0.2744
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(21,25)] # pluvio_4_carre and pluvio_8_carre (and pluvio_4 and pluvio_8) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.3127, R2a = 0.2757
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(20,23)] # pluvio_7_carre and pluvio_3_carre (and pluvio_7 and pluvio_3) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.3021, R2a = 0.2661
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(18,21)] # pluvio_1_carre and pluvio_6_carre (and pluvio_1 and pluvio_6) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.301, R2a = 0.2664
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(19,20)] # pluvio_11_carre and pluvio_5_carre (and pluvio_11 and pluvio_5) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.2932, R2a = 0.2598
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(18,19)] # pluvio_12_carre and pluvio_2_carre (and pluvio_12 and pluvio_2) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.2926, R2a = 0.2608
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(16,43)] # lat (above 8) and evi_22 (near 6) removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.2709, R2a = 0.2897
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

data_no_multicol <- data_no_multicol[-c(30,32,42)] # evi_10, evi_12 and evi_23 removed

model <- lm(treedensity ~ ., data=data_no_multicol)
summary(model) # R2 = 0.2606, R2a = 0.2314
vif_values <- vif(model)
barplot(vif_values, main = "VIF Values", col = "steelblue")
abline(h = 5, lwd = 3, lty = 2)

# STOP
# Every "carre" removed but "altitude_carre" where "altitude" got removed instead, both "lat" and "lat_carre" removed, 
# 4 photosynthesis "evi" removed, both "pluvio_yr" and "pluvio_yr_carre" removed

var <- cor(data_no_multicol)
var_inv <- ginv(var) 
#colnames(var_inv) <- colnames(data)
#rownames(var_inv) <- colnames(data)
corrplot(var_inv,method='number',is.corr = F) # un outlier ?

## Régression PLS
# https://www.statology.org/partial-least-squares-in-r/

treedensity <- scale(treedensity)
explicatives <- explicatives[,-37] # "geology.6" removed to avoid warning message "In formals(fun) : argument is not a function" because of linear dependence

is_binary <- sapply(explicatives, function(x) length(unique(x)) == 2 && all(unique(x) %in% c(0, 1)))
is_continuous <- !is_binary
explicatives[, is_continuous] <- scale(explicatives[, is_continuous])
data <- data.frame(treedensity, explicatives)

model <- plsr(treedensity ~., data=data, validation="CV") # K-Fold
summary(model)

# After 48 components, RMSE doesn't drop lower.
# Between the first and last RMSE, there is a 0.1301 gap.
# Between the best and worst RMSE, there is a 0.1322 gap.
# Those are all very small RMSEs.

validationplot(model, val.type="RMSEP", xlab="Nombre de composantes", ylab="RMSE", main="")
abline(v=8, col="red")
abline(v=3, col="red")
validationplot(model, val.type="R2")
abline(v=8, col="red")
abline(v=3, col="red") 

# The 9-th component's RMSE increases by little (then decreases again), that means that 8 components might be optimal.
# Visually, 4 components might be optimal also or even only 3!
# 8 components explain 58.02% of X's variance while 4 components already explain 47.44%.
# After 8 components, Y's variance doesn't increase much.
# Between the 4th and 8th components, it only increases by 4.45% which isn't a lot.
# In order to optimize time in this research, we'll stuck at 4 components.

# https://www.statology.org/partial-least-squares-in-r/
model <- plsr(treedensity ~., data=data, scale=T, ncomp=4, intercept=T)
summary(model)

par(mfrow = c(2,2))      # see plsr package documentation
biplot(model, which = "x") # Default
biplot(model, which = "y")
biplot(model, which = "scores")
biplot(model, which = "loadings")

dev.off()

corrplot(model, comps = 1:4, ploty=T)

# looking at cos2 and ctr PCA-like
X <- model$model[,-1]
scores <- model$scores

cor_vars_comps <- cor(X, scores)     # correlation between variables and components
cos2 <- cor_vars_comps^2

contrib <- sweep(cos2, 2, colSums(cos2), FUN = "/") * 100

round(cos2, 3)
round(contrib, 2)

contrib_df <- as.data.frame(contrib)
contrib_df$Variable <- rownames(contrib_df)
contrib_long <- contrib_df %>%
  pivot_longer(
    cols = -Variable,
    names_to = "Component",
    values_to = "Contribution"
  ) %>%
  filter(Contribution > 3.39) %>%
  arrange(desc(Contribution))
contrib_long <- contrib_long %>%
  mutate(Contribution = round(Contribution, 2))

df_vars <- as.data.frame(cor_vars_comps[, 1:4])
df_vars$Variable <- rownames(df_vars)
df_vars$Type <- "Prédicteurs"
colnames(df_vars)[1:4] <- c("Comp1", "Comp2", "Comp3", "Comp4")

cor_y_comps <- cor(treedensity, scores)
df_y <- data.frame(
  Comp1 = cor_y_comps[1, 1],
  Comp2 = cor_y_comps[1, 2],
  Comp3 = cor_y_comps[1, 3],
  Comp4 = cor_y_comps[1, 4],
  Variable = "treedensity",
  Type = "Réponse",
  stringsAsFactors = FALSE
)
rownames(df_y) <- "treedensity"

df_circle <- rbind(df_vars, df_y)

df_circle$cos2_12 <- df_circle$Comp1^2 + df_circle$Comp2^2
df_circle$cos2_13 <- df_circle$Comp1^2 + df_circle$Comp3^2
df_circle$cos2_14 <- df_circle$Comp1^2 + df_circle$Comp4^2
df_circle$cos2_23 <- df_circle$Comp2^2 + df_circle$Comp3^2
df_circle$cos2_24 <- df_circle$Comp2^2 + df_circle$Comp4^2
df_circle$cos2_34 <- df_circle$Comp3^2 + df_circle$Comp4^2

df_circle$ctr_12 <- df_circle$cos2_12 / sum(df_circle$cos2_12) * 100
df_circle$ctr_13 <- df_circle$cos2_13 / sum(df_circle$cos2_13) * 100
df_circle$ctr_14 <- df_circle$cos2_14 / sum(df_circle$cos2_14) * 100
df_circle$ctr_23 <- df_circle$cos2_23 / sum(df_circle$cos2_23) * 100
df_circle$ctr_24 <- df_circle$cos2_24 / sum(df_circle$cos2_24) * 100
df_circle$ctr_34 <- df_circle$cos2_34 / sum(df_circle$cos2_34) * 100


# 1 & 2
library(ggplot2)
ggplot(df_circle, aes(x = Comp1, y = Comp2, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = cos2_12)) +
  geom_point(aes(color = cos2_12), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  annotate("segment", x = df_y$Comp1, y = df_y$Comp2, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp1, y = df_y$Comp2, color = "red", size = 3) +
  annotate("text", x = df_y$Comp1, y = df_y$Comp2, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 1 et 2",
    color = "cos²"
  )

ggplot(df_circle, aes(x = Comp1, y = Comp2, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = ctr_12)) +
  geom_point(aes(color = ctr_12), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "yellow", high = "green") +
  annotate("segment", x = df_y$Comp1, y = df_y$Comp2, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp1, y = df_y$Comp2, color = "red", size = 3) +
  annotate("text", x = df_y$Comp1, y = df_y$Comp2, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 1 et 2",
    color = "ctr"
  )

# 1 & 3
ggplot(df_circle, aes(x = Comp1, y = Comp3, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = cos2_13)) +
  geom_point(aes(color = cos2_13), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  annotate("segment", x = df_y$Comp1, y = df_y$Comp3, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp1, y = df_y$Comp3, color = "red", size = 3) +
  annotate("text", x = df_y$Comp1, y = df_y$Comp3, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 1 et 3",
    color = "cos²"
  )

ggplot(df_circle, aes(x = Comp1, y = Comp3, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = ctr_13)) +
  geom_point(aes(color = ctr_13), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "yellow", high = "green") +
  annotate("segment", x = df_y$Comp1, y = df_y$Comp3, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp1, y = df_y$Comp3, color = "red", size = 3) +
  annotate("text", x = df_y$Comp1, y = df_y$Comp3, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 1 et 3",
    color = "ctr"
  )

# 1 & 4
ggplot(df_circle, aes(x = Comp1, y = Comp4, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = cos2_14)) +
  geom_point(aes(color = cos2_14), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  annotate("segment", x = df_y$Comp1, y = df_y$Comp4, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp1, y = df_y$Comp4, color = "red", size = 3) +
  annotate("text", x = df_y$Comp1, y = df_y$Comp4, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 1 et 4",
    color = "cos²"
  )

ggplot(df_circle, aes(x = Comp1, y = Comp4, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = ctr_14)) +
  geom_point(aes(color = ctr_14), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "yellow", high = "green") +
  annotate("segment", x = df_y$Comp1, y = df_y$Comp4, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp1, y = df_y$Comp4, color = "red", size = 3) +
  annotate("text", x = df_y$Comp1, y = df_y$Comp4, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 1 et 4",
    color = "ctr"
  )

# 2 & 3
ggplot(df_circle, aes(x = Comp2, y = Comp3, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = cos2_23)) +
  geom_point(aes(color = cos2_23), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  annotate("segment", x = df_y$Comp2, y = df_y$Comp3, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp2, y = df_y$Comp3, color = "red", size = 3) +
  annotate("text", x = df_y$Comp2, y = df_y$Comp3, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 2 et 3",
    color = "cos²"
  )

ggplot(df_circle, aes(x = Comp2, y = Comp3, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = ctr_23)) +
  geom_point(aes(color = ctr_23), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "yellow", high = "green") +
  annotate("segment", x = df_y$Comp2, y = df_y$Comp3, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp2, y = df_y$Comp3, color = "red", size = 3) +
  annotate("text", x = df_y$Comp2, y = df_y$Comp3, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 2 et 3",
    color = "ctr"
  )

# 2 & 4
ggplot(df_circle, aes(x = Comp2, y = Comp4, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = cos2_24)) +
  geom_point(aes(color = cos2_24), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  annotate("segment", x = df_y$Comp2, y = df_y$Comp4, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp2, y = df_y$Comp4, color = "red", size = 3) +
  annotate("text", x = df_y$Comp2, y = df_y$Comp4, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 2 et 4",
    color = "cos²"
  )

ggplot(df_circle, aes(x = Comp2, y = Comp4, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = ctr_24)) +
  geom_point(aes(color = ctr_24), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "yellow", high = "green") +
  annotate("segment", x = df_y$Comp2, y = df_y$Comp4, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp2, y = df_y$Comp4, color = "red", size = 3) +
  annotate("text", x = df_y$Comp2, y = df_y$Comp4, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 2 et 4",
    color = "ctr"
  )

# 3 & 4
ggplot(df_circle, aes(x = Comp3, y = Comp4, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = cos2_34)) +
  geom_point(aes(color = cos2_34), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "skyblue", high = "darkblue") +
  annotate("segment", x = df_y$Comp3, y = df_y$Comp4, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp3, y = df_y$Comp4, color = "red", size = 3) +
  annotate("text", x = df_y$Comp3, y = df_y$Comp4, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 3 et 4",
    color = "cos²"
  )

ggplot(df_circle, aes(x = Comp3, y = Comp4, label = Variable)) +
  geom_segment(aes(xend = 0, yend = 0, color = ctr_34)) +
  geom_point(aes(color = ctr_34), size = 3) +
  geom_text(hjust = 0.5, vjust = -0.8, size = 3.5) +
  geom_circle(aes(x0 = 0, y0 = 0, r = 1), color = "gray", linetype = "dashed") +
  scale_color_gradient(low = "yellow", high = "green") +
  annotate("segment", x = df_y$Comp3, y = df_y$Comp4, xend = 0, yend = 0, color = "red") +
  annotate("point", x = df_y$Comp3, y = df_y$Comp4, color = "red", size = 3) +
  annotate("text", x = df_y$Comp3, y = df_y$Comp4, color = "red", label = "treedensity", hjust = 0.5, vjust = -0.8, size = 3.5) +
  coord_fixed() +
  theme_minimal() +
  labs(
    title = "PLS des composantes 3 et 4",
    color = "ctr"
  )

# linear regressors
coef <- data.frame(model$coefficients)
colnames(coef) <- c("Comp1", "Comp2", "Comp3", "Comp4")
coef_sum <- data.frame(rowSums(coef))
colnames(coef_sum) <- "treedensity"
write.csv(coef_sum, "pls_coef.csv", dec=".", row.names=T, col.names=T)

## Ridge
# LASSO Practical from GLM course
library(glmnet)
library(caret)
library(plotmo)
model.ridge <- glmnet(explicatives, treedensity, family = "gaussian", nlambda = 500, alpha = 0)
model.ridge
plot_glmnet(model.ridge, label = 5)

model.ridge.tune <- train(
  explicatives, as.vector(treedensity), method = "glmnet", metric = "RMSE",
  trControl = trainControl(method = "repeatedcv", number = 5, repeats = 100),
  tuneGrid = data.frame(alpha = 0, lambda = model.ridge$lambda)
)

lambda_opt_ridge <- as.numeric(model.ridge.tune$bestTune[2])
model.ridge.tune$results[model.ridge.tune$results[, 2] == lambda_opt_ridge, ] 
glmnet(explicatives, treedensity, family = "gaussian", lambda = lambda_opt_ridge, alpha = 0)$beta 
plot_glmnet(model.ridge, label = 5, s = lambda_opt_ridge)

ridge_coef <- data.frame(as.vector(glmnet(explicatives, treedensity, family = "gaussian", lambda = lambda_opt_ridge, alpha = 0)$beta))
colnames(ridge_coef) <- "treedensity"
rownames(ridge_coef) <- rownames(df_vars)
write.csv(ridge_coef, "ridge_coef.csv", dec=".", row.names=T, col.names=T)

ridge_metrics <- subset(model.ridge.tune$results, lambda == lambda_opt_ridge)[, c("RMSE", "Rsquared")]
ridge_metrics
nrow(explicatives) * ridge_metrics$RMSE^2      # PRESS

## LASSO
model.lasso <- glmnet(explicatives, treedensity, family = "gaussian", nlambda = 500, alpha = 1)
model.lasso
plot_glmnet(model.lasso, label = 5)

model.lasso.tune <- train(
  explicatives, as.vector(treedensity), method = "glmnet", metric = "RMSE",
  trControl = trainControl(method = "repeatedcv", number = 5, repeats = 100),
  tuneGrid = data.frame(alpha = 0, lambda = model.lasso$lambda)
)

lambda_opt_lasso <- as.numeric(model.lasso.tune$bestTune[2])
model.lasso.tune$results[model.lasso.tune$results[, 2] == lambda_opt_lasso, ] 
glmnet(explicatives, treedensity, family = "gaussian", lambda = lambda_opt_lasso, alpha = 1)$beta 
plot_glmnet(model.lasso, label = 5, s = lambda_opt_lasso)

lasso_coef <- data.frame(as.vector(glmnet(explicatives, treedensity, family = "gaussian", lambda = lamba_opt_lasso, alpha = 1)$beta))
colnames(lasso_coef) <- "treedensity"
rownames(lasso_coef) <- rownames(df_vars)
write.csv(lasso_coef, "lasso_coef.csv", dec=".", row.names=T, col.names=T)

lasso_metrics <- subset(model.lasso.tune$results, lambda == lambda_opt_lasso)[, c("RMSE", "Rsquared")]
lasso_metrics
nrow(explicatives) * lasso_metrics$RMSE^2      # PRESS


