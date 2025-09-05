# GAM modeling and dependence measures
library(mgcv)
library(energy)
library(HSIC)
library(Hmisc)
library(IndependenceTests)
library(corrplot)
library(dplyr)
library(ggplot2)

# --- 1. Fit GAM model ---
gam_model <- gam(SOC ~ pH + s(Moisture) + Nitrogen + LandUse, data = soil_data)
summary(gam_model)

# --- 2. Plot smooth term for Moisture ---
plot(gam_model, select = 1, shade = TRUE, main = "Effect of Soil Moisture on SOC")

# --- 3. Plot categorical effect of LandUse ---
landuse_effect <- predict(gam_model, type = "terms", se.fit = TRUE)
landuse_df <- data.frame(
  LandUse = soil_data$LandUse,
  Effect = landuse_effect$fit[, "LandUse"],
  SE = landuse_effect$se.fit[, "LandUse"]
)

ggplot(landuse_df, aes(x = LandUse, y = Effect)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = Effect - 2*SE, ymax = Effect + 2*SE), width = 0.2) +
  theme_minimal() +
  labs(title = "Land Use Effects on SOC", y = "Effect (GAM term)")

# --- 4. Compute nonparametric dependence measures ---
predictors <- soil_data %>% select(pH, Moisture, Nitrogen)
SOC <- soil_data$SOC

dependence_list <- lapply(predictors, function(x) {
  c(
    Kendall = cor(x, SOC, method = "kendall"),
    Spearman = cor(x, SOC, method = "spearman"),
    HoeffdingD = hoeffd(x, SOC),
    TauStar = tauStar(x, SOC, B = 1000)$statistic,
    dCor = dcor(x, SOC),
    HSIC = HSIC.test(as.matrix(x), as.matrix(SOC), nboot = 1000)$statistic
  )
})

dependence_df <- do.call(rbind, dependence_list)
dependence_df <- data.frame(Predictor = rownames(dependence_df), dependence_df)
print(dependence_df)

# --- 5. Generate heatmap of pairwise tau* dependence ---
all_vars <- soil_data %>% select(SOC, pH, Moisture, Nitrogen)
n_vars <- ncol(all_vars)
heat_mat <- matrix(0, nrow = n_vars, ncol = n_vars)
colnames(heat_mat) <- rownames(heat_mat) <- colnames(all_vars)

for(i in 1:n_vars){
  for(j in 1:n_vars){
    heat_mat[i,j] <- tauStar(all_vars[[i]], all_vars[[j]], B = 1000)$statistic
  }
}

corrplot(heat_mat, method = "color", addCoef.col = "black", tl.col = "black",
         title = "Pairwise tau* Dependence Heatmap", mar=c(0,0,1,0))
