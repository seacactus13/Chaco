# Install Library
install.packages("tidyverse")
install.packages("janitor")
install.packages("corrplot")
install.packages("Hmisc")

# Library 
library(tidyverse)
library(janitor)
library(corrplot)
library(Hmisc)

# Import Data
chaco_sites_hydro <- read.csv("data/chaco_sites/chaco_sites_hydrology.csv")

View(chaco_sites_hydro)

# Check for missing values
colSums(is.na(chaco_sites_hydro))

# Choose variables for analysis
hydrology <- chaco_sites_hydro %>% select(field_site, elevation, 
                              chaco_slope,log_flow_accum,
                              NEAR_DIST)

# Review data
print(hydrology)
summary(hydrology)

# Remove field sites for correlation
hydrology_numeric <- hydrology %>%
  select(where(is.numeric))

# Calculate Spearman correlation
cor_matrix <- cor(
  hydrology_numeric,
  method = "spearman",
  use = "pairwise.complete.obs")

# Visualize correlation matrix
corrplot(cor_matrix, method = "color",
         type = "upper",order = "original",
         addCoef.col = "black", number.cex = 0.8,
         tl.col = "black", tl.srt = 45,
         diag = FALSE)

# Calculate Statistical Significance 
cor_results <- rcorr(
  as.matrix(hydrology_numeric),
  type = "spearman")

# Correlation coefficients
round(cor_results$r, 3)

# P-values
round(cor_results$P, 4)

# Export correlation matrix
write.csv(
  cor_matrix,
  "Chaco_Correlation_Matrix.csv")

# Export p-values
write.csv(
  cor_results$P,
  "Chaco_Correlation_Pvalues.csv")
