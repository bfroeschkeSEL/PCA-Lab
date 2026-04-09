############################################################
# PCA LAB: DIET OVERLAP BETWEEN MALE AND FEMALE FISH
# Instructor: Bridgette Froeschke, Ph.D.
# PURPOSE:
# This lab teaches students how to:
# 1. Perform a Principal Component Analysis (PCA)
# 2. Interpret PCA loadings to determine which variables are similar
# 3. Visualize overlap in diet space between male and female fish
# 4. Understand how PCA can reduce correlated predictors for later use in regression
############################################################

##LOAD REQUIRED PACKAGES
#==========================================================
# tidyverse = data wrangling + ggplot2
# ggrepel = better text labels for arrows
library(tidyverse)
library(ggrepel)


#==========================================================
# STEP 1: SELECT NUMERIC VARIABLES FOR PCA
#==========================================================
diet_data <- stomachcontent %>%
  select(Shrimp:Insects)

#==========================================================
# STEP 2: STANDARDIZE VARIABLES
#==========================================================
diet_scaled <- scale(diet_data)

#==========================================================
# STEP 3: RUN PCA
#==========================================================
pca_result <- prcomp(diet_scaled, center = TRUE, scale. = TRUE)

summary(pca_result)
pca_result$rotation

#==========================================================
# STEP 4: EXTRACT PCA SCORES FOR INDIVIDUALS
#==========================================================
scores <- as.data.frame(pca_result$x)
scores$Sex <- data$Sex

#==========================================================
# STEP 5: EXTRACT LOADINGS FOR PCA ARROWS
#==========================================================
# Loadings tell us direction/strength of each variable on PC axes
loadings <- as.data.frame(pca_result$rotation)
loadings$Variable <- rownames(loadings)

# Multiply loadings for visualization scaling
loadings$PC1 <- loadings$PC1 * 4
loadings$PC2 <- loadings$PC2 * 4

#==========================================================
# STEP 6: CREATE CONVEX HULL POLYGONS
#==========================================================
hulls <- scores %>%
  group_by(Sex) %>%
  slice(chull(PC1, PC2))

#==========================================================
# STEP 7: CREATE PCA BIPLOT MANUALLY WITH GGPLOT
#==========================================================
# This plot includes:
# - Fish observations as points
# - Polygons showing male/female overlap
# - Loading arrows showing variable contributions
# - Labels for each prey type

ggplot() +
  geom_polygon(data = hulls,
               aes(x = PC1, y = PC2, fill = Sex, group = Sex),
               alpha = 0.2) +
  geom_point(data = scores,
             aes(x = PC1, y = PC2, color = Sex),
             size = 3) +
  geom_segment(data = loadings,
               aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.2, "cm")),
               color = "black") +
  geom_text_repel(data = loadings,
                  aes(x = PC1, y = PC2, label = Variable),
                  size = 4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray") +
  theme_minimal() +
  labs(title = "PCA Biplot of Fish Diet: Male vs Female Overlap",
       x = "Principal Component 1",
       y = "Principal Component 2") +
  theme(plot.title = element_text(hjust = 0.5))

#==========================================================
# STEP 8: INTERPRETATION QUESTIONS
#==========================================================
# 1. How much variance is explained by PC1 and PC2?
# 2. Which prey types are most strongly associated with PC1?
# 3. Which prey types are most strongly associated with PC2?
# 4. Which prey items appear most similar based on arrow direction?
# 5. Do male and female diets overlap completely or show separation?
# 6. What does overlap/non-overlap suggest biologically?
# 7. How could PC1 and PC2 be used in place of the original diet variables in regression?

############################################################
# END OF LAB
############################################################
