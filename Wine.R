# Load required libraries----
install.packages("corrplot")
install.packages("wbacon")
install.packages("kableExtra")
library(tidyverse)  
library(psych)       
library(DescTools)   
library(ggplot2)     
library(GGally)
library(corrplot)
library(vcd)
library(robustbase)
library(wbacon)
library(readr)
library(reshape2)
library(dplyr)
library(caret)
library(ggcorrplot)
library(factoextra)
library(MVN)
library(biotools)
library(dplyr)
library(caret)
library(mda)
library(MASS)
library(GPArotation)
library(knitr)
library(kableExtra)

#read data----

df <- read_delim("winequality-red.csv", delim = ";")
df
str(df)
# Dimensions of the dataset
dim(df)

#Summary of all variables
summary(df)

#Data Preparation-----
#Start to work with Numerical Varicables
num_df <- df[, sapply(df, is.numeric)]

#ckeck missing
colSums(is.na(df))
#there is no missing

#Check Outliers
num_vars <- names(num_df)

df_long <- melt(df,
                measure.vars = num_vars,
                variable.name = "Variable",
                value.name = "Value")

ggplot(df_long, aes(x = Value)) +
  geom_boxplot(fill = "skyblue", color = "black") +
  facet_wrap(~ Variable, scales = "free", ncol = 3) +
  theme_minimal() +
  labs(title = "Horizontal Boxplots for Numerical Variables",
       x = "Values",
       y = "") +
  theme(
    strip.text = element_text(size = 11, face = "bold"),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

count_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_value <- Q3 - Q1
  sum(x < (Q1 - 1.5 * IQR_value) | x > (Q3 + 1.5 * IQR_value), na.rm = TRUE)
}

outlier_summary <- sapply(num_df, count_outliers)

total_rows <- nrow(df)

outlier_table <- data.frame(
  Variable = names(outlier_summary),
  Number_of_Outliers = as.numeric(outlier_summary),
  Total_Observations = total_rows,
  Percentage = round((as.numeric(outlier_summary) / total_rows) * 100, 2)
) %>% arrange(desc(Number_of_Outliers))

print(outlier_table)


#Deal with oultiers by CAPPING
cap_outliers <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_value <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_value
  upper <- Q3 + 1.5 * IQR_value
  x <- ifelse(x < lower, lower, x)
  x <- ifelse(x > upper, upper, x)
  return(x)
}

num_df <- num_df %>% mutate(across(everything(), cap_outliers))

outliers_summary <- num_df %>% 
  summarise(across(everything(), count_outliers)) %>% 
  pivot_longer(everything(), names_to = "Variable", values_to = "Number_of_Outliers") %>%
  arrange(desc(Number_of_Outliers))

outliers_summary

#Summary of all Numerical variables
summary(num_df)


#Data Descriptives----
mean<- colMeans(num_df)
mean

Var<- var(num_df)
Var

cor <- cor(num_df)
cor


ggcorrplot(cor)

#chack MV outlier BY mahalanobis
md <-mahalanobis(num_df,mean,Var)

cutoff <- qchisq(0.95, df = ncol(num_df))
cutoff

# Index of outliers
outliers <- which(md > cutoff)

# Number of outliers
length(outliers)

plot(md,
     type = "h",
     main = "Mahalanobis Distance",
     ylab = "Distance",
     xlab = "Observation Index")
abline(h = cutoff, col = "red", lwd = 2)

#check MV outlier BY BACON---
w<-wBACON(num_df)
summary(w)
plot(w)
which(is_outlier(w))
df_clean <- df[-which(is_outlier(w)), ]
dim(df)
dim(df_clean)

ggpairs(df_clean)
#___________________________________________________________##
#Hypothesis Testing----
# Calculate average quality
mean_quality <- mean(df_clean$quality)

# Create quality groups based on the average
df_clean$quality_group <- ifelse(df_clean$quality > mean_quality,
                                 "High Quality",
                                 "Low Quality")

table(df_clean$quality_group)


#groups of variables selected
vars_test <- df_clean %>%
  dplyr::select(
    alcohol,
    sulphates,
    `volatile acidity`,
    `citric acid`
  )

# 1.s the data (High vs Low)
high_group <- vars_test[df_clean$quality_group == "High Quality", ]
low_group  <- vars_test[df_clean$quality_group == "Low Quality", ]
high_group
# 2. making variables of the means
x_bar_h <- colMeans(high_group)
x_bar_l <- colMeans(low_group)

# 3.calculating covariancies & making a variable for the sample sizes
S_h <- cov(high_group)
S_l <- cov(low_group)
n_h <- nrow(high_group)
n_l <- nrow(low_group)

# 4.calculating chi-square
diff_mean <- x_bar_h - x_bar_l
V_inv <- solve((S_h / n_h) + (S_l / n_l))
T2_stat <- t(diff_mean) %*% V_inv %*% diff_mean

# 5. calculating p value of Chi-square distribution
p_val <- 1 - pchisq(as.numeric(T2_stat), df = ncol(vars_test))

# عresult
cat("Chi-square Statistic (T2):", T2_stat, "\n")
cat("P-value:", p_val, "\n")

#___________________________________________________________#
#cluster analysis ----
df_scaled <- scale(df_clean)

fviz_nbclust(df_scaled, kmeans, method = "wss")
d <- dist(df_scaled, method = "euclidean")
hc <- hclust(d, method = "ward.D2")
plot(hc)
rect.hclust(hc, k = 3, border="red")
plot(hc)
rect.hclust(hc, k = 5)
result.kmeans = kmeans(df_scaled, centers = 3, nstart = 25)
result.kmeans
result.kmeans1 = kmeans(df_scaled, centers = 5, nstart = 25)
result.kmeans1

#___________________________________________________________#
#___________________________________________________________#
#Discriminant analysis-----
cluster_counts <- table(result.kmeans$cluster)
cluster_map <- c("Alcohol & Phenolic Profile", "Light & Acidic Profile Wines", "Balanced Body & Sugar Profile Wines")[
  match(cluster_counts, c(504, 388, 697))
]
table(result.kmeans$cluster)
cluster_map


df_clean$wine_quality_cluster <- factor(
  cluster_map[result.kmeans$cluster],
  levels = c("Balanced Body & Sugar Profile Wines", "Light & Acidic Profile Wines", "Alcohol & Phenolic Profile")
)
table(df_clean$wine_quality_cluster)

Alcohol_and_Phenolic_Profile_data <- subset(df_clean, wine_quality_cluster == "Alcohol & Phenolic Profile")
Light_and_Acidic_Profile_data<- subset(df_clean, wine_quality_cluster == "Light & Acidic Profile Wines")
Balanced_Body_and_Sugar_Profile_data <- subset(df_clean, wine_quality_cluster == "Balanced Body & Sugar Profile Wines")

#test means
vars <- c("chlorides", "residual sugar", "citric acid", "fixed acidity",
          "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
          "density", "pH", "sulphates", "alcohol", "quality")
str(df_clean$wine_quality_cluster)

manova_fit <- manova(
  as.matrix(df_clean[, vars]) ~ wine_quality_cluster,
  data = df_clean
)

wilks_result <- summary(manova_fit, test = "Wilks")
wilks_result

#test mvn
mvn(df_clean[df_clean$wine_quality_cluster == "Balanced Body & Sugar Profile Wines",
             c("chlorides", "residual sugar", "citric acid", "fixed acidity",
               "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
               "density", "pH", "sulphates", "alcohol", "quality")],mvn_test = "royston")



mvn(df_clean[df_clean$wine_quality_cluster == "Light & Acidic Profile Wines",
             c("chlorides", "residual sugar", "citric acid", "fixed acidity",
               "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
               "density", "pH", "sulphates", "alcohol", "quality")],mvn_test = "mardia")



mvn(df_clean[df_clean$wine_quality_cluster == "Alcohol & Phenolic Profile",
             c("chlorides", "residual sugar", "citric acid", "fixed acidity",
               "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
               "density", "pH", "sulphates", "alcohol", "quality")],mvn_test = "royston")


##box cox

nums <- names(df_clean)[sapply(df_clean, is.numeric)]

lambda_table <- sapply(split(df_clean, df_clean$wine_quality_cluster), function(group_df) {
  sapply(group_df[nums], function(x) {
    x <- as.numeric(x)
    if(min(x) <= 0) x <- x + abs(min(x)) + 1
    BoxCoxTrans(x)$lambda
  })
})

print(as.data.frame(lambda_table))


### transformation

nums <- names(df_clean)[sapply(df_clean, is.numeric)]
df_transformed <- df_clean

for (cluster_name in c("Balanced Body & Sugar Profile Wines", "Light & Acidic Profile Wines", "Alcohol & Phenolic Profile")) {
  idx <- df_clean$wine_quality_cluster == cluster_name
  
  for (v in nums) {
    x <- as.numeric(df_clean[[v]][idx])
    if(min(x) <= 0) x <- x + abs(min(x)) + 1
    
    lambda <- BoxCoxTrans(x)$lambda
    
    if(abs(lambda - 1) > 0.02) {
      df_transformed[[v]][idx] <- if(abs(lambda) < 1e-6) {
        log(x)
      } else {
        (x^lambda - 1) / lambda
      }
    }
  }
}




## mvn test after transformation

mvn(df_transformed[df_transformed$wine_quality_cluster == "Alcohol & Phenolic Profile",
                   c("chlorides", "residual sugar", "citric acid", "fixed acidity",
                     "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
                     "density", "pH", "sulphates", "alcohol", "quality")],mvn_test = "mardia")



mvn(df_transformed[df_transformed$wine_quality_cluster == "Light & Acidic Profile Wines",
                   c("chlorides", "residual sugar", "citric acid", "fixed acidity",
                     "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
                     "density", "pH", "sulphates", "alcohol", "quality")],mvn_test = "mardia")



mvn(df_transformed[df_transformed$wine_quality_cluster == "Balanced Body & Sugar Profile Wines",
                   c("chlorides", "residual sugar", "citric acid", "fixed acidity",
                     "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
                     "density", "pH", "sulphates", "alcohol", "quality")],mvn_test = "mardia")




#boxM

vars <- c("chlorides", "residual sugar", "citric acid", "fixed acidity",
          "volatile acidity", "free sulfur dioxide", "total sulfur dioxide",
          "density", "pH", "sulphates", "alcohol", "quality")

boxM(df_clean[, vars], df_clean$wine_quality_cluster)



#FDA 


fda_model <- fda(
  wine_quality_cluster ~ chlorides + `residual sugar` + `citric acid` +
    quality + `fixed acidity` + `volatile acidity` +
    `free sulfur dioxide` + `total sulfur dioxide` +
    density + pH + sulphates + alcohol,
  data = df_clean,
  cv = TRUE
)
fda_model$confusion
fda_model$prior
fda_model$means


scores <- predict(fda_model, type = "variates")
ldahist(data = scores[,1], g = df_clean$wine_quality_cluster)

#___________________________________________________________#
#___________________________________________________________#
#####Factor analysis----
#___________________________________________________________#
# STEP 1: ASSESS FACTORABILITY
#___________________________________________________________#
# 1.1 Correlation Matrix
cat("\n--- Correlation Matrix ---\n")
cor_matrix <- cor(df_clean)
print(round(cor_matrix, 2))

# Visualize correlation matrix
corrplot(cor_matrix, method = "color", type = "upper", 
         tl.col = "black", tl.srt = 45,
         title = "Correlation Matrix", mar = c(0,0,1,0))

# 1.2 KMO (Kaiser-Meyer-Olkin) Test
cat("\n--- KMO Measure of Sampling Adequacy ---\n")
kmo_result <- KMO(df_clean)
print(kmo_result)
# Check which variable has MSA < 0.5
kmo_result <- KMO(df_clean)
print(kmo_result$MSAi)
# Analysis 1: With all variables
fa_full <- fa(df_clean, nfactors = 2, rotate = "oblimin", fm = "pa")
kmo_full <- KMO(df_clean)

# Analysis 2: Without low MSA variable
num_df_reduced <- df_clean[, -which.min(kmo_full$MSAi)]
dim(num_df_reduced)

fa_reduced <- fa(num_df_reduced, nfactors = 2, rotate = "oblimin", fm = "pa")
kmo_reduced <- KMO(num_df_reduced)
# 1.3 Bartlett's Test of Sphericity
cat("\n--- Bartlett's Test of Sphericity ---\n")
bartlett_result <- cortest.bartlett(num_df_reduced, n = nrow(num_df_reduced))
print(bartlett_result)

if(bartlett_result$p.value < 0.05) {
  cat("\nBartlett's test is significant (p < 0.05)")
  cat("\n✓ Correlations are sufficient for factor analysis\n")
} else {
  cat("\n✗ Warning: Bartlett's test is not significant\n")
}


#___________________________________________________________#
# STEP 2: DETERMINE NUMBER OF FACTORS
#___________________________________________________________#

cat("\n\n========== DETERMINING NUMBER OF FACTORS ==========\n")

# 2.1 Scree Plot and Parallel Analysis
cat("\n---  Scree Plot ---\n")
# Compute correlation matrix
cor_matrix_for_reduced <- cor(num_df_reduced)
par(col = "red", col.main = "darkred", col.lab = "darkred")
scree(num_df_reduced, main = "Scree Plot")
# 2 and 3 Eigenvalues
# Compute correlation matrix
cor_matrix_for_reduced <- cor(num_df_reduced)
cat("\n--- Eigenvalues (Kaiser Criterion: > 1) ---\n")
# Extract eigenvalues 
eigen_results <- eigen(cor_matrix_for_reduced)
eigenvalues <- eigen_results$values
eigenvalues

eigen_df <- data.frame(
  Factor = 1:length(eigenvalues),
  Eigenvalue = eigenvalues,
  Proportion = round(eigenvalues / sum(eigenvalues), 4),
  Cumulative = round(cumsum(eigenvalues / sum(eigenvalues)), 4),
  Variance_Explained = (eigenvalues / sum(eigenvalues)) * 100,
  Cumulative_Variance = cumsum((eigenvalues / sum(eigenvalues)) * 100)
)

print(round(eigen_df, 2), row.names = FALSE)

#___________________________________________________________#
# STEP 3: FACTOR EXTRACTION - COMPARE METHODS
#___________________________________________________________#
# 4.1 Principal Axis Factoring (PAF) - No Rotation
#fa model for 2 factors
fa_unrotated1 <- fa(num_df_reduced, nfactors = 2, rotate = "none", fm = "pa")
summary(fa_unrotated1)
print(fa_unrotated1$loadings, cutoff = 0.3)
print(fa_unrotated1$values)
print(fa_unrotated1$e.values)
print(fa_unrotated1$communality)
print(fa_unrotated1$communalities)
print(fa_unrotated1$Vaccounted)
print(round(eigenvalues / fa_unrotated1$communalities, 4))

#fa model for 3 factors
fa_unrotated2 <- fa(num_df_reduced, nfactors = 3, rotate = "none", fm = "pa")
summary(fa_unrotated2)
print(fa_unrotated2$loadings, cutoff = 0.3)
print(fa_unrotated2$values)
print(fa_unrotated2$e.values)
print(fa_unrotated2$communality)
print(fa_unrotated2$communalities)
print(fa_unrotated2$Vaccounted)
print(round(eigenvalues / fa_unrotated2$communalities, 4))

#fa model for 4 factors
fa_unrotated3 <- fa(num_df_reduced, nfactors = 4, rotate = "none", fm = "pa")
summary(fa_unrotated3)
print(fa_unrotated3$loadings, cutoff = 0.3)
print(fa_unrotated3$values)
print(fa_unrotated3$e.values)
print(fa_unrotated3$communality)
print(fa_unrotated3$communalities)
print(fa_unrotated3$Vaccounted)
print(round(eigenvalues / fa_unrotated3$communalities, 4))


# 4.2 Varimax Rotation (Orthogonal)
cat("\n--- Varimax Rotation (Orthogonal) ---\n")
fa_varimax <- fa(num_df_reduced, nfactors = 4, rotate = "varimax", fm = "pa")
summary(fa_varimax)
print(fa_varimax$loadings, cutoff = 0.3)
print(fa_varimax$values)
print(fa_varimax$e.values)
print(fa_varimax$communality)
print(fa_varimax$communalities)
print(fa_varimax$Vaccounted)
print(round(eigenvalues / fa_varimax$communalities, 4))
# 4.3 Oblimin Rotation (Oblique)
cat("\n--- Oblimin Rotation (Oblique) ---\n")
fa_oblimin <- fa(num_df_reduced, nfactors = 4, rotate = "oblimin", fm = "pa")
summary(fa_oblimin)
print(fa_oblimin$loadings, cutoff = 0.3)
print(fa_oblimin$values)
print(fa_oblimin$e.values)
print(fa_oblimin$communality)
print(fa_oblimin$communalities)
print(fa_oblimin$Vaccounted)
print(round(fa_oblimin$Phi, 3))
print(round(eigenvalues / fa_oblimin$communalities, 4))

cat("\n--- Varimax Rotation (Orthogonal) ---\n")
fa_varimax <- fa(num_df_reduced, nfactors = 3, rotate = "varimax", fm = "pa")
summary(fa_varimax)
print(fa_varimax$loadings, cutoff = 0.3)
print(fa_varimax$values)
print(fa_varimax$e.values)
print(fa_varimax$communality)
print(fa_varimax$communalities)
print(fa_varimax$Vaccounted)
print(round(eigenvalues / fa_varimax$communalities, 4))
####STILL MODEL WITH 4 FACTORS IS BETTER
#___________________________________________________________#
# STEP 4: VISUALIZATIONS
#___________________________________________________________#

cat("\n\n========== CREATING VISUALIZATIONS ==========\n")

# Factor Loading Plot
fa.diagram(fa_varimax, main = "Factor Analysis Diagram")

