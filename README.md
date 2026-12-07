![Red Wine Quality](images/wine-banner.png)

# Red Wine Quality: Multivariate Analysis in R

Which chemical properties distinguish wine quality classes?

## The question

Which physicochemical properties separate higher-quality red wines from lower-quality ones, and do the wines fall into natural groups?

## The data

1,599 red wines from the UCI Wine Quality dataset, with 12 variables:

`fixed acidity`, `volatile acidity`, `citric acid`, `residual sugar`, `chlorides`, `free sulfur dioxide`, `total sulfur dioxide`, `density`, `pH`, `sulphates`, `alcohol`, `quality`

There are no missing values. The CSV is included in this repository as `winequality-red.csv` (semicolon-separated).

Source: Cortez, P., Cerdeira, A., Almeida, F., Matos, T. and Reis, J. (2009). *Modeling wine preferences by data mining from physicochemical properties.* UCI Machine Learning Repository, Wine Quality, DOI [10.24432/C56S3T](https://doi.org/10.24432/C56S3T). Dataset page: https://archive.ics.uci.edu/dataset/186/wine+quality. The data is published under CC BY 4.0.

## The method

1. **Preparation.** Missing-value check, per-variable outlier counts (1.5 x IQR rule), outlier capping, then multivariate outlier detection with Mahalanobis distance and the BACON algorithm, which removed 10 observations.
2. **Hypothesis testing.** Wines were split into High and Low quality groups around the mean quality score, then compared on alcohol, sulphates, volatile acidity and citric acid with a Hotelling-type T2 statistic and a chi-square p-value.
3. **Cluster analysis.** Hierarchical clustering (Ward.D2) and k-means, with an elbow plot to choose k. Three clusters were kept.
4. **Discriminant analysis.** MANOVA with Wilks' test, checks of multivariate normality and equal covariance (Box's M), a Box-Cox transformation, and flexible discriminant analysis (FDA).
5. **Factor analysis.** KMO and Bartlett's tests, a scree plot and the eigenvalues (Kaiser criterion), then principal axis factoring with varimax and oblimin rotations, comparing 2, 3 and 4 factors.

## Main finding

- High- and low-quality wines differ significantly on alcohol, sulphates, volatile acidity and citric acid: Hotelling T2 = 598.15, p < 0.001.
- k-means separates the wines into three profiles (k = 3): Balanced Body & Sugar Profile, Light & Acidic Profile, and Alcohol & Phenolic Profile.
- The scree plot and the eigenvalues put the cut at 3 to 4 factors: four components sit above the eigenvalue of 1, and the FA curve levels off after the third. A 4-factor principal axis model with oblimin/varimax rotation was kept.
- FDA was used for classification because the multivariate normality and equal-covariance assumptions did not hold.

![Scree plot](images/scree-plot.png)

## Tools used

`R`: tidyverse, psych, DescTools, GGally, corrplot, ggcorrplot, factoextra, MVN, biotools, MASS, mda, caret, wbacon, GPArotation.

## How to run / reproduce

1. Open `Wine.R` in R or RStudio. The script reads the data straight from the repository with the semicolon delimiter: `read_delim("winequality-red.csv", delim = ";")`, because the UCI file is semicolon-separated.
2. Install the packages listed under **Tools used**.
3. Run the script top to bottom: preparation, hypothesis testing, cluster analysis, discriminant analysis, factor analysis.

## Contents

- README.md: this file.
- Wine.R: the full analysis script in R.
- winequality-red.csv: the 1,599-row UCI Wine Quality dataset.
- images/wine-banner.png: the banner above.
- images/scree-plot.png: the scree plot above.
- Red-Wine-Quality-Analysis.pdf: the 66-page presentation of this analysis.

## Notes

- The dataset is public (CC BY 4.0); its source and DOI are cited above.
- No exam papers, lecture material, or third-party work are included in this repository.

---

Hamsa Hani Elassal · [github.com/Hamsa-Elasaal](https://github.com/Hamsa-Elasaal)
