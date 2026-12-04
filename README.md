# Red Wine Quality: Multivariate Analysis and Classification

An R-based statistical analysis of the UCI Red Wine Quality dataset. The project investigates how physicochemical measurements relate to sensory quality, explores latent structure, identifies data-driven groups, and evaluates a discriminant classifier.

> **Reproducibility note:** The repository previously stated that four factors explained 61% of variance and that classification accuracy was 95%. Those figures were not supported by runnable code in the repository. They are not presented as verified findings here. Run the analysis to generate fresh, reproducible results.

## Research questions

1. How are the 11 physicochemical measurements distributed and correlated?
2. Do the measurements support a lower-dimensional factor structure?
3. Can wines be grouped using their factor scores, and how distinct are those groups?
4. How well can linear discriminant analysis (LDA) classify wines into broad quality groups?

## Dataset

- **Source:** UCI Machine Learning Repository, [Wine Quality](https://archive.ics.uci.edu/dataset/186/wine+quality) (red wine file).
- **Observations:** 1,599 red wine samples.
- **Predictors:** 11 physicochemical measurements.
- **Outcome:** Sensory quality score (integer rating).
- **File:** `winequality-red.csv` (downloaded automatically by the script; not committed).

The dataset contains repeated rows. The script reports duplicate counts but does not silently remove them. This preserves the original sample and makes the data-handling decision transparent.

## Methods

### 1. Data validation and exploratory analysis
Checks expected columns, data types, missing values, duplicate rows and class distribution. Produces descriptive statistics and a predictor correlation matrix.

### 2. Exploratory factor analysis
Standardizes the 11 predictors, reports the Kaiser-Meyer-Olkin measure and Bartlett's test, and uses parallel analysis to guide factor retention. Maximum-likelihood factor analysis with varimax rotation is then fitted. Factor retention and explained variance are determined from the data at runtime, not hard-coded.

### 3. Clustering
K-means clustering is applied to standardized factor scores. Candidate solutions from 2 to 6 clusters are compared using mean silhouette width. This is an exploratory grouping exercise, not evidence that objectively distinct wine types exist.

### 4. Linear discriminant analysis
For a practical classification task, the original quality score is grouped into three ordered categories:

- **Poor:** quality score 4 or below
- **Average:** quality scores 5–6
- **Good:** quality score 7 or above

Exact duplicate rows are removed from the classification sample before splitting, preventing identical records from leaking across train and test sets; the full dataset is retained for descriptive and unsupervised analyses. A stratified 70/30 train/test split is used. LDA is evaluated on the held-out test set using a confusion matrix, per-class precision/recall/F1, overall accuracy, balanced accuracy and macro F1. A majority-class baseline is also reported.

The class boundaries are an analytical choice for this project, not official UCI categories. Because the classes are imbalanced, accuracy should never be interpreted alone.

## Repository structure

```text
.
├── R/
│   └── analysis.R
├── data/
│   └── raw/                 # downloaded locally; not committed
├── outputs/
│   ├── figures/
│   ├── tables/
│   └── session_info.txt
├── .gitignore
├── README.md
└── requirements.R
```

## How to run

1. Install R (4.2 or later recommended).
2. Open a terminal in the repository root.
3. Install the required packages:

   ```r
   source("requirements.R")
   ```

4. Run the complete analysis:

   ```bash
   Rscript R/analysis.R
   ```

The script downloads the red wine CSV from UCI on the first run and saves all generated tables and figures under `outputs/`. An internet connection is required for the initial download. You can also place the official file at `data/raw/winequality-red.csv` before running.

## Main outputs

**Tables**
- Data validation summary
- Descriptive statistics and quality distribution
- Predictor correlation matrix
- KMO and Bartlett factorability tests
- Factor loadings and variance explained
- Factor scores
- Clustering silhouette comparison and assignments
- LDA confusion matrix, class metrics and overall metrics

**Figures**
- Quality score distribution
- Predictor correlation matrix
- Parallel analysis scree plot

## Interpretation and limitations

- Factor analysis is exploratory; the selected solution depends on the data and retention criteria.
- K-means and silhouette width provide one view of cluster structure and do not establish natural or causal groups.
- The quality score is based on sensory assessment and is not a direct measure of consumer preference or commercial value.
- The three-class outcome simplifies an ordinal score and loses information.
- A single holdout split can produce variable estimates. For a final model comparison, repeated stratified cross-validation should be added and results reported with uncertainty.
- LDA assumes class-conditional multivariate normality and a common covariance matrix. Diagnostics and alternative classifiers should be considered before making deployment claims.
- This analysis is observational and does not support causal conclusions.

## Tools

R · Exploratory Data Analysis · Multivariate Statistics · Factor Analysis · K-means Clustering · Linear Discriminant Analysis · Model Evaluation

---

Created by [Hamsa Elassal](https://github.com/Hamsa-Elasaal).
