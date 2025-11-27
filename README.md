# Biomedical Text Classification Framework

**peptideAssessment** is an R package designed for the automated classification of biomedical literature, specifically focusing on peptide and amyloid research. It provides an end-to-end pipeline for Natural Language Processing (NLP), feature engineering, and machine learning model training.

The tool helps researchers filter thousands of PubMed abstracts to identify "Useful" papers or specific bioinformatics tools, significantly reducing manual curation time.

## Key Features

* **Specialized NLP Preprocessing:**
    * Converts raw text to **Document-Term Matrices (DTM)** or **TF-IDF**.
    * **`degreekize()`**: A custom function to handle Greek letters common in biochemistry (e.g., converts $\alpha$-helix to "Alpha-helix").
    * HTML tag removal and custom stop-word filtering.
* **Machine Learning Wrappers:**
    * Unified `fit()` interface for **Random Forest** and **XGBoost**.
    * Handling of imbalanced datasets via class weighting and oversampling (`calculate_weights`).
* **Robust Evaluation:**
    * Custom implementation of **Cross-Validation** strategies: K-Fold, Stratified K-Fold, and Shuffle Split.
    * Metrics suite: Accuracy, Precision, Recall, F1-Score, and Confusion Matrix.
    * Grid Search capabilities for hyperparameter optimization.
* **Visualization:**
    * Comparative Word Clouds to analyze term frequency differences between classes.

## Directory Details

* `R/`: Contains the "brain" of the package. All reusable functions for data splitting, text preprocessing, and model training are defined here.

* `inst/`: This directory houses the practical application of the package.
    * `amyloid/` & `peptide/`: Contain specific RMarkdown reports and scripts used for the research case studies.

    * `examples/`: Serving as a manual, this folder contains step-by-step guides on how to use the package functions.

* `tests/`: Contains automated tests to verify that functions like compute_f1_score or create_corpus return correct results.


## 📦 Installation

Since this is a custom research package, you can install it locally:

```r
# Install devtools if not already installed
install.packages("devtools")

# Install from local source
devtools::install_local("path/to/library")

# Load the library
library(peptideAssessment)
```
