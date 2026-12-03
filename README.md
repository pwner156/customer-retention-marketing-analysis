# Customer Retention and Marketing Investment

**Kelvin Huynh · MATH 167R · Project 3**

This project uses household purchase history to recommend how a retailer should allocate a $1 million marketing budget. I used PCA and k-means to identify customer segments, compared two logistic models for predicting return, and proposed a campaign for each segment.

## Data and results

The analysis uses the dunnhumby Complete Journey data through the `completejourney` R package. It includes 2,446 households that purchased from January through September 2017. I used those purchases to construct the features and October through December purchases to measure return. Overall, 2,304 households returned (94.2%).

The first three principal components explained 90.4% of the variation in the six purchase features. A three-cluster solution had the highest average silhouette score among the solutions tested (0.418). On 612 test households, the PCA logistic model had an ROC-AUC of 0.906 versus 0.902 for the baseline. At the 0.50 cutoff, the PCA model identified 3 of 36 non-returners.

| Segment | Households | Proposed campaign | Allocation |
|---|---:|---|---:|
| Active mid-spend shoppers | 1,608 | Personalized product recommendations | $700,000 |
| Frequent high spenders | 643 | Early access and loyalty perks | $250,000 |
| Inactive light shoppers | 195 | Low-cost win-back messages | $50,000 |
| **Total** | **2,446** | | **$1,000,000** |

I would test each campaign against usual marketing within its segment and expand spending based on incremental profit after campaign costs.

## Git repository structure

The project uses a flat file layout. Keep the README, R script, and Quarto source together at the repository root so the report can find the script by its relative path.

| File | Purpose |
|---|---|
| `README.md` | Project summary, file layout, and reproduction instructions |
| `customer_retention_analysis.R` | Data download, feature construction, PCA, clustering, regression, and evaluation |
| `customer_retention_report.qmd` | Report source that runs the analysis script and builds the tables and figures |
| `customer_retention_report.html` | Rendered report for viewing in a browser |

## Reproduce the analysis

1. Open the project folder in RStudio with R and Quarto available.
2. Install the R packages once. Use dplyr 1.1.1 or later for the join checks in the script.

   ```r
   install.packages(c("completejourney", "tidyverse", "cluster", "knitr", "scales"))
   ```

3. Open `customer_retention_report.qmd` and click **Render**. Internet access is required because the R script downloads the full transaction data with `get_transactions()`.
4. Open `customer_retention_report.html` in a browser. To inspect the analysis separately, open `customer_retention_analysis.R` and click **Source**.

You can also render from a terminal opened in the project folder.

```sh
quarto render customer_retention_report.qmd --to html
```
