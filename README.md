# Customer Segmentation, Retention Modeling, and a $1 Million Marketing Allocation

**Math 167R – Project 3**

**[View the complete report](https://haithamassaf.github.io/customer-segmentation-project/customer_segmentation_report.html)** (the HTML file is also in [docs/](docs/customer_segmentation_report.html) and can be downloaded and opened in any browser)

## Summary

Using the dunnhumby Complete Journey data (`completejourney` R package), I built one row per household from January 1 – September 30, 2017. A household is **retained** if it bought anything from October 1 – December 31. 2,328 households shopped in the first nine months, and 85.7% of them returned.

1. **PCA.** PC1 (35% of the variance) is overall engagement: frequency, spending, product breadth, tenure, and recency. PC2–PC5 describe what households buy (discounted grocery, fuel, store brands, fresh food, general merchandise, coupons). Five components explain 78% of the variance.
2. **K-means.** I compared k = 2 to 6 using the elbow, silhouette, cluster sizes, and stability across random starts, and chose **k = 5** as a compromise (k = 2 and k = 6 were more stable).
3. **Segments.**

   | Segment | Customers | Share of spend | Returned |
   |---|---:|---:|---:|
   | Loyal core shoppers | 814 | 68% | 99% |
   | Fuel and store-brand stock-up shoppers | 162 | 11% | 91% |
   | Steady mid-value regulars | 816 | 18% | 86% |
   | Fading general merchandise and fresh drop-ins | 222 | 2% | 64% |
   | Fading grocery-only light shoppers | 314 | 1% | 64% |

4. **Logistic regression.** A recency–frequency–monetary model has a held-out ROC-AUC of 0.819 and is well calibrated. Adding PCA scores or segments did not improve held-out performance. Using all features caused severe multicollinearity (VIF up to 342), and adding PCA scores to all features made them perfectly collinear.
5. **Budget.**

   | Segment | Allocation |
   |---|---:|
   | Loyal core shoppers | $300,000 |
   | Fuel and store-brand stock-up shoppers | $100,000 |
   | Steady mid-value regulars | $450,000 |
   | Fading general merchandise and fresh drop-ins | $100,000 |
   | Fading grocery-only light shoppers | $50,000 |
   | **Total** | **$1,000,000** |

   The mid-value regulars get the most because they have the most room to grow. The loyal core gets less than that because they return anyway. A random 10% control group in each segment measures whether the spending caused extra purchases.

## How to reproduce

1. Install R (4.6.1 was used) and Quarto (or RStudio, which includes Quarto).
2. Open R in this folder and install the exact package versions:

   ```r
   install.packages("renv")
   renv::restore()
   ```

3. Render the report. This runs every script in `R/` in order and writes the HTML to `docs/`:

   ```
   quarto render customer_segmentation_report.qmd --output-dir docs
   ```

   The scripts can also be run one at a time from this folder, in order: `source("R/01_features.R")` through `source("R/06_allocation.R")`.

The data comes from the `completejourney` package, so nothing needs to be downloaded by hand. Random seeds are fixed, so results are the same each run.

## Repository structure

| Path | Contents |
|---|---|
| [customer_segmentation_report.qmd](customer_segmentation_report.qmd) | Quarto source of the report |
| [docs/customer_segmentation_report.html](docs/customer_segmentation_report.html) | Rendered report (all figures embedded) |
| [docs/index.html](docs/index.html) | Redirect so GitHub Pages opens the report |
| [R/01_features.R](R/01_features.R) | Household features (Jan–Sep) and the `retained` outcome (Oct–Dec) |
| [R/02_pca.R](R/02_pca.R) | PCA, explained variance, loadings |
| [R/03_kmeans.R](R/03_kmeans.R) | K-means for k = 2 to 6, elbow, silhouette, stability |
| [R/04_segments.R](R/04_segments.R) | Final clusters, segment profiles, labels, actions |
| [R/05_logistic.R](R/05_logistic.R) | Train/test split, model comparison, VIF, ROC, calibration, cutoffs, performance by segment |
| [R/06_allocation.R](R/06_allocation.R) | $1,000,000 budget allocation |
| `data/` | Household-level data sets created by the scripts |
| `figures/` | Plots saved by the scripts |
| `output/` | Saved k-means fits |
| [renv.lock](renv.lock) | Exact R and package versions used |

All work is on the `main` branch.
