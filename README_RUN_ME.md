# ABC Wireless Churn Project - Steve First Pass

This folder contains an R-first modeling package for the group project. The assignment asks for a project report, commented R script, prediction file with `Churn_Prob`, and narrated PowerPoint slides, all submitted as one zipped group file.

## Files included

| File | Purpose |
|---|---|
| `ABC_Wireless_Churn_Full_Script.R` | Main end-to-end R script. Loads data, cleans it, explores it, trains models, scores `Customers_To_Predict.RData`, and creates output files. |
| `Group_Project_Churn_Notebook.Rmd` | Optional notebook wrapper/report-friendly artifact. Run the script first, then knit this for a compact technical appendix. |
| `REPORT_AND_SLIDE_GUIDE.md` | Notes for whoever owns the report and slide deck. |
| `REVIEW_CHECKLIST.md` | Checklist for R reviewers before final submission. |

## How to run

1. Create a folder for the project.
2. Put these files in that folder.
3. Put the two course data files in the same folder:
   - `Churn_Train.csv` or `Churn_Training.csv`
   - `Customers_To_Predict.RData`
4. Open `ABC_Wireless_Churn_Full_Script.R` in RStudio.
5. Change this line near the top:

```r
group_number <- "X"
```

Use your actual group number, for example:

```r
group_number <- "7"
```

6. Run the full script.
7. Check the generated `outputs` folder.

## Key outputs

| Output | What it is |
|---|---|
| `outputs/Group_X.RData` | Required prediction workspace containing `Churn_Prob`. Submit this with the final zip. |
| `outputs/Churn_Predictions.csv` | Human-readable copy of customer row and predicted churn probability. |
| `outputs/tables/validation_model_comparison.csv` | Model performance comparison for logistic regression vs. CART. |
| `outputs/tables/cart_variable_importance.csv` | Report-ready variable importance table. |
| `outputs/plots/cart_tree_plot.png` | Decision tree visual for report/slides. |
| `outputs/plots/roc_cart_validation.png` | CART validation ROC curve. |
| `outputs/plots/churn_rate_by_international_plan.png` | EDA plot. |
| `outputs/plots/churn_rate_by_customer_service_calls.png` | EDA plot. |

## Modeling strategy

The script compares two course-aligned models:

1. Logistic regression, because it is interpretable and produces churn probabilities.
2. CART decision tree, because it handles nonlinear thresholds and interactions well and remains explainable for business users.

The script selects the champion model based primarily on validation AUC, then refits the final model on the full training dataset before scoring the 1,600 customers in `Customers_To_Predict.RData`.

## Important note

The script is intentionally commented and uses readable object names so the group can review it quickly. The final prediction file is created only after running the script in RStudio because the provided `.RData` file must be loaded by R.
