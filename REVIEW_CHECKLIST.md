# R Review Checklist

Before final submission, the R reviewers should check:

## Input files

- [ ] `Churn_Train.csv` or `Churn_Training.csv` is in the same folder as the script.
- [ ] `Customers_To_Predict.RData` is in the same folder as the script.
- [ ] `group_number <- "X"` has been changed to the real group number.

## Script execution

- [ ] The full script runs without errors.
- [ ] The `outputs` folder is created.
- [ ] `outputs/Group_X.RData` exists.
- [ ] `outputs/Churn_Predictions.csv` exists.
- [ ] `Churn_Prob` has 1,600 values.
- [ ] All `Churn_Prob` values are between 0 and 1.

## Model review

- [ ] `validation_model_comparison.csv` has logistic regression and CART results.
- [ ] The champion model selection makes sense based on AUC/F1/recall.
- [ ] The tree plot is readable enough for the report/slides.
- [ ] Variable importance table makes business sense.

## Report/presentation support

- [ ] EDA charts are generated.
- [ ] ROC plots are generated.
- [ ] Data-quality correction table is generated.
- [ ] Session info is saved for reproducibility.

## Final zip

- [ ] Project report PDF is included.
- [ ] R script is included.
- [ ] `Group_X.RData` prediction workspace is included.
- [ ] Narrated PowerPoint is included.
- [ ] The zip file is named `Group_X.zip`.
