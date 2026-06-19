# Report and Slide Guide

## Report required sections

The project instructions require these sections in the report:

1. Project Goal
2. Overview of data, including data exploration analysis
3. Details of modeling strategy
4. Estimation of model performance
5. Insights and conclusions

## Suggested report language

### 1. Project Goal
ABC Wireless wants to reduce voluntary customer churn by identifying customers who are most likely to leave. Since acquisition is generally more expensive than retention, the business goal is to prioritize targeted retention actions toward customers with the highest predicted churn probability.

### 2. Data Overview and EDA
Use these outputs from the script:

- `outputs/tables/overall_churn_summary.csv`
- `outputs/tables/raw_missing_percent_by_variable.csv`
- `outputs/tables/data_quality_corrections.csv`
- `outputs/tables/churn_rate_by_international_plan.csv`
- `outputs/tables/churn_rate_by_number_customer_service_calls.csv`
- `outputs/plots/churn_rate_by_international_plan.png`
- `outputs/plots/churn_rate_by_customer_service_calls.png`

Talking points:

- The dataset contains customer account, plan, usage, charge, call, and service-contact variables.
- The target variable is `churn`, with levels `yes` and `no`.
- Some variables had missing values, so the model pipeline used median imputation for numeric variables.
- The script checks consistency between minutes and charges and corrects minutes when the implied charge/minute relationship is clearly broken.
- Early EDA should focus on international plan, voice mail plan, customer service calls, and usage/charge behavior.

### 3. Modeling Strategy
Use these talking points:

- Logistic regression was used as a baseline because it is interpretable and produces probabilities.
- CART decision tree was used because churn behavior often involves threshold effects and interactions, such as high service calls combined with high usage or plan type.
- The model was evaluated using a stratified train/validation split.
- The champion model was selected based on validation AUC, with accuracy, sensitivity/recall, specificity, precision, and F1 score also reviewed.

### 4. Model Performance
Use:

- `outputs/tables/validation_model_comparison.csv`
- `outputs/plots/roc_logistic_validation.png`
- `outputs/plots/roc_cart_validation.png`

Explain:

- AUC measures how well the model ranks churners above non-churners across probability thresholds.
- Sensitivity/recall is important because missing likely churners means missed retention opportunities.
- Precision is also important because offering incentives to customers who would stay anyway wastes money.

### 5. Insights and Conclusions
Use:

- `outputs/tables/cart_variable_importance.csv`
- `outputs/plots/cart_tree_plot.png`

Possible conclusion:

The model supports a targeted retention strategy. Rather than offering incentives broadly, ABC Wireless should rank customers by predicted churn probability and focus outreach on the highest-risk customers. The model should be monitored over time because churn behavior and customer patterns may change.

## Suggested slide deck structure

1. Title / team / project goal
2. Why churn matters financially
3. Dataset overview
4. Key EDA insights
5. Modeling approach: logistic regression baseline + CART champion/challenger
6. Model performance summary
7. Most important churn drivers
8. How ABC Wireless should use the predictions
9. Risks, limitations, and next steps

## Board-level message

Do not bury the board in code. The main message is:

> We built a predictive model that scores customers by churn risk so ABC Wireless can focus retention dollars on the customers most likely to leave.
