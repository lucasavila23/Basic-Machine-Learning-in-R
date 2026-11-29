# Report notes: decisions to explain

Running list of what we decided and why, to use when writing the report.

## Data cleaning (02_Data_cleaning.R)

| Step | Decision | Why |
|---|---|---|
| Row index column | Dropped | A 0..946 counter with no information |
| Column names | `credit_ammount` → `credit_amount`, `credit_drations` → `credit_duration` | Typos |
| "NA" text in saving_accounts (171) and current_account (372) | Kept as its own category, "none" | 39% of current accounts; it means "no account", and it has its own bad rate (12% for current account), so dropping or imputing would lose real information |
| Duplicates | None found | |
| Outliers | Kept | Large amounts and durations are real loans; scaling is done inside caret for kNN, SVM and the neural network |
| Zero variance (`nearZeroVar`) | No variable flagged | Checklist from the Session 3–5 slides (slide 37) |
| Rare purpose categories (12, 12, 20 applicants) | Kept | The variable still varies; merging would hide information |
| **Correlation: credit_amount vs credit_duration (0.63)** | **Considered, NOT removed** | Slide 31 scale: 0.50–0.69 is "moderate". The slides only drop one of a pair when the correlation is "very high" (0.90–1.00, e.g. age in years vs months). Each variable still carries its own information, and both are higher for bad applicants |
| job_status | Converted from 0–3 to a labelled factor | It is a code, not a quantity |
| Target | `bad` set as the reference/positive class | It is the class we want to detect |

Result: no predictor removed; all 9 go into the models.

Problem found while modelling: category names with spaces or "/" ("very high", "radio/TV") broke the `ada` model, so they were renamed with "_" in the cleaning step.

## Modelling (models/ folder, one file per model)

- 70/30 split with `createDataPartition` (keeps the 31% bad share), `set.seed(123)`
- 10-fold cross-validation, tuned on AUC (`metric = "ROC"`): accuracy is misleading at 69% good
- Same seed before every model, so all models use the same folds
- Test metrics: Accuracy, Sensitivity (bad caught), Specificity, Precision, F1, AUC; positive class = bad
- One threshold (0.5 on P(bad)) for every model. `predict()` gives no class for LogitBoost when its vote is tied at 0.5 (97 of 284 test applicants), and `confusionMatrix` silently drops those rows; classifying from the probability fixes it. Caret's own CV sensitivity/specificity for LogitBoost still skip the tied cases (its CV AUC is unaffected).
- Times recorded: training (10-fold CV over the grid + final fit) and testing (predicting 284 applicants); see `results/run_times.csv` and `graphs/Modeling/10_compare_time.png`
- Final model: highest test AUC, checking sensitivity

| # | Model | caret method | Tuned | Scaled |
|---|---|---|---|---|
| 01 | Decision tree | rpart | cp 0–0.05 | no |
| 02 | Random forest | rf | mtry 2–8 | no |
| 03 | AdaBoost | ada | maxdepth 1–4, iter 50/75/100, nu = 0.1 | no |
| 04 | kNN | knn | k 3–31 (odd) | yes |
| 05 | Logistic regression | glmnet | alpha 0–1, lambda = 0.02 | no |
| 06 | Boosted logistic | LogitBoost | nIter 10–100 | no |
| 07 | Linear SVM | svmLinear | C 0.01–1 | yes |
| 07b | Radial SVM | svmRadial | C 0.25–4, sigma 0.01/0.05/0.1 | yes |
| 07c | Polynomial SVM | svmPoly | degree 2/3, scale 0.01/0.1, C 0.1/0.5/1 | yes |
| 08 | Neural network | mlpML | layer1 1/3/5/7 | yes |

Session 9 only covers the linear SVM; radial and polynomial kernels were added to test non-linear boundaries.

## Assumptions (models/05b_logistic_assumptions.R)

Only logistic regression has assumptions about the data. The other models do not; kNN, SVM and the neural network only need the data standardized.

| Assumption | Result |
|---|---|
| Target with two classes | OK |
| Each row is a different applicant | OK (no duplicates) |
| Predictors not too correlated | OK: highest is amount vs duration, 0.63 (moderate), which is why we **kept both** |
| The S-curve fits each numeric variable | Age OK (p = 0.40); **credit_amount (p = 0.007) and credit_duration (p = 0.012) do not fit well** |

So logistic regression can miss part of the effect of amount and duration, and the tree models do not have this problem. We keep it because it is easy to interpret, and we judge it on the test set like the others.

## All evaluations (models/11_all_evaluations.R, results/all_evaluations.csv)

- No model's accuracy is significantly above the no information rate (0.687), so accuracy is not used to choose
- At the 0.5 threshold most models miss >60% of the bad applicants (McNemar p < 0.05 for 9 of 10)
- AdaBoost: best AUC (0.747). Random forest: best lift (checks 52% of applicants to find 80% of bad). Neural network: best kappa, balanced accuracy, F1 and sensitivity
- Idea for the discussion: a lower threshold would catch more bad applicants

## Wider tuning (second round: 03b, 05c, 07d, 07e, compared in 12_wider_tuning.R)

4 models had their best value at the edge of the range (or lambda never tuned), so we tested wider ranges.
- Logistic regression, radial SVM, polynomial SVM: same best values as before, same AUC
- AdaBoost: new best (iter 200, maxdepth 2, nu 0.2) but same test AUC 0.747; sensitivity 0.39 -> 0.44; 4x training time (184 s vs 42 s)
- Conclusion: we keep the first round; the limit is the data, not the parameters

## Going all out (models/13_max_auc.R, results/max_auc_results.csv)

19 models (adds gbm, ranger, C5.0, PLS, naive Bayes, LDA, stepwise glm), ~2,300 combinations, ensemble of the top 3; chosen by CV AUC, test only to report. ~40 min on 7 cores.
- Best CV AUC: gbm 0.764 (lab best was 0.751); but test AUC 0.742. Ensemble test 0.747 = same as the lab AdaBoost
- Plain glm with no tuning: test 0.739. Everything between 0.70 and 0.75 -> the limit is the data
- XGBoost dropped: CRAN version 3.x does not work with caret
