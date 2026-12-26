# Digital collection spending in U.S. public libraries

**ALY6610 · Yifei Huang and Rurui Tian**  
I led the analysis of 3,356 libraries, using five-fold cross-validation on 2,684 development records and reserving 672 records for testing.

**Which libraries should get a closer look if reviewers can examine only 67 contracts?** I compared six spending estimates in R, then tested how the selection rule affected which libraries made the list.

## Model comparison

On the test set, the tuned forest reduced mean absolute error by 12.7% relative to the income rule. Expanded linear regression did slightly better on this metric ($55 less error per library).

![Prediction error by operating income](MAE.png)

| Estimator | Test MAE (USD) | Test RMSE (USD) |
|---|---:|---:|
| Income rule | 16,628 | 43,824 |
| Expanded linear regression | 14,456 | 32,167 |
| Tuned random forest | 14,511 | 32,058 |

## Choosing 67 reviews

Ranking by absolute gap covered 49.7% of total discrepancies and reached one lower-income library. Reserving places by income group reached 32 and covered 40.8%. Shared licensing can explain a large gap. These differences are prompts for contract review, not estimates of savings.

![Spending residuals](Gaps.png)

## Reproduction

[Final R script](Submission%203.R) includes selection, modeling, evaluation and sensitivity checks. Earlier submissions document the development process. Supply the FY 2024 IMLS Public Libraries Survey administrative file as `library_systems_FY2024_raw.csv` beside the scripts. Run `Rscript "Submission 3.R"` from that directory with randomForest installed. The original input file was absent from the submission archive.

[Explore my portfolio](https://yifei0127.github.io/#libraries) · Yifei Huang · Northeastern University
