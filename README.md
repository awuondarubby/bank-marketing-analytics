# Bank Marketing: Predictive and Prescriptive Analytics

**Awuonda Rubby | M.S. Business Analytics, University of South Dakota | Fall 2026**

## Business problem
A bank has limited capacity for outbound term-deposit marketing. How can historical customer and campaign information help prioritize contacts, and how does the recommendation change when operational constraints tighten?

This academic case study connects predictive modeling with an explicit optimization decision. It uses public, historical data rather than Equity Bank or other proprietary customer data.

## Data and methods
- **Data:** [UCI Bank Marketing](https://archive.ics.uci.edu/dataset/222/bank+marketing), `bank-additional-full.csv` (41,188 observations); stratified 70/30 split, 28,831 training and 12,357 test records.
- **Predictive:** logistic regression with a contact-method-by-month interaction, compared with a tuned random forest. Duration and current-campaign contact counts were excluded to reduce pre-contact information leakage. Model selection and thresholds used training information; performance was evaluated on held-out rows.
- **Prescriptive:** binary integer programming with `lpSolve` to maximize the sum of predicted subscription probabilities subject to contact capacity and hypothetical channel or time limits. Ranking provides a check for the equal-contact-cost baseline.
- **Tools:** R, car, pROC, randomForest, ggplot2, lpSolve.

## Results
| Held-out performance | Logistic regression | Random forest |
|---|---:|---:|
| ROC AUC | **0.7948** | 0.7802 |
| Brier score (lower is better) | **0.0788** | 0.0805 |
| Sensitivity at selected threshold | 61.71% | 60.63% |

At the illustrative **10% contact capacity**, the model prioritizes 1,236 held-out records, with 593.96 expected subscriptions. There were 617 positive historical outcomes among those selected records, compared with approximately 139.2 expected from random selection at the historical rate (4.43× lift). This is a retrospective comparison, not a measured campaign improvement.

![Historical targeting lift and model-based expected subscriptions](results.png)

| Capacity | Contacts | Expected subscriptions | Historical subscribers selected | Historical lift vs. calculated random benchmark |
|---|---:|---:|---:|---:|
| 5% | 618 | 381.45 | 371 | 5.33× |
| 10% | 1,236 | 593.96 | 617 | 4.43× |
| 20% | 2,472 | 821.00 | 895 | 3.21× |
| 30% | 3,708 | 944.57 | 985 | 2.36× |

A hypothetical cellular allowance of 773 at 10% total capacity reduces expected subscriptions to 526.10. The analysis also tests capacity sensitivity, probability-ranking stability and a hypothetical time budget.

## Decision recommendation
Use probability ranking as a starting point for capacity-limited targeting; collect real channel staffing and contact-cost data, recalibrate for current campaign conditions, and validate with a prospective controlled campaign before deployment. An optimal capacity cannot be inferred without contact costs and subscription value.

## Reproduce the analysis
1. Download the named dataset from UCI and extract the CSV into a local project folder.
2. Install the listed R packages; set the working directory to that folder.
3. Run [predictive_analysis.R](predictive_analysis.R), which exports `predictive_output_for_prescriptive_analysis.csv` after its validation checks.
4. Run [prescriptive_analysis.R](prescriptive_analysis.R); it also prompts for the original bank CSV for the optional time-budget scenario.

The scripts include supplementary fold-wise validation and contact-time sensitivity sections. The headline numbers above are from the submitted predictive and prescriptive results memos, not newly rerun estimates. The random split shares historical months/economic conditions across samples; the results may overstate future-period performance. Probability estimates require calibration monitoring. Raw inputs and customer-level predictions/contact lists are intentionally not distributed here.
