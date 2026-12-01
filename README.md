# Employee Analytics Using R

Exploratory data analysis and statistical testing of a 1,000-record employee dataset, built as a reproducible, script-by-script R workflow.

**Author:** Shrestha Sarkar · PGDM (Finance and Business Analytics), ISBR B School, Bangalore
**Tools:** R · RStudio · ggplot2 · car · rstatix · effectsize

---

## Project Overview

This project takes a raw employee file through data understanding, cleaning, exploratory analysis and hypothesis testing to answer six business questions about pay and workforce composition. Every test has its assumptions checked, and effect sizes are reported alongside p-values.

**Business questions**

1. Does salary differ by gender?
2. Does salary differ between active and former employees?
3. Does salary differ across job titles?
4. Is age at joining related to salary?
5. Is gender associated with job title?
6. Is gender associated with employment status?

---

## Key Findings

| Finding | Result |
|---|---|
| Workforce | 1,000 employees: 61% male, 39% female; 80.2% active, 19.8% former |
| Salary | Mean 53,271, median 48,585 (right-skewed); currency not specified |
| **Job title drives salary** | Welch ANOVA F(5, 243.8) = 19.83, p < 2.2e-16; title explains about 9.5% of salary variation |
| Gender and salary | No significant difference (p = 0.198); still non-significant after controlling for job title |
| Employment status and salary | No significant difference (p = 0.477) |
| Age at joining and salary | Essentially uncorrelated (r = 0.012) |
| Gender vs job title, gender vs status | No significant association (p = 0.668, p = 0.274) |

---

## Data Notes

- **Salary floor:** 301 of 1,000 employees (30.1%) earn exactly 40,000, which is also the minimum and the first quartile. The data looks floored or censored at this value, which explains the non-normal residuals.
- **Date fields:** `latest_start_date` appears to mark the start of the latest salary/title record, not the original hire date. Age at joining is therefore approximate, and no tenure or retention conclusions are drawn.
- **Privacy:** the raw file contains employee names and IDs, so `data/` is not published in this repository. To run the scripts, place `employee-data.csv` in a local `data/` folder.

---

## Charts

### Workforce composition

<p>
<img width="2400" height="1800" alt="gender_distribution_v2" src="https://github.com/user-attachments/assets/ddff1f3e-25ab-40df-8530-4f5a7830d1ce" />
<img width="2400" height="1800" alt="employment_status_distribution" src="https://github.com/user-attachments/assets/edb135dc-1625-4333-b91c-367111c44a0e" />
</p>
<p>
<img width="2700" height="1800" alt="job_title_distribution" src="https://github.com/user-attachments/assets/cbec3628-c3a9-4148-afb5-adb37c4713cc" />
</p>

### Salary distribution and outliers

<p>
<img width="2400" height="1800" alt="salary_distribution" src="https://github.com/user-attachments/assets/5c541216-1fae-4902-9499-f226f576336a" />
<img width="1800" height="2100" alt="salary_boxplot" src="https://github.com/user-attachments/assets/c0803365-c76b-4f26-9824-fe8295704440" />
</p>

Nine salaries (six Senior Staff, three Staff; 96,750 to 106,905) lie above the upper IQR fence of 95,287. They are plausible senior pay, so they were flagged and kept.

### Salary by job title (the significant result)

<p>
<img width="3000" height="2100" alt="average_salary_by_job_title" src="https://github.com/user-attachments/assets/bc656701-38f1-4fca-9b58-c872dcdc3fca" />
<img width="2700" height="1800" alt="salary_by_job_title_anova" src="https://github.com/user-attachments/assets/a2b4f377-ecb6-444c-a7e7-a924e899bbe1" />
</p>

### Salary by gender and employment status (not significant)

<p>
<img width="2400" height="1800" alt="gender_vs_salary_t_test" src="https://github.com/user-attachments/assets/0ea3ec8f-a770-4528-bc21-f0a99e948cfd" />
<img width="2400" height="1800" alt="employment_status_vs_salary_t_test" src="https://github.com/user-attachments/assets/f3360543-dca4-4cf6-ae8c-8dfdbc501d79" />
</p>

### Age and salary

<p>
<img width="2700" height="1800" alt="age_vs_salary_scatterplot" src="https://github.com/user-attachments/assets/c45e595c-15b1-4e93-92f1-31a790fe26a0" />
</p>

### Categorical associations (not significant)

<p>
<img width="3000" height="1800" alt="gender_vs_job_title_chisquare" src="https://github.com/user-attachments/assets/208bc98e-fd7a-4be8-b0f5-8732912417ac" />
<img width="2700" height="1800" alt="employment_status_vs_gender_chisquare" src="https://github.com/user-attachments/assets/fece963f-777c-4640-be0c-72b5ed427ebe" />
</p>

---

## Statistical Results

| # | Question | Method | Statistic | p-value | Decision |
|---|---|---|---|---|---|
| 1 | Gender vs salary | Welch t-test | t = 1.287 | 0.198 | Fail to reject H₀ |
| 2 | Employment status vs salary | Welch t-test | t = −0.712 | 0.477 | Fail to reject H₀ |
| 3 | Job title vs salary | Welch ANOVA | F = 19.83 | < 2.2e-16 | **Reject H₀** |
| 4 | Age at joining vs salary | Pearson / Spearman | r = 0.0116 / ρ = 0.0160 | 0.715 / 0.614 | Fail to reject H₀ |
| 5 | Gender vs job title | Chi-square | χ² = 3.210 (df 5) | 0.668 | Fail to reject H₀ |
| 6 | Employment status vs gender | Chi-square (Yates) | χ² = 1.195 (df 1) | 0.274 | Fail to reject H₀ |

**Assumption checks for Test 3:** Levene's test (F = 17.90) shows unequal variances and Shapiro-Wilk on the residuals (W = 0.929) shows non-normality, so Welch's ANOVA with a Games-Howell post-hoc test was used.

### Games-Howell post-hoc: 8 of 15 pairs significant

| Pair | Mean difference | Adjusted p |
|---|---|---|
| Senior Engineer vs Senior Staff | 11,165 | < 0.001 |
| Senior Engineer vs Staff | 10,194 | < 0.001 |
| Assistant Engineer vs Senior Staff | 9,363 | < 0.001 |
| Engineer vs Senior Staff | 8,751 | < 0.001 |
| Assistant Engineer vs Staff | 8,392 | 0.002 |
| Senior Staff vs Technique Leader | 7,943 | < 0.001 |
| Engineer vs Staff | 7,780 | < 0.001 |
| Staff vs Technique Leader | 6,972 | 0.011 |

In every significant pair, Senior Staff or Staff earns more.

### Mean salary by group

| Job title | Count | Mean | Median |
|---|---|---|---|
| Assistant Engineer | 50 | 49,154 | 44,281 |
| Engineer | 341 | 49,767 | 46,315 |
| Senior Engineer | 103 | 47,352 | 40,788 |
| Senior Staff | 295 | 58,517 | 56,724 |
| Staff | 148 | 57,546 | 55,095 |
| Technique Leader | 63 | 50,574 | 46,745 |

| Group | Count | Mean | Median |
|---|---|---|---|
| Female | 390 | 54,011 | 50,370 |
| Male | 610 | 52,798 | 47,551 |
| Active | 802 | 53,100 | 48,402 |
| Former | 198 | 53,966 | 49,276 |

---

## Repository Structure

```
employee-analytics/
├── data/       # local only (not published): raw and cleaned employee data
├── scripts/
│   ├── 01_data_understanding.R
│   ├── 02_data_cleaning.R
│   ├── 03_exploratory_data_analysis.R
│   ├── 04_statistical_analysis.R
│   ├── 05_eda_summary.R
│   └── 06_statistical_analysis_summary.R
├── plots/      # all figures (PNG)
├── output/     # summary tables, test results and interpretations (CSV/TXT)
├── report/     # final project report
└── employee-analytics.Rproj
```

## How to Run

1. Clone the repository and open `employee-analytics.Rproj` in RStudio, so paths resolve from the project root.
2. Place `employee-data.csv` in a local `data/` folder.
3. Install the required packages:

```r
install.packages(c("ggplot2", "reshape2", "car", "rstatix", "effectsize"))
```

4. Run the scripts in order, from `01` to `06`.

---

## Limitations

- Sampling method and representativeness of the 1,000 records are unknown.
- Salary currency and period (annual or monthly) are not specified.
- About 30% of salaries sit at the 40,000 minimum, which violates normality assumptions.
- Date fields describe the latest record, so age at joining and years of service are approximate.
- The analysis is observational, so associations do not imply causation.

## Future Scope

- Confirm the meaning of the date fields and the 40,000 floor with the data owner.
- Add a fuller regression (job level, department, experience) for adjusted pay comparisons.
- Define cohorts and observation windows for a proper retention analysis.
- Produce a Quarto or R Markdown report and an interactive dashboard.
