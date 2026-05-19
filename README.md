# Work-from-Home After COVID-19: A Study of the Impact on Disabled Workers

**Authors:** Amanda Marrero, David Belyn, Laurel Urwick
**Institution:** Woods College of Advancing Studies, Boston College  
**Course:** Applied Analytics — Master's Program  
**Data Source:** [IPUMS-CPS](https://cps.ipums.org/cps/) — April cross-sections, 2015–2025  

---

## Overview

This project examines whether the normalization of remote work following the COVID-19 pandemic led to more equitable employment opportunities for workers with disabilities. Using April Current Population Survey (CPS) data spanning 2015–2025, the analysis tracks employment trends, work-from-home (WFH) participation rates, and the demographic factors that predict remote work access across disabled and non-disabled populations.

Faculty reviewers noted the addition of the regression analysis as publication-worthy, pending visual refinement.

---

## Research Questions

- Has the post-pandemic normalization of remote work reduced the employment gap between disabled and non-disabled workers?
- What demographic factors — education, age, disability status — are the strongest predictors of WFH access?
- How have return-to-office mandates affected WFH participation for disabled workers?

---

## Key Findings

- **Near-parity in WFH access** emerged by 2023–2025, with disabled workers participating at 20.5% compared to 20.6% for non-disabled workers
- **Education is the strongest predictor** of WFH access for disabled workers — those holding advanced degrees accessed remote work at 44.4%, exceeding the 40.1% rate among non-disabled peers
- **Workers aged 30–44 with disabilities** showed the highest WFH participation at 26.8% vs. 23.7% for non-disabled peers
- **WFH participation peaked in 2024** before declining through 2025, coinciding with widespread return-to-office mandates
- The **employment gap narrowed modestly** post-pandemic, from approximately 44 percentage points pre-COVID to 36 percentage points by 2025

---

## Methodology

### Data
- **Source:** IPUMS-CPS, April cross-sections 2015–2025
- **Sample:** Adults ages 18–64, filtered to labor force participants
- **Key Variables:** `DIFFANY` (disability status), `EMPSTAT` (employment), `TELWRKHR` (telework hours), `EDUC` (education), `AGE`

### Two Analytical Datasets
| Dataset | Years | Purpose |
|---|---|---|
| `disability_emp` | 2015–2025 | Employment rate analysis and logistic regression |
| `cps_clean` / `cps_analysis` | 2023–2025 | WFH participation analysis |

> **Note on WFH Data:** The IPUMS-CPS telework variables (`TELWRKHR`, `TELWRKPAY`) were not consistently recorded prior to 2021–2022. As a result, longitudinal WFH analysis is limited to the post-pandemic period. Employment gap analysis utilizes the full 2015–2025 timeframe.

### Logistic Regression
A logistic regression model was estimated to identify predictors of employment among labor force participants:

```
employment ~ disability_status + education + age_group
```

Results are reported as odds ratios. Variables were transformed into binary or categorical forms to facilitate interpretation of employment disparities across demographic groups.

### Statistical Methods
- Weighted means using CPS final person weights (`WTFINL`)
- 95% confidence intervals reported throughout
- Subgroup comparisons across disability status, education level, and age group

---

## Visualizations

| File | Description |
|---|---|
| `employment_rate_by_year.png` | Employment rates by disability status, 2015–2025 |
| `Disability_LF_Gap_2015_2025.jpeg` | Employment gap over time with COVID-19 reference line |
| `wfh_by_education.png` | WFH rates by education level and disability status |
| `wfh_by_age.png` | WFH rates by age group and disability status |
| `wfh_patterns_over_time.png` | WFH patterns (any, full-time, hybrid) 2023–2025 |

---

## Repository Structure

```
├── Marrero_Amanda_Code_final.R   # Full analysis script
├── README.md                     # Project documentation
└── outputs/
    ├── employment_rate_by_year.png
    ├── Disability_LF_Gap_2015_2025.jpeg
    ├── wfh_by_education.png
    ├── wfh_by_age.png
    └── wfh_patterns_over_time.png
```

---

## How to Run

1. Download the IPUMS-CPS extract with the variables listed above for April 2015–2025
2. Save the data file and update the file path in the script:
```r
cps_raw <- read.csv("your/path/to/CPS_allData2015_2025.gz")
```
3. Install required packages (listed at the top of the script)
4. Run `Marrero_Amanda_Code_final.R` in RStudio

---

## Limitations

- WFH variables were not tracked prior to 2021–2022, constraining longitudinal telework analysis to the post-pandemic period
- April cross-sections represent a single month per year and may not reflect seasonal variation
- Disability status is self-reported via the `DIFFANY` variable and may undercount the true disabled population

---

## References

- Flood, S., King, M., Rodgers, R., Ruggles, S., Warren, J.R., et al. (2024). *IPUMS CPS: Version 12.0*. Minneapolis, MN: IPUMS. https://doi.org/10.18128/D030.V12.0
- Brooks, J.D. & von Schrader, S. (2025). An Accommodation for Whom? *Employee Responsibilities and Rights Journal, 37*, 307–329.
- Ne'eman, A. & Maestas, N. (2023). How has COVID-19 impacted disability employment? *Disability and Health Journal, 16*(2).
- Schorb, M. (2026). Essential Return-to-Office Statistics and Trends. *Founder Reports.*

---

## Contact

**Amanda Marrero**  
M.S. Applied Analytics Candidate — Boston College  
[LinkedIn](https://www.linkedin.com/in/) | [GitHub](https://github.com/)

