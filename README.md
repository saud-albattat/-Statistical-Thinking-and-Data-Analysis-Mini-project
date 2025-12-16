## Project Overview ![Profile Views](https://komarev.com/ghpvc/?username=saud-albattat&color=yellow&style=flat-square&label=Profile+Views)
This project analyzes data from the **Early Supported Stroke Discharge Vocational Rehabilitation (ESSVR)** trial. The goal is to evaluate the effectiveness of the ESSVR programme compared to usual care for stroke survivors, specifically focusing on their return to work and general health outcomes.

The analysis is performed using **R** and **R Markdown**, utilizing statistical methods such as Logistic Regression, Survival Analysis (Kaplan-Meier & Cox Proportional Hazards), and Linear Regression.

## Research Objectives
This analysis addresses three specific research questions:

1.  **Factors for Completion:** Identify factors (e.g., age, severity) that contribute to the successful completion of the ESSVR programme.
2.  **Return to Work (RTW):** Determine whether the ESSVR programme accelerates or increases the likelihood of returning to work post-stroke.
3.  **Health Outcomes:** Evaluate if the ESSVR programme improves health and quality of life (measured by composite health scores) compared to usual care.

## Data Dictionary
The dataset includes the following variables:

| Variable | Description |
|:---|:---|
| `id` | Individual identification number |
| `sex` | Gender (Male/Female) |
| `age` | Age in years |
| `region` | Region (North West, South East, West Midlands, North East) |
| `work_status_pre` | Work status prior to stroke (e.g., Permanent, Self-Employed) |
| `hpw_pre` | Hours per week worked prior to stroke |
| `stroke_severity` | Severity of stroke (Minor, Moderate, Severe) |
| `randomisation_dte`| Date participant was randomised to ESSVR or usual care |
| `alloc` | Allocation group (ESSVR or Usual Care) |
| `rtw_flg` | Indicator: Returned to work (Yes/No) |
| `rtw_dte` | Date of return to work |
| `exit_assessment_dte` | Date of final assessment (~12 months post-randomisation) |
| `essvr_complete_flg` | Completion status of ESSVR rehabilitation components |
| `health_score` | Composite health score (0-100) at 12 months |

## Methodology & Packages
The analysis is conducted in R using the following key packages:

* **`tidyverse`** (Data manipulation and visualization via `ggplot2`)
* **`survival` & `survminer`** (Survival analysis for Return to Work times)
* **`broom`** (Tidying statistical model outputs)

### Statistical Tests Used:
* **Logistic Regression:** To predict ESSVR completion probabilities.
* **Kaplan-Meier Curves:** To visualize the time-to-event (Return to Work).
* **Cox Proportional Hazards:** To assess the hazard ratio of returning to work while controlling for covariates.
* **Linear Regression:** To model the impact of allocation on Health Scores.

## How to Run This Project
1.  Clone this repository.
2.  Ensure you have the required R packages installed:
    ```r
    install.packages(c("tidyverse", "survival", "survminer", "broom"))
    ```
3.  Open `ISTDA_Project.Rmd` in RStudio.
4.  Ensure your data file (CSV) is in the project root directory.

---
*This project was created for academic assessment purposes.*
