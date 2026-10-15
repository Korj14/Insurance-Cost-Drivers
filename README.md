# [![DOI](https://zenodo.org)](https://doi.org/10.5281/zenodo.23405192)

# Insurance-Cost-Drivers
Applies probability theory and statistical inference techniques to analyse Medical Insurance Charges. The primary goal is to quantify how personal and lifestyle factors (Age, BMI, Smoking Status, ...) drive individual healthcare expenditure. 

* Requires R (v4.0 or higher) and some Tidyverse packages.
* Open source dataset available. [Direct URL](https://www.kaggle.com/datasets/mirichoi0218/insurance)
* All key statistical and non-statistical findings available in 'reports' directory as [Rmd](Insurance_Cost_Analysis/report/final_report_1.Rmd) and [html](Insurance_Cost_Analysis/report/final_report_1.html)

Key Findings (Non-Statistical)
  * Smoking Surcharge: Being a smoker adds over $23,800 to annual medical costs, independent of age or BMI.
  * Predictive Power: The MLR model is highly effective, explaining 75% of the variability in charges.
  * Sampling Rigour: The project demonstrates how reliable inference can be achieved even with small samples, provided the Central Limit Theorem holds.
