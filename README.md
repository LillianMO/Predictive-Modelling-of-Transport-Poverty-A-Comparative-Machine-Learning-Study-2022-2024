# Predictive-Modelling-of-Transport-Poverty-A-Comparative-Machine-Learning-Study (2022-2024)

## Project Overview
Urban transport costs represent a significant and often overlooked burden on household finances across African
cities, yet transport affordability is rarely assessed with the same rigor as income poverty or housing cost burden.
Using the international transport poverty threshold, that is the spending of more than 25% of household income on
transport, this study investigates which demographic, employment, and transport-behaviour factors most strongly
predict transport poverty among urban commuters across six African countries (Ghana, Nigeria, Kenya, Ethiopia, Senegal, and South Africa).

## Dataset
The National Urban Mobility and Commuter Wellbeing Survey (NUMCWS) is a simulated large-scale database compiled by a fictional pan-African urban transport research consortium. It records individual commuter profiles, travel behaviour, employment characteristics, health indicators, and wellbeing outcomes across 12 cities in 6 African countries over the period 2022–2024. The dataset is generated using the R function simulate numcws(n = 500000, seed = 604), which produces 500,000 records and 41 variables spanning demographics, transport behaviour, road conditions, health, employment, and digital access.

## Methods
- Logistic Regression
- Support Vector Machine (SVM)
- XGBoost
- Spark Elastic Net Logistic Regression
- Spark Random Forest 

## Results
<img width="728" height="285" alt="Table_4_Comparative_performance" src="https://github.com/user-attachments/assets/3c9639a6-71a1-48a3-a407-206fa331c71e"/>

The model recommended for deployment is the Elastic Net Logistic Regression model. It shares the top AUC with the Spark Elastic Net, comes within 0.01 of the best F1, is the fastest model to fit, and has high interpretability. For a government policy team, having a model whose coefficients can be explained in one sentence to a non-technical minister matters as much as raw accuracy. 

## Key Findings
<img width="710" height="255" alt="SHAP_summary_plot" src="https://github.com/user-attachments/assets/8b93e102-3024-45a0-97bf-07a1326994b5" />

A person’s monthly income and preference for private cars were confirmed to be the two strongest drivers in the SHAP
analysis, with the number of transfers third. Choosing to walk reduced transport poverty risks while commuting
by private cars or motorcycle taxis increased the risk. This suggests interventions could target mode switching
incentives, and not just cash transfers.

## Limitations
The dataset is simulated, so real-world validation would be needed before deployment. Additionally, SVM and XGBoost were trained on much smaller samples than the full population, so their performance estimates carry more uncertainty than the numbers suggest. Lastly, monthly_transport_cost was deliberately excluded due to leakage risk.

## Technologies Used
- R
- Spark
- sparklyr
- tidyverse
- xgboost
- SHAP
- GitHub

## Author
Lillian M. O.
