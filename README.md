# Predictive-Modelling-of-Transport-Poverty-A-Comparative-Machine-Learning-Study-2022-2024

Urban transport costs represent a significant and often overlooked burden on household finances across African
cities, yet transport affordability is rarely assessed with the same rigor as income poverty or housing cost burden.
Using the international transport poverty threshold, that is the spending of more than 25% of household income on
transport, this study investigates which demographic, employment, and transport-behaviour factors most strongly
predict transport poverty among urban commuters across six African countries (Ghana, Nigeria, Kenya, Ethiopia, Senegal, and South Africa).

The National Urban Mobility and Commuter Wellbeing Survey (NUMCWS) is a simulated large-scale database compiled by a fictional pan-African urban transport research consortium. It records individual commuter profiles, travel behaviour, employment characteristics, health indicators, and wellbeing outcomes across 12 cities in 6 African countries over the period 2022–2024. The dataset is generated using the R function simulate numcws(n = 500000, seed = 604), which produces 500,000 records and 41 variables spanning demographics, transport behaviour, road conditions, health, employment, and digital access.

<img width="1050" height="750" alt="fig7_shap_beeswarm" src="https://github.com/user-attachments/assets/9e07502c-f64a-4fdf-8c66-a88d916f0646" />
<img width="1050" height="750" alt="fig6_shap_importance_bar" src="https://github.com/user-attachments/assets/43313e84-b011-4dfd-ac4a-c3eca0615437" />
<img width="900" height="600" alt="fig2_income_by_poverty" src="https://github.com/user-attachments/assets/ee979d3c-be42-45a2-8509-09b98c36dd5c" />
<img width="728" height="285" alt="Table_4_Comparative_performance" src="https://github.com/user-attachments/assets/3c9639a6-71a1-48a3-a407-206fa331c71e" />


The dataset is simulated, so real-world validation would be needed before deployment. Additionally, SVM and XGBoost were trained on much smaller samples than the full population, so their performance estimates carry more uncertainty than the numbers suggest. Lastly, monthly_transport_cost was deliberately excluded due to leakage risk.
