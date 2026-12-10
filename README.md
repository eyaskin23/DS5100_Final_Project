# Socioeconomic Status vs. Overdose Rates and Opioid Treatment

Northeastern University DS 5110 Fall 2026

Project Members: Caroline Bourgeois, Hugh Cole, Evelyn Yaskin, William Wallace, Benjamin Heep

## Project Overview: 
With the opioid epidemic plaguing the country, both overdose deaths & opioid addiction are massive issues that need to be addressed. 
Overdose deaths nearly 10x higher in 2023 than 1999, almost 80% from opioids. Socioeconomic factors (poverty, education, income, employment, etc) 
play a role in exposure to illicit opioids. Frequent opioid prescriptions can lead to opioid use disorder (OUD), & 
prescription rates for treatment drugs (buprenorphine, methadone, naloxone) vary across country. 

## Abstract:
With opioid overdose and opioid use disorder plaguing our country, our project goal is to look at whether county-level opioid access is proportional to access to buprenorphine and naloxone, how the level of access to opioids and treatment relates to overdose rates, and how these patterns change with socioeconomic factors. We combined CDC overdose and opioid dispensing data, CMS Medicare Part D prescribing records, and US Census Bureau socioeconomic measures. We used predictive models to help achieve the results, including fixed effects, ordinary least squares, and Lasso and Ridge regression. We also looked for counties where opioid dispensing far exceeded treatment prescription rates. Counties with higher poverty, unemployment, and SNAP benefits, and lower educational attainment and income tended to have higher overdose death and dispensing rates. However, socioeconomic variables explained little of the variation in dispensing and overdose deaths. Treatment prescribing was only weakly related to dispensing rates and socioeconomic status, and the largest gaps were in very rural counties. These results suggest that socioeconomic factors matter but are not the whole story, and there are many other factors that need to be taken into consideration.

Goals:
- Analyze effect of socioeconomic factors on overdose death rates
- Explore relationship between opioid dispensing rate & treatment prescription rate, & their relationship with drug cost & socioeconomic factors
- All data is aggregated by county & year, from 2019 to 2024

References

CDC: Overdose Prevention: https://www.cdc.gov/overdose-prevention/data-research/facts-stats/index.html

CMS: https://data.cms.gov/provider-summary-by-type-of-service/medicare-part-d-prescribers/medicare-part-…

Census Bureau: https://data.census.gov/

Prescriber NPI Files: https://www.census.gov/programs-surveys/acs/technical-documentation.html

ZIP to County Crosswalk File: https://www.huduser.gov/apps/public/uspscrosswalk/home

CDC Wonder: https://wonder.cdc.gov/controller/datarequest/D157;jsessionid=D9F390EEC537EEFA344BD37F8AC0


