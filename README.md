# Political Behaviour Analytics: Indigenous Australian Voters

## 📌 Project Overview
This project presents a comprehensive data mining and predictive analytics study focused on political behaviour. Utilizing survey responses from over 800 Indigenous Australian voters, this analysis aims to identify the underlying factors and demographic drivers that influence voting decisions. 

By applying a combination of statistical modeling and machine learning algorithms, the project uncovers behavioral patterns and provides evidence-based insights into the electorate's political alignment.

## 🚀 Key Findings
- **Democratic Satisfaction over Ideology:** The analysis revealed that a voter's satisfaction with the democratic process was a significantly stronger predictor of voting for the Labor party than traditional left-right ideological identification.
- **Voter Segmentation:** Successfully clustered voter demographics to highlight distinct behavioral segments and their corresponding policy priorities.

## 🛠️ Methodology & Technical Stack
- **Language & Tools:** R, RStudio
- **Machine Learning Algorithms:** 
  - **Decision Tree Classification:** To predict voting outcomes based on categorical demographic and attitudinal variables.
  - **K-Means Clustering:** To segment the voter base into distinct profiles.
  - **Association Rule Mining:** To discover hidden relationships between specific political opinions and voting actions.
- **Data Visualisation:** Generated comprehensive statistical plots to translate complex algorithmic logic into accessible business insights.

## 📂 Repository Structure
```text
├── figure/                                # Output plots and statistical visualizations
├── explore_demographic_clustering.R       # Main R script for clustering and   
                                             analysis
├── Analysis_Report.pdf                    # Final analysis report and findings
├── .gitignore                             # Hides restricted ADA source datasets
└── README.md
```
*(Note: Code files are provided for methodological review and peer collaboration.)*

## ⚠️ Data Privacy, Compliance & Availability
**The datasets and official data dictionary used in this analysis are strictly restricted and are NOT included in this repository to prevent unauthorized redistribution.**

The source data arises from the *2025 Indigenous Voters Survey* provided by the **Australian Data Archive (ADA)**. Qualified users can access the original dataset, data dictionary, and official reports directly from the [ADA Dataverse Repository](https://dataverse.ada.edu.au/dataset.xhtml?persistentId=doi:10.26193/YZGNFQ) upon agreeing to the official Terms and Conditions of Use.

**Citation:** > *Yu, Peter; Gray, Matthew; McAllister, Ian; Biddle, Nicholas; Barnes, Michael; Barnes, Sharon, 2026, "2025 Indigenous Voters Survey", https://doi.org/10.26193/YZGNFQ, ADA Dataverse, V1*

*Disclaimer: The original depositors, the Australian National University, and the Australian Data Archive bear no responsibility for the further analysis, interpretation, or outputs presented in this repository.*