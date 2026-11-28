![DIG Trial banner](docs/images/banner.png)

# DIG Trial Explorer

An interactive Shiny app that turns the Digitalis Investigation Group (DIG) trial into clear, explorable charts. In the trial, 6,800 people with heart failure were randomly given either digoxin or a placebo. The app shows who took part, what changed, and who benefited most.

## Overview

The app has two modes. **Basic** mode is written for non-specialists: it explains the trial's findings in plain language, using simple histograms and bar charts. **Expert** mode is for readers who want more detail, including statistical tests and effect estimates. Use the Basic / Expert switch in the top-right corner to move between them.

Below is a preview of the Basic mode home page.

![Basic mode home page](docs/images/overview.png)

## Basic mode: two simple charts

Basic mode is designed for people with no medical or statistics background. To keep it simple and easy to read, it uses only two familiar chart types: histograms and bar charts. Most people have seen these before, so readers can focus on what the data shows rather than on learning how to read the chart.

**Histograms** show who the patients were. When the digoxin and placebo groups overlap, it means the two groups were similar at the start, so the comparison is fair.

![Age histogram comparing the digoxin and placebo groups](docs/images/histogram.png)



## Expert mode: explore the data in more detail

Expert mode is for anyone who wants to take a closer look at the DIG trial data. While Basic mode gives a simple overview of the results, Expert mode allows users to explore the data in more detail and understand how the two treatment groups compare.

The dashboard has six sections, each focusing on a different part of the trial. You can also use the filters on the left to select patients by sex, race, and age. The charts and results will update based on your selections, making it easier to explore the data for different groups of patients.

### 1. Overview

This section gives a quick picture of the selected patients. It shows the total number of patients, hospitalisations, deaths, and complete records. You can also get an overall idea of how the digoxin and placebo groups compare.

![Expert mode overview](docs/images/expert-overview.png)

### 2. Baseline characteristics

Before comparing the results, it is useful to understand who took part in the trial. This section looks at patient characteristics such as age, BMI, sex, race, diabetes, and hypertension. It helps you see how similar the two treatment groups were at the beginning of the study.

![Expert mode baseline characteristics](docs/images/expert-baseline.png)

### 3. Treatment outcomes

This section looks at what happened to the patients during the trial. It compares mortality, hospitalisation, and death or worsening heart failure between the digoxin and placebo groups. You can also explore event counts, percentages, treatment effect estimates, confidence intervals, and statistical test results.

![Expert mode treatment outcomes](docs/images/expert-outcomes.png)

### 4. Survival and follow-up

Here, you can explore the information recorded about deaths and worsening heart failure, along with the available follow-up times. The section also helps you understand how much follow-up information is available in the dataset. It provides descriptive summaries rather than Kaplan–Meier or Cox survival modelling.

![Expert mode survival and follow-up](docs/images/expert-survival.png)

### 5. Subgroup analysis

Did the results look different for patients of different ages or those with diabetes? This section helps explore that question by comparing outcomes across age groups and diabetes categories. These comparisons are descriptive, so they should not be taken as proof that the treatment works differently for each group.

![Expert mode subgroup analysis](docs/images/expert-subgroups.png)

### 6. Data quality and safety

Before drawing conclusions from any dataset, it is important to check the quality of the information. This section shows missing values and record completeness, helping users understand which parts of the data are available for analysis.

![Expert mode data quality](docs/images/expert-safety.png)

**Overall, Expert mode gives users more ways to explore the DIG trial, compare the two treatment groups, and understand the results using interactive charts and statistical summaries.**

- **Live app:** [Explore the DIG Trial Explorer](https://isla-yao.shinyapps.io/HDS5105-DIG-Trial-Shiny-App/)

**Bar charts** show what happened. Placing the two groups side by side makes the difference easy to see at a glance.

![Who benefited most? Results by age group](docs/images/benefit.png)

- Live app: https://isla-yao.shinyapps.io/HDS5105-DIG-Trial-Shiny-App/
