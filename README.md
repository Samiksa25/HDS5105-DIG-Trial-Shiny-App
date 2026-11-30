![DIG Trial banner](docs/images/banner.png)

# DIG Trial

An interactive Shiny app that turns the Digitalis Investigation Group (DIG) trial into clear, explorable charts. In the trial, 6,800 people with heart failure were randomly given either digoxin or a placebo. The app shows who took part, what changed, and who benefited most.

## Overview

The app has two modes. **Basic** mode is written for non-specialists: it explains the trial's findings in plain language, using simple histograms and bar charts. **Expert** mode is for readers who want more detail, including statistical tests and effect estimates. Use the Basic / Expert switch in the top-right corner to move between them.

Below is a preview of the Basic mode home page.

![Basic mode home page](docs/images/overview.png)

## Basic mode: two simple charts

Basic mode is designed for people with no medical or statistics background. To keep it simple and easy to read, it uses only two familiar chart types: histograms and bar charts. Most people have seen these before, so readers can focus on what the data shows rather than on learning how to read the chart.

**Histograms** show who the patients were. When the digoxin and placebo groups overlap, it means the two groups were similar at the start, so the comparison is fair.

![Age histogram comparing the digoxin and placebo groups](docs/images/histogram.png)

**Bar charts** show what happened. Placing the two groups side by side makes the difference easy to see at a glance.

![Who benefited most? Results by age group](docs/images/benefit.png)

## Expert mode

Expert mode is for readers with a clinical or statistical background. Basic mode tells the story of the DIG trial in plain language. Expert mode shows the numbers behind that story: group comparisons, effect estimates with confidence intervals, statistical tests and data quality checks. All results update with the Expert filters (sex, race and age).

![Expert mode overview](docs/images/expert_overview.png)

### Sections

- **Overview** – A one-page summary: total patients, hospitalisations, overall mortality and the share of complete records, followed by the main outcome comparison, effect estimates and key test results.
- **Baseline** – Checks whether randomisation produced comparable groups. Compares age, BMI, sex, race, diabetes and hypertension between the Placebo and Digoxin arms, using an age pyramid, BMI-by-age lines and summary tables.
- **Outcomes** – Compares mortality, hospitalisation, and death or worsening heart failure between arms. Reports event counts, risk differences and relative risks with 95% confidence intervals, plus chi-square and Welch t-test results.
- **Survival** – Checks that the time-to-event variables (DEATHDAY, DWHFDAYS) are complete and coded consistently before any Kaplan–Meier or Cox analysis is attempted.
- **Subgroups** – Shows death or worsening heart failure by age group and diabetes status. These are descriptive comparisons, not formal interaction tests.
- **Safety** – Repeats the outcome comparison as a safety check, and reports missing data for each variable so readers can judge how complete the dataset is.

Each chart has a short "What this shows" note underneath, so results can be read correctly without leaving the page.

### Contributions

- **Live app:** (<https://bcji3b-samiksha-gaikwad.shinyapps.io/HDS5105-DIG-Trial-Shiny-App/>)
- Live app: <https://isla-yao.shinyapps.io/HDS5105-DIG-Trial-Shiny-App/>

## Running locally

1. Clone this repository and open the project in RStudio.
2. Install the required packages:
   `install.packages(c("shiny", "bslib", "ggplot2", "dplyr", "hrbrthemes", "tidyr", "bsicons", "plotly", "shinyWidgets", "shinyjs", "htmlwidgets"))`
3. Run `shiny::runApp()`.