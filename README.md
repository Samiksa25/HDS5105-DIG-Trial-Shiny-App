![DIG Trial banner](docs/images/banner.png)

# DIG Trial

An interactive Shiny app that turns the Digitalis Investigation Group (DIG) trial into clear, explorable charts. In the trial, 6,800 people with heart failure were randomly given either digoxin or a placebo. The app shows who took part, what changed, and who benefited most.

**Live app:** <https://isla-yao.shinyapps.io/HDS5105-DIG-Trial-Shiny-App/>

## Overview

The app has two modes. **Basic** mode is written for non-specialists: it explains the trial's findings in plain language, using simple histograms and bar charts. **Expert** mode is for readers who want more detail, including survival curves, effect estimates and statistical tests. Use the Basic / Expert switch in the top-right corner to move between them.

![Basic mode home page](docs/images/overview.png)

## Basic mode: two simple charts

Basic mode is designed for people with no medical or statistics background. To keep it simple and easy to read, it uses only two familiar chart types: histograms and bar charts. Most people have seen these before, so readers can focus on what the data shows rather than on learning how to read the chart.

**Histograms** show who the patients were. When the digoxin and placebo groups overlap, it means the two groups were similar at the start, so the comparison is fair.

![Age histogram comparing the digoxin and placebo groups](docs/images/histogram.png)

**Bar charts** show what happened. Placing the two groups side by side makes the difference easy to see at a glance.

![Who benefited most? Results by age group](docs/images/benefit.png)

The filters in the sidebar (sex, race and age) update every Basic chart.

## Expert mode

Expert mode is for readers with a clinical or statistical background. Basic mode tells the story of the DIG trial in plain language; Expert mode shows the numbers behind that story. A dark sidebar holds the six sections and a separate set of filters, so Expert results can be filtered without changing Basic mode.
**Live app:** https://bcji3b-samiksha-gaikwad.shinyapps.io/HDS5105-DIG-Trial-Shiny-App/

The Expert Overview is a summary page: each card shows a thumbnail of one section's key chart and a one-line finding, and opens that section in full.

![Expert mode overview](docs/images/expert_overview.png)

### Sections

- **Overview** – One card per section, each with a thumbnail and a short result. Click a card to open the full analysis.
- **Baseline** – Checks whether randomisation produced comparable groups, using a balance plot of standardised differences, an age pyramid, BMI by age and a summary table.
- **Outcomes** – Compares mortality, hospitalisation, and death or worsening heart failure. Shows event counts, risk differences and relative risks with 95% confidence intervals, cumulative incidence over time and key statistical tests.
- **Survival** – Kaplan–Meier curves for each outcome, with a log-rank test.
- **Subgroups** – A forest plot of relative risk with 95% confidence intervals by age, sex, race and diabetes. These are descriptive estimates, not formal interaction tests.
- **Safety** – Repeats the outcome comparison as a safety check, with a heatmap showing where data are missing.

**Kaplan–Meier curves** show how the share of event-free patients changes over time in each group.

![Kaplan–Meier curves on the Survival page](docs/images/km_curve.png)

**The forest plot** shows whether the effect of digoxin looks similar across groups of patients.

![Subgroup forest plot](docs/images/forest_plot.png)

Each chart has a short "What this shows" note underneath, so results can be read correctly without leaving the page.

## Running locally

1.  Clone this repository and open the project in RStudio.

2.  Install the required packages: `install.packages(c("shiny", "bslib", "ggplot2", "dplyr", "hrbrthemes", "tidyr", "bsicons", "plotly", "shinyWidgets", "shinyjs", "htmlwidgets", "survival"))`

3.  Run `shiny::runApp()`.
