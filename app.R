
# ============================================================
# DIG TRIAL EXPLORER
# Complete Shiny application
# ============================================================


# 1. LOAD PACKAGES
# ============================================================

library(shiny)
library(shinyWidgets)
library(bslib)
library(ggplot2)
library(dplyr)
library(hrbrthemes)
library(tidyr)
library(bsicons)
library(plotly)


# 2. LOAD AND PREPARE DATA
# ============================================================

if (file.exists("Data/DIG_clean.rds")) {
  dig <- readRDS("Data/DIG_clean.rds")
} else if (file.exists("Data/DIG-1.csv")) {
  dig <- read.csv("Data/DIG-1.csv")
} else {
  stop("DIG dataset not found. Check the Data folder.")
}

required_variables <- c(
  "TRTMT", "AGE", "BMI", "SEX", "RACE", "DIABETES",
  "HYPERTEN", "DEATH", "HOSP", "DWHF", "DEATHDAY",
  "DWHFDAYS", "HEARTRTE", "PREVMI", "ANGINA",
  "SYSBP", "DIABP"
)

missing_variables <- setdiff(required_variables, names(dig))

if (length(missing_variables) > 0) {
  stop(
    paste(
      "The dataset is missing these variables:",
      paste(missing_variables, collapse = ", ")
    )
  )
}

dig <- dig %>%
  mutate(
    group = factor(
      TRTMT,
      levels = c(0, 1),
      labels = c("Placebo", "Digoxin")
    ),
    age_group = cut(
      AGE,
      breaks = c(0, 60, 70, 100),
      labels = c("Under 60", "60–70", "Over 70"),
      right = FALSE
    ),
    diabetes = factor(
      DIABETES,
      levels = c(0, 1),
      labels = c("No diabetes", "Diabetes")
    )
  )


# Treatment colours
treatment_colours <- c(
  "Placebo" = "#6e03ab",
  "Digoxin" = "#0b5cbf"
)

standard_colours <- c(
  "Placebo" = "#6e03ab",
  "Digoxin" = "#0ac219"
)


# 3. USER INTERFACE
# ============================================================

ui <- page_navbar(
  
  id = "main_nav",
  
  title = "DIG Trial Explorer",
  
  # ----------------------------------------------------------
  # STANDARD MODE: OVERVIEW
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Overview",
    
    div(
      class = "overview-wrap",
      
      div(
        style = "text-align:center; padding:40px 0 24px;",
        
        h1(
          "Digoxin: an old medicine, a fair test",
          style = "font-weight:800; letter-spacing:1px;"
        ),
        
        p(
          "See who took part, what changed, and who benefited most.",
          style = "color:#6b7280; font-size:18px;"
        )
      ),
      
      hr(
        style = paste(
          "width:100%; height:12px; border:none;",
          "border-radius:7px; opacity:1; margin-bottom:40px;",
          "background:linear-gradient(to right,",
          "#0b5cbf, rgba(11,92,191,0));"
        )
      ),
      
      layout_columns(
        col_widths = c(6, 6),
        gap = "40px",
        
        tags$img(
          src = "banner.png",
          style = paste(
            "width:100%; height:100%; max-height:440px;",
            "object-fit:cover; border-radius:12px;"
          )
        ),
        
        layout_column_wrap(
          width = 1,
          gap = "24px",
          
          value_box(
            title = "Patients in the trial",
            value = "6,800",
            showcase = bs_icon("people"),
            theme = "primary"
          ),
          
          value_box(
            title = "Heart failure hospital stays",
            value = "See trial results",
            showcase = bs_icon("hospital"),
            theme = "primary"
          ),
          
          value_box(
            title = "Treatment comparison",
            value = "Placebo vs Digoxin",
            showcase = bs_icon("heart-pulse"),
            theme = "primary"
          )
        )
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: PATIENTS
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Patients",
    
    selectInput(
      "patient_chart",
      "What would you like to see?",
      choices = c(
        "Age",
        "BMI",
        "Heart rate",
        "Blood pressure",
        "Race",
        "Medical history"
      )
    ),
    
    plotOutput("age_plot", height = "500px")
  ),
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: DID IT HELP?
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Did it help?",
    
    selectInput(
      "effect_chart",
      "What would you like to see?",
      choices = c("Overall result", "Over time")
    ),
    
    plotOutput("effect_plot", height = "500px")
  ),
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: WHO BENEFITED?
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Who benefited?",
    
    selectInput(
      "benefit_chart",
      "What would you like to see?",
      choices = c("By age", "By diabetes")
    ),
    
    plotOutput("benefit_plot", height = "500px")
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: OVERVIEW
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Expert Overview",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        
        h2("DIG Trial Dashboard"),
        
        p(
          "An overview of trial participants, treatment outcomes and data quality."
        )
      ),
      
      fluidRow(
        column(
          3,
          div(
            class = "dashboard-kpi",
            div(class = "kpi-icon", bs_icon("people")),
            h6("Total patients"),
            h3(textOutput("kpi_patients"))
          )
        ),
        
        column(
          3,
          div(
            class = "dashboard-kpi",
            div(class = "kpi-icon", bs_icon("hospital")),
            h6("Hospitalisations"),
            h3(textOutput("kpi_hospitalisations"))
          )
        ),
        
        column(
          3,
          div(
            class = "dashboard-kpi",
            div(class = "kpi-icon", bs_icon("heart-pulse")),
            h6("Overall mortality"),
            h3(textOutput("kpi_mortality"))
          )
        ),
        
        column(
          3,
          div(
            class = "dashboard-kpi",
            div(class = "kpi-icon", bs_icon("clipboard-check")),
            h6("Complete records"),
            h3(textOutput("kpi_complete"))
          )
        )
      ),
      
      div(
        class = "dashboard-panel",
        
        h4("Treatment outcomes"),
        
        p(
          "Observed outcome percentages in the Placebo and Digoxin groups."
        ),
        
        plotlyOutput("expert_outcome_plot", height = "380px"),
        
        div(
          class = "chart-explanation",
          "How to read this: The chart compares the percentage of patients experiencing each outcome. Lower percentages indicate fewer recorded events."
        )
      ),
      
      fluidRow(
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Treatment effect estimates"),
            tableOutput("expert_effect_table")
          )
        ),
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Key statistical findings"),
            tableOutput("expert_tests_table")
          )
        )
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: BASELINE
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Baseline",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Baseline characteristics"),
        p("Explore the demographic and clinical characteristics of trial participants.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Patient characteristics by treatment group"),
        tableOutput("expert_characteristics")
      ),
      
      fluidRow(
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Age distribution"),
            plotlyOutput("expert_age_plot", height = "420px")
          )
        ),
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("BMI distribution"),
            plotlyOutput("expert_bmi_plot", height = "420px")
          )
        )
      ),
      
      fluidRow(
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Patient demographic profile"),
            plotlyOutput("expert_demographic_plot", height = "420px")
          )
        ),
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Demographic counts"),
            tableOutput("expert_demographics")
          )
        )
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: OUTCOMES
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Outcomes",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Treatment outcomes"),
        p("Compare clinical outcomes and assess the evidence for differences between treatment groups.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome percentages"),
        plotlyOutput("expert_outcome_detail", height = "400px")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome counts and percentages"),
        tableOutput("expert_treatment_table")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Treatment effect estimates"),
        tableOutput("expert_effect_table"),
        
        div(
          class = "chart-explanation",
          "Risk difference is the difference in event risk between Digoxin and Placebo. Relative risk compares the event risk in the two groups."
        )
      ),
      
      fluidRow(
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("P-value comparison"),
            plotOutput("expert_pvalue_plot", height = "320px")
          )
        ),
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Statistical test results"),
            tableOutput("expert_tests_table")
          )
        )
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: SURVIVAL
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Survival",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Survival analysis"),
        p("Check the availability and completeness of event and follow-up information before conducting survival analysis.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Survival data readiness"),
        tableOutput("expert_survival_check")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Follow-up time summary"),
        tableOutput("expert_followup_table")
      ),
      
      div(
        class = "chart-explanation",
        "Important: These checks do not constitute a Kaplan–Meier analysis. Event coding and follow-up time for censored participants must be verified before survival estimates or a Cox model are produced."
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: SUBGROUPS
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Subgroups",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Subgroup analysis"),
        p("Explore the observed treatment outcomes across age and diabetes groups.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome by age group"),
        plotlyOutput("expert_subgroup_age", height = "400px")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome by diabetes status"),
        plotlyOutput("expert_subgroup_diabetes", height = "400px")
      ),
      
      div(
        class = "chart-explanation",
        "These charts describe observed subgroup percentages. They do not establish that treatment effects differ between subgroups. A formal interaction analysis would be needed for that conclusion."
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: SAFETY
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Safety",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Safety and data quality"),
        p("Review recorded clinical events and assess missing information in the dataset.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Safety outcome comparison"),
        plotlyOutput("expert_safety_plot", height = "400px")
      ),
      
      fluidRow(
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Data completeness"),
            h5(textOutput("expert_complete_records")),
            plotlyOutput("expert_missing_plot", height = "420px")
          )
        ),
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Missing data summary"),
            tableOutput("expert_missing_table")
          )
        )
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT SWITCH
  # ----------------------------------------------------------
  
  nav_item(
    div(
      style = paste(
        "display:flex; align-items:center;",
        "padding:8px 18px;"
      ),
      
      input_switch(
        id = "expert_mode",
        label = "Expert",
        value = FALSE,
        width = "auto"
      )
    )
  ),
  
  
  # ----------------------------------------------------------
  # THEME AND NAVIGATION SETTINGS
  # ----------------------------------------------------------
  
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    primary = "#315c9b",
    bg = "#f4f7fb",
    fg = "#253247"
  ),
  
  navbar_options = navbar_options(
    collapsible = FALSE
  ),
  
  header = tags$style(HTML("

    .navbar-brand {
      font-weight: 800;
      letter-spacing: 0.5px;
    }

    .navbar-collapse {
      justify-content: center;
    }

    .navbar-nav {
      flex-grow: 0;
      margin: 0 auto;
      background: white;
      border-radius: 999px;
      padding: 6px;
      gap: 8px;
    }

    .navbar-nav .nav-link {
      border-radius: 999px;
      padding: 10px 18px !important;
      color: #0b5cbf !important;
    }

    .navbar-nav .nav-link.active {
      background: #0b5cbf;
      color: white !important;
    }

    body {
      background: #f4f7fb;
      color: #253247;
    }

    .navbar {
      box-shadow: 0 2px 12px rgba(30, 55, 90, .08);
    }

    .overview-wrap {
      max-width: 1100px;
      margin: 0 auto !important;
      padding: 0 24px 24px;
    }

    .expert-dashboard {
      max-width: 1500px;
      margin: 0 auto;
      padding: 24px;
      background: #edf3fc;
      border-radius: 20px;
    }

    .dashboard-header {
      padding: 12px 4px 22px;
    }

    .dashboard-header h2 {
      font-size: 27px;
      font-weight: 800;
      color: #203a60;
      margin-bottom: 6px;
    }

    .dashboard-header p {
      color: #718096;
      font-size: 14px;
    }

    .dashboard-kpi {
      background: linear-gradient(145deg, #ffffff, #f3f6fd);
      border: 1px solid #e3eaf5;
      border-radius: 18px;
      padding: 20px;
      min-height: 135px;
      margin-bottom: 18px;
      box-shadow: 0 5px 18px rgba(40, 65, 110, 0.06);
    }

    .dashboard-kpi h6 {
      color: #65748b;
      font-size: 13px;
      margin-top: 12px;
    }

    .dashboard-kpi h3 {
      color: #203a60;
      font-weight: 800;
      font-size: 24px;
      margin-top: 5px;
    }

    .kpi-icon {
      color: #315c9b;
      font-size: 22px;
    }

    .dashboard-panel {
      background: #ffffff;
      border: 1px solid #e1e9f4;
      border-radius: 18px;
      padding: 20px;
      margin-bottom: 20px;
      min-height: 100px;
      box-shadow: 0 5px 18px rgba(40, 65, 110, 0.05);
      overflow-x: auto;
    }

    .dashboard-panel h4 {
      color: #263b5a;
      font-size: 16px;
      font-weight: 750;
      margin-bottom: 12px;
    }

    .dashboard-panel > p {
      color: #8995a8;
      font-size: 12px;
      margin-bottom: 15px;
    }

    .chart-explanation {
      background: #f1f5fc;
      border-radius: 9px;
      padding: 11px 13px;
      margin-top: 12px;
      color: #61718a;
      font-size: 12px;
      line-height: 1.6;
    }

    .dashboard-panel table {
      width: 100%;
      font-size: 12px;
    }

    .dashboard-panel .table {
      margin-bottom: 0;
    }

    @media (max-width: 768px) {
      .expert-dashboard {
        padding: 12px;
      }

      .dashboard-kpi {
        min-height: 115px;
      }

      .dashboard-panel {
        padding: 14px;
      }
    }

  ")),
  
  # ----------------------------------------------------------
  # SIDEBAR FILTERS
  # ----------------------------------------------------------
  
  sidebar = sidebar(
    open = "closed",
    
    conditionalPanel(
      condition = "input.expert_mode != true",
      
      h4("Patient filters"),
      
      checkboxGroupInput(
        "sex",
        "Sex",
        choices = c("Male" = 1, "Female" = 2),
        selected = c(1, 2)
      ),
      
      checkboxGroupInput(
        "race",
        "Race",
        choices = c("White" = 1, "Non-white" = 2),
        selected = c(1, 2)
      ),
      
      sliderInput(
        "age",
        "Age",
        min = 21,
        max = 90,
        value = c(21, 90)
      )
    )
  )
)


# 4. SERVER
# ============================================================

server <- function(input, output, session) {
  
  
  # ----------------------------------------------------------
  # NAVIGATION SWITCH
  # ----------------------------------------------------------
  
  standard_tabs <- c(
    "Overview",
    "Patients",
    "Did it help?",
    "Who benefited?"
  )
  
  expert_tabs <- c(
    "Expert Overview",
    "Baseline",
    "Outcomes",
    "Survival",
    "Subgroups",
    "Safety"
  )
  
  update_navigation <- function(expert = FALSE) {
    
    if (expert) {
      
      for (tab in standard_tabs) {
        bslib::nav_hide("main_nav", target = tab)
      }
      
      for (tab in expert_tabs) {
        bslib::nav_show("main_nav", target = tab)
      }
      
      bslib::nav_select(
        "main_nav",
        selected = "Expert Overview"
      )
      
    } else {
      
      for (tab in expert_tabs) {
        bslib::nav_hide("main_nav", target = tab)
      }
      
      for (tab in standard_tabs) {
        bslib::nav_show("main_nav", target = tab)
      }
      
      bslib::nav_select(
        "main_nav",
        selected = "Overview"
      )
    }
  }
  
  session$onFlushed(
    function() {
      update_navigation(FALSE)
    },
    once = TRUE
  )
  
  observeEvent(input$expert_mode, {
    
    update_navigation(
      isTRUE(input$expert_mode)
    )
    
  }, ignoreInit = TRUE)
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: FILTERED DATA
  # ----------------------------------------------------------
  
  filtered_data <- reactive({
    
    req(input$sex, input$race, input$age)
    
    dig %>%
      filter(
        SEX %in% as.numeric(input$sex),
        RACE %in% as.numeric(input$race),
        AGE >= input$age[1],
        AGE <= input$age[2]
      )
    
  })
  
  
  # ----------------------------------------------------------
  # EXPERT MODE: FULL DATA
  # ----------------------------------------------------------
  
  expert_data <- reactive({
    dig
  })
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: PATIENTS
  # ----------------------------------------------------------
  
  output$age_plot <- renderPlot({
    
    filtered <- filtered_data()
    
    if (input$patient_chart == "Age") {
      
      filtered %>%
        ggplot(aes(x = AGE, fill = group)) +
        geom_histogram(
          colour = "#e9ecef",
          alpha = 0.6,
          position = "identity",
          binwidth = 5
        ) +
        scale_fill_manual(values = standard_colours) +
        theme_ipsum() +
        coord_cartesian(xlim = c(20, 95)) +
        labs(
          title = "How old were the patients?",
          x = "Age (years)",
          y = "Number of patients",
          fill = ""
        )
      
    } else if (input$patient_chart == "BMI") {
      
      filtered %>%
        ggplot(aes(x = BMI, fill = group)) +
        geom_histogram(
          colour = "#e9ecef",
          alpha = 0.6,
          position = "identity",
          binwidth = 2,
          na.rm = TRUE
        ) +
        scale_fill_manual(values = standard_colours) +
        theme_ipsum() +
        coord_cartesian(xlim = c(10, 60)) +
        labs(
          title = "Body weight of the patients",
          x = "BMI (kg/m²)",
          y = "Number of patients",
          fill = ""
        )
      
    } else if (input$patient_chart == "Heart rate") {
      
      filtered %>%
        ggplot(aes(x = HEARTRTE, fill = group)) +
        geom_histogram(
          colour = "#e9ecef",
          alpha = 0.6,
          position = "identity",
          binwidth = 5,
          na.rm = TRUE
        ) +
        scale_fill_manual(values = standard_colours) +
        theme_ipsum() +
        coord_cartesian(xlim = c(30, 160)) +
        labs(
          title = "What were the patients' heart rates?",
          x = "Heart rate (beats/min)",
          y = "Number of patients",
          fill = ""
        )
      
    } else if (input$patient_chart == "Blood pressure") {
      
      ggplot(filtered) +
        geom_histogram(
          aes(
            x = SYSBP,
            y = after_stat(count),
            fill = group
          ),
          colour = "#e9ecef",
          alpha = 0.6,
          position = "identity",
          binwidth = 10,
          na.rm = TRUE
        ) +
        geom_histogram(
          aes(
            x = DIABP,
            y = -after_stat(count),
            fill = group
          ),
          colour = "#e9ecef",
          alpha = 0.6,
          position = "identity",
          binwidth = 10,
          na.rm = TRUE
        ) +
        theme_ipsum() +
        labs(
          title = "Blood pressure by treatment group",
          x = "Blood pressure (mmHg)",
          y = "Number of patients",
          fill = ""
        ) +
        scale_fill_manual(values = standard_colours) +
        scale_y_continuous(labels = abs)
      
    } else if (input$patient_chart == "Race") {
      
      filtered$race <- factor(
        filtered$RACE,
        levels = c(1, 2),
        labels = c("White", "Non-white")
      )
      
      ggplot(
        filtered,
        aes(x = race, fill = group)
      ) +
        geom_bar(
          position = "dodge",
          colour = "#e9ecef",
          width = 0.4
        ) +
        coord_flip() +
        scale_fill_manual(values = standard_colours) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        labs(
          title = "Ethnic background of the patients",
          x = "",
          y = "Number of patients",
          fill = ""
        )
      
    } else if (input$patient_chart == "Medical history") {
      
      history <- filtered %>%
        group_by(group) %>%
        summarise(
          `Prior heart attack` = mean(PREVMI, na.rm = TRUE) * 100,
          `Angina` = mean(ANGINA, na.rm = TRUE) * 100,
          `Diabetes` = mean(DIABETES, na.rm = TRUE) * 100,
          `High blood pressure` = mean(HYPERTEN, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      history_long <- history %>%
        pivot_longer(
          cols = -group,
          names_to = "condition",
          values_to = "percent"
        )
      
      ggplot(
        history_long,
        aes(
          x = reorder(condition, percent),
          y = percent,
          fill = group
        )
      ) +
        geom_col(
          position = "dodge",
          colour = "#e9ecef",
          width = 0.4
        ) +
        coord_flip() +
        scale_fill_manual(values = standard_colours) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        labs(
          title = "Medical history of the patients",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )
    }
    
  })
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: DID IT HELP?
  # ----------------------------------------------------------
  
  output$effect_plot <- renderPlot({
    
    filtered <- filtered_data()
    
    if (input$effect_chart == "Overall result") {
      
      effect <- filtered %>%
        group_by(group) %>%
        summarise(
          `Died` = mean(DEATH, na.rm = TRUE) * 100,
          `Died or hospitalised for heart failure` =
            mean(DWHF, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      effect_long <- effect %>%
        pivot_longer(
          cols = -group,
          names_to = "outcome",
          values_to = "percent"
        )
      
      ggplot(
        effect_long,
        aes(x = outcome, y = percent, fill = group)
      ) +
        geom_col(
          position = position_dodge(width = 0.6),
          colour = "#e9ecef",
          width = 0.4
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(values = standard_colours) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        labs(
          title = "Treatment outcomes",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )
      
    } else if (input$effect_chart == "Over time") {
      
      by_year <- filtered %>%
        group_by(group) %>%
        summarise(
          `After 1 year` =
            mean(DWHF == 1 & DWHFDAYS <= 365, na.rm = TRUE) * 100,
          `After 2 years` =
            mean(DWHF == 1 & DWHFDAYS <= 730, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      by_year_long <- by_year %>%
        pivot_longer(
          cols = -group,
          names_to = "time",
          values_to = "percent"
        )
      
      ggplot(
        by_year_long,
        aes(x = time, y = percent, fill = group)
      ) +
        geom_col(
          position = position_dodge(width = 0.6),
          colour = "#e9ecef",
          width = 0.6
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(values = standard_colours) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        labs(
          title = "Did digoxin help?",
          subtitle = "Died or hospitalised for heart failure, over time",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )
    }
    
  })
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: WHO BENEFITED?
  # ----------------------------------------------------------
  
  output$benefit_plot <- renderPlot({
    
    filtered <- filtered_data()
    
    if (input$benefit_chart == "By age") {
      
      benefit <- filtered %>%
        group_by(age_group, group, .drop = FALSE) %>%
        summarise(
          percent = mean(DWHF, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      ggplot(
        benefit,
        aes(x = age_group, y = percent, fill = group)
      ) +
        geom_col(
          position = position_dodge(width = 0.6),
          colour = "#e9ecef",
          width = 0.6
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(values = standard_colours) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        scale_x_discrete(drop = FALSE) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        labs(
          title = "Who benefited most?",
          subtitle = "Died or hospitalised for heart failure, by age group",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )
      
    } else if (input$benefit_chart == "By diabetes") {
      
      benefit_diab <- filtered %>%
        group_by(diabetes, group) %>%
        summarise(
          percent = mean(DWHF, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      ggplot(
        benefit_diab,
        aes(x = diabetes, y = percent, fill = group)
      ) +
        geom_col(
          position = position_dodge(width = 0.6),
          colour = "#e9ecef",
          width = 0.6
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(values = standard_colours) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        labs(
          title = "Who benefited most?",
          subtitle = "Died or hospitalised for heart failure, by diabetes",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )
    }
    
  })
  
  
  # ==========================================================
  # EXPERT MODE OUTPUTS
  # ==========================================================
  
  
  # ----------------------------------------------------------
  # KPI CARDS
  # ----------------------------------------------------------
  
  output$kpi_patients <- renderText({
    format(nrow(dig), big.mark = ",")
  })
  
  output$kpi_hospitalisations <- renderText({
    
    n <- sum(dig$HOSP == 1, na.rm = TRUE)
    
    paste0(
      format(n, big.mark = ","),
      " (",
      round(mean(dig$HOSP == 1, na.rm = TRUE) * 100, 1),
      "%)"
    )
  })
  
  output$kpi_mortality <- renderText({
    
    paste0(
      round(mean(dig$DEATH == 1, na.rm = TRUE) * 100, 1),
      "%"
    )
  })
  
  output$kpi_complete <- renderText({
    
    paste0(
      round(mean(complete.cases(dig)) * 100, 1),
      "%"
    )
  })
  
  
  # ----------------------------------------------------------
  # BASELINE CHARACTERISTICS
  # ----------------------------------------------------------
  
  output$expert_characteristics <- renderTable({
    
    expert_data() %>%
      group_by(group) %>%
      summarise(
        Patients = n(),
        `Mean age` = round(mean(AGE, na.rm = TRUE), 2),
        `Age SD` = round(sd(AGE, na.rm = TRUE), 2),
        `Mean BMI` = round(mean(BMI, na.rm = TRUE), 2),
        `BMI SD` = round(sd(BMI, na.rm = TRUE), 2),
        .groups = "drop"
      )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  output$expert_demographics <- renderTable({
    
    dat <- expert_data()
    
    make_demo <- function(variable, label, value_labels) {
      
      value <- factor(
        dat[[variable]],
        levels = as.numeric(names(value_labels)),
        labels = unname(value_labels)
      )
      
      out <- as.data.frame(
        table(dat$group, value, useNA = "ifany")
      )
      
      names(out) <- c("Treatment", "Category", "Patients")
      out$Variable <- label
      
      out[, c("Variable", "Treatment", "Category", "Patients")]
    }
    
    bind_rows(
      make_demo("SEX", "Sex", c("1" = "Male", "2" = "Female")),
      make_demo("RACE", "Race", c("1" = "White", "2" = "Non-white")),
      make_demo("DIABETES", "Diabetes", c("0" = "No", "1" = "Yes")),
      make_demo("HYPERTEN", "Hypertension", c("0" = "No", "1" = "Yes"))
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # ----------------------------------------------------------
  # AGE DISTRIBUTION
  # ----------------------------------------------------------
  
  output$expert_age_plot <- renderPlotly({
    
    dat <- expert_data() %>%
      filter(!is.na(AGE), !is.na(group)) %>%
      mutate(
        Age_band = cut(
          AGE,
          breaks = seq(20, 100, by = 5),
          right = FALSE,
          include.lowest = TRUE
        )
      ) %>%
      filter(!is.na(Age_band))
    
    age_summary <- dat %>%
      count(Age_band, group, name = "Patients") %>%
      complete(
        Age_band,
        group,
        fill = list(Patients = 0)
      ) %>%
      mutate(
        Plot_count = ifelse(
          group == "Placebo",
          -Patients,
          Patients
        ),
        Age_order = as.integer(Age_band)
      ) %>%
      arrange(Age_order)
    
    age_frames <- sort(unique(age_summary$Age_order))
    
    plot_data <- bind_rows(
      lapply(age_frames, function(frame_number) {
        
        age_summary %>%
          filter(Age_order <= frame_number) %>%
          mutate(
            Frame = paste0("Up to age band ", frame_number)
          )
        
      })
    )
    
    plot_ly(
      data = plot_data,
      x = ~Plot_count,
      y = ~Age_band,
      color = ~group,
      frame = ~Frame,
      type = "bar",
      orientation = "h",
      colors = treatment_colours,
      text = ~Patients,
      hovertemplate = paste(
        "Age group: %{y}",
        "<br>Patients: %{text}",
        "<extra>%{fullData.name}</extra>"
      )
    ) %>%
      layout(
        title = "Age distribution by treatment group",
        xaxis = list(
          title = "Number of patients",
          zeroline = TRUE
        ),
        yaxis = list(
          title = "Age group",
          autorange = "reversed"
        ),
        barmode = "overlay",
        legend = list(
          orientation = "h",
          y = -0.2
        ),
        margin = list(l = 100, b = 80)
      ) %>%
      animation_opts(
        frame = 700,
        transition = 300,
        redraw = TRUE
      ) %>%
      animation_button() %>%
      animation_slider()
    
  })
  
  
  # ----------------------------------------------------------
  # BMI DISTRIBUTION BY AGE
  # ----------------------------------------------------------
  
  output$expert_bmi_plot <- renderPlotly({
    
    dat <- expert_data() %>%
      filter(!is.na(BMI), !is.na(AGE), !is.na(group)) %>%
      mutate(
        Age_band = cut(
          AGE,
          breaks = seq(20, 100, by = 10),
          right = FALSE,
          include.lowest = TRUE
        )
      ) %>%
      filter(!is.na(Age_band))
    
    bmi_data <- dat %>%
      group_by(Age_band, group) %>%
      summarise(
        Mean_BMI = mean(BMI, na.rm = TRUE),
        .groups = "drop"
      )
    
    age_levels <- levels(dat$Age_band)
    
    bmi_frames <- bind_rows(
      lapply(seq_along(age_levels), function(i) {
        
        bmi_data %>%
          filter(Age_band %in% age_levels[1:i]) %>%
          mutate(Frame = paste("Age groups:", i))
        
      })
    )
    
    plot_ly(
      data = bmi_frames,
      x = ~Age_band,
      y = ~Mean_BMI,
      color = ~group,
      frame = ~Frame,
      type = "scatter",
      mode = "lines+markers",
      colors = treatment_colours,
      line = list(width = 3),
      marker = list(size = 9),
      hovertemplate = paste(
        "Age group: %{x}",
        "<br>Mean BMI: %{y:.2f}",
        "<extra>%{fullData.name}</extra>"
      )
    ) %>%
      layout(
        title = "Mean BMI across age groups",
        xaxis = list(title = "Age group"),
        yaxis = list(title = "Mean BMI (kg/m²)"),
        legend = list(orientation = "h", y = -0.2)
      ) %>%
      animation_opts(
        frame = 1000,
        transition = 500,
        redraw = TRUE
      ) %>%
      animation_slider(
        currentvalue = list(prefix = "Showing ")
      ) %>%
      animation_button(
        x = 1,
        xanchor = "right",
        y = 0,
        yanchor = "top"
      )
    
  })
  
  
  # ----------------------------------------------------------
  # DEMOGRAPHIC RADAR CHART
  # ----------------------------------------------------------
  
  output$expert_demographic_plot <- renderPlotly({
    
    dat <- expert_data()
    
    radar_data <- dat %>%
      group_by(group) %>%
      summarise(
        Male = mean(SEX == 1, na.rm = TRUE) * 100,
        White = mean(RACE == 1, na.rm = TRUE) * 100,
        Diabetes = mean(DIABETES == 1, na.rm = TRUE) * 100,
        Hypertension = mean(HYPERTEN == 1, na.rm = TRUE) * 100,
        .groups = "drop"
      ) %>%
      pivot_longer(
        cols = -group,
        names_to = "Characteristic",
        values_to = "Percentage"
      )
    
    radar_data$Characteristic <- factor(
      radar_data$Characteristic,
      levels = c(
        "Male",
        "White",
        "Diabetes",
        "Hypertension"
      )
    )
    
    radar_data <- radar_data %>%
      arrange(group, Characteristic)
    
    plot_ly(
      data = radar_data,
      type = "scatterpolar",
      mode = "lines+markers",
      r = ~Percentage,
      theta = ~Characteristic,
      color = ~group,
      line = list(width = 3),
      marker = list(size = 8),
      fill = "toself",
      colors = treatment_colours,
      hovertemplate = paste(
        "Characteristic: %{theta}",
        "<br>Percentage: %{r:.1f}%",
        "<extra>%{fullData.name}</extra>"
      )
    ) %>%
      layout(
        title = "Patient characteristics by treatment group",
        polar = list(
          radialaxis = list(
            visible = TRUE,
            range = c(0, 100),
            ticksuffix = "%"
          )
        ),
        legend = list(
          orientation = "h",
          y = -0.15
        )
      )
    
  })
  
  
  # ----------------------------------------------------------
  # OUTCOME COUNTS AND PERCENTAGES
  # ----------------------------------------------------------
  
  outcome_variables <- c(
    "Mortality" = "DEATH",
    "Hospitalisation" = "HOSP",
    "Death or worsening heart failure" = "DWHF"
  )
  
  
  output$expert_treatment_table <- renderTable({
    
    dat <- expert_data()
    
    bind_rows(
      lapply(names(outcome_variables), function(label) {
        
        variable <- outcome_variables[[label]]
        
        dat %>%
          filter(!is.na(group), !is.na(.data[[variable]])) %>%
          group_by(group) %>%
          summarise(
            Outcome = label,
            Patients = n(),
            Events = sum(.data[[variable]] == 1),
            `Percentage (%)` = round(
              mean(.data[[variable]] == 1) * 100,
              2
            ),
            .groups = "drop"
          )
        
      })
    ) %>%
      select(
        Outcome,
        Treatment = group,
        Patients,
        Events,
        `Percentage (%)`
      )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # ----------------------------------------------------------
  # TREATMENT EFFECT ESTIMATES
  # ----------------------------------------------------------
  
  output$expert_effect_table <- renderTable({
    
    dat <- expert_data()
    
    bind_rows(
      lapply(names(outcome_variables), function(label) {
        
        variable <- outcome_variables[[label]]
        
        d <- dat[
          !is.na(dat[[variable]]) & !is.na(dat$group),
          ,
          drop = FALSE
        ]
        
        placebo <- d[d$group == "Placebo", , drop = FALSE]
        digoxin <- d[d$group == "Digoxin", , drop = FALSE]
        
        n0 <- nrow(placebo)
        n1 <- nrow(digoxin)
        
        e0 <- sum(placebo[[variable]] == 1)
        e1 <- sum(digoxin[[variable]] == 1)
        
        p0 <- if (n0 > 0) e0 / n0 else NA_real_
        p1 <- if (n1 > 0) e1 / n1 else NA_real_
        
        rd_ci <- tryCatch(
          prop.test(
            c(e1, e0),
            c(n1, n0),
            correct = FALSE
          )$conf.int,
          error = function(e) c(NA_real_, NA_real_)
        )
        
        rr <- if (!is.na(p0) && p0 > 0) {
          p1 / p0
        } else {
          NA_real_
        }
        
        rr_ci <- if (
          e0 > 0 &&
          e1 > 0 &&
          n0 > e0 &&
          n1 > e1
        ) {
          
          se <- sqrt(
            1 / e1 - 1 / n1 +
              1 / e0 - 1 / n0
          )
          
          exp(log(rr) + c(-1, 1) * 1.96 * se)
          
        } else {
          c(NA_real_, NA_real_)
        }
        
        data.frame(
          Outcome = label,
          
          `Risk difference: Digoxin - Placebo (percentage points)` =
            round(100 * (p1 - p0), 2),
          
          `95% CI for risk difference` = paste0(
            round(100 * rd_ci[1], 2),
            " to ",
            round(100 * rd_ci[2], 2)
          ),
          
          `Relative risk` = round(rr, 3),
          
          `95% CI for relative risk` = if (
            all(is.finite(rr_ci))
          ) {
            paste0(
              round(rr_ci[1], 3),
              " to ",
              round(rr_ci[2], 3)
            )
          } else {
            "Not estimable with zero cells"
          },
          
          check.names = FALSE
        )
      })
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # ----------------------------------------------------------
  # OUTCOME PLOT
  # ----------------------------------------------------------
  
  make_outcome_plot <- function(dat, selected_outcomes) {
    
    plot_data <- bind_rows(
      lapply(selected_outcomes, function(label) {
        
        variable <- outcome_variables[[label]]
        
        d <- dat %>%
          filter(!is.na(group), !is.na(.data[[variable]]))
        
        d %>%
          group_by(group) %>%
          summarise(
            Total = n(),
            Events = sum(.data[[variable]] == 1),
            Percentage = mean(.data[[variable]] == 1) * 100,
            .groups = "drop"
          ) %>%
          mutate(Outcome = label)
        
      })
    )
    
    plot_data$group <- factor(
      plot_data$group,
      levels = c("Placebo", "Digoxin")
    )
    
    plot_ly(
      data = plot_data,
      x = ~Outcome,
      y = ~Percentage,
      color = ~group,
      type = "bar",
      colors = treatment_colours,
      text = ~paste0(
        round(Percentage, 1),
        "%<br>",
        Events,
        " / ",
        Total,
        " patients"
      ),
      textposition = "outside",
      hovertemplate = paste(
        "Outcome: %{x}",
        "<br>Percentage: %{y:.1f}%",
        "<br>%{text}",
        "<extra>%{fullData.name}</extra>"
      )
    ) %>%
      layout(
        xaxis = list(title = ""),
        yaxis = list(
          title = "Patients with outcome (%)",
          rangemode = "tozero"
        ),
        barmode = "group",
        legend = list(orientation = "h", y = -0.2)
      )
  }
  
  
  output$expert_outcome_plot <- renderPlotly({
    
    make_outcome_plot(
      expert_data(),
      names(outcome_variables)
    ) %>%
      layout(title = "Treatment outcomes by group")
    
  })
  
  
  output$expert_outcome_detail <- renderPlotly({
    
    make_outcome_plot(
      expert_data(),
      names(outcome_variables)
    ) %>%
      layout(title = "Comparison of recorded clinical outcomes")
    
  })
  
  
  # ----------------------------------------------------------
  # STATISTICAL TESTS
  # ----------------------------------------------------------
  
  output$expert_tests_table <- renderTable({
    
    dat <- expert_data()
    
    chi_row <- function(variable, label) {
      
      d <- dat[
        !is.na(dat[[variable]]) & !is.na(dat$group),
        ,
        drop = FALSE
      ]
      
      tab <- table(d$group, d[[variable]])
      
      if (nrow(tab) < 2 || ncol(tab) < 2) {
        
        return(
          data.frame(
            Test = label,
            Statistic = NA,
            df = NA,
            `p-value` = NA,
            Interpretation = "Insufficient outcome categories",
            check.names = FALSE
          )
        )
      }
      
      test <- suppressWarnings(chisq.test(tab))
      
      data.frame(
        Test = label,
        Statistic = round(unname(test$statistic), 3),
        df = unname(test$parameter),
        `p-value` = signif(test$p.value, 4),
        Interpretation = ifelse(
          test$p.value < 0.05,
          "Evidence of an association (p < 0.05)",
          "No statistically significant association (p ≥ 0.05)"
        ),
        check.names = FALSE
      )
    }
    
    
    t_row <- function(variable, label) {
      
      d <- dat[
        !is.na(dat[[variable]]) & !is.na(dat$group),
        ,
        drop = FALSE
      ]
      
      test <- tryCatch(
        t.test(d[[variable]] ~ d$group),
        error = function(e) NULL
      )
      
      if (is.null(test)) {
        
        return(
          data.frame(
            Test = label,
            Statistic = NA,
            df = NA,
            `p-value` = NA,
            Interpretation = "Test could not be calculated",
            check.names = FALSE
          )
        )
      }
      
      data.frame(
        Test = label,
        Statistic = round(unname(test$statistic), 3),
        df = round(unname(test$parameter), 2),
        `p-value` = signif(test$p.value, 4),
        Interpretation = ifelse(
          test$p.value < 0.05,
          "Evidence of a difference (p < 0.05)",
          "No statistically significant difference (p ≥ 0.05)"
        ),
        check.names = FALSE
      )
    }
    
    
    bind_rows(
      chi_row("HOSP", "Chi-square: treatment vs hospitalisation"),
      chi_row("DEATH", "Chi-square: treatment vs mortality"),
      t_row("AGE", "Welch t-test: age"),
      t_row("BMI", "Welch t-test: BMI")
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # ----------------------------------------------------------
  # P-VALUE PLOT
  # ----------------------------------------------------------
  
  output$expert_pvalue_plot <- renderPlot({
    
    dat <- expert_data()
    
    safe_chisq <- function(variable) {
      
      d <- dat %>%
        filter(!is.na(group), !is.na(.data[[variable]]))
      
      tab <- table(d$group, d[[variable]])
      
      if (nrow(tab) < 2 || ncol(tab) < 2) {
        return(NA_real_)
      }
      
      tryCatch(
        suppressWarnings(chisq.test(tab)$p.value),
        error = function(e) NA_real_
      )
    }
    
    safe_ttest <- function(variable) {
      
      d <- dat %>%
        filter(!is.na(group), !is.na(.data[[variable]]))
      
      tryCatch(
        t.test(
          d[[variable]] ~ d$group
        )$p.value,
        error = function(e) NA_real_
      )
    }
    
    test_results <- data.frame(
      Test = c(
        "Mortality",
        "Hospitalisation",
        "Age difference",
        "BMI difference"
      ),
      
      P_value = c(
        safe_chisq("DEATH"),
        safe_chisq("HOSP"),
        safe_ttest("AGE"),
        safe_ttest("BMI")
      )
    ) %>%
      filter(is.finite(P_value)) %>%
      mutate(
        Significance = ifelse(
          P_value < 0.05,
          "Significant",
          "Not significant"
        )
      )
    
    validate(
      need(
        nrow(test_results) > 0,
        "No valid statistical tests could be calculated."
      )
    )
    
    ggplot(
      test_results,
      aes(
        x = P_value,
        y = reorder(Test, P_value),
        colour = Significance
      )
    ) +
      
      geom_vline(
        xintercept = 0.05,
        linetype = "dashed",
        colour = "#b34b4b",
        linewidth = 1
      ) +
      
      geom_segment(
        aes(
          x = 0,
          xend = P_value,
          yend = reorder(Test, P_value)
        ),
        colour = "#c8d1df",
        linewidth = 1
      ) +
      
      geom_point(size = 4) +
      
      geom_text(
        aes(
          label = paste0(
            "p = ",
            format.pval(P_value, digits = 3, eps = 0.001)
          )
        ),
        nudge_x = 0.025,
        size = 3
      ) +
      
      scale_colour_manual(
        values = c(
          "Significant" = "#247a66",
          "Not significant" = "#315c9b"
        )
      ) +
      
      scale_x_continuous(
        limits = c(0, 1),
        breaks = seq(0, 1, 0.2)
      ) +
      
      labs(
        title = "Statistical evidence",
        subtitle = "Dashed line indicates p = 0.05",
        x = "P-value",
        y = NULL,
        colour = NULL
      ) +
      
      theme_ipsum() +
      
      theme(
        legend.position = "bottom",
        panel.grid.minor = element_blank()
      )
    
  })
  
  
  # ----------------------------------------------------------
  # SUBGROUP ANALYSIS: AGE
  # ----------------------------------------------------------
  
  output$expert_subgroup_age <- renderPlotly({
    
    dat <- expert_data() %>%
      filter(
        !is.na(age_group),
        !is.na(group),
        !is.na(DWHF)
      )
    
    subgroup_data <- dat %>%
      group_by(age_group, group) %>%
      summarise(
        Patients = n(),
        Events = sum(DWHF == 1),
        Percentage = mean(DWHF == 1) * 100,
        .groups = "drop"
      )
    
    plot_ly(
      data = subgroup_data,
      x = ~age_group,
      y = ~Percentage,
      color = ~group,
      type = "bar",
      colors = treatment_colours,
      text = ~paste0(
        round(Percentage, 1),
        "% (",
        Events,
        "/",
        Patients,
        ")"
      ),
      textposition = "outside",
      hovertemplate = paste(
        "Age group: %{x}",
        "<br>Percentage: %{y:.1f}%",
        "<br>%{text}",
        "<extra>%{fullData.name}</extra>"
      )
    ) %>%
      layout(
        title = "Death or worsening heart failure by age",
        xaxis = list(title = "Age group"),
        yaxis = list(title = "Patients with outcome (%)"),
        barmode = "group"
      )
    
  })
  
  
  # ----------------------------------------------------------
  # SUBGROUP ANALYSIS: DIABETES
  # ----------------------------------------------------------
  
  output$expert_subgroup_diabetes <- renderPlotly({
    
    dat <- expert_data() %>%
      filter(
        !is.na(diabetes),
        !is.na(group),
        !is.na(DWHF)
      )
    
    subgroup_data <- dat %>%
      group_by(diabetes, group) %>%
      summarise(
        Patients = n(),
        Events = sum(DWHF == 1),
        Percentage = mean(DWHF == 1) * 100,
        .groups = "drop"
      )
    
    plot_ly(
      data = subgroup_data,
      x = ~diabetes,
      y = ~Percentage,
      color = ~group,
      type = "bar",
      colors = treatment_colours,
      text = ~paste0(
        round(Percentage, 1),
        "% (",
        Events,
        "/",
        Patients,
        ")"
      ),
      textposition = "outside",
      hovertemplate = paste(
        "Diabetes: %{x}",
        "<br>Percentage: %{y:.1f}%",
        "<br>%{text}",
        "<extra>%{fullData.name}</extra>"
      )
    ) %>%
      layout(
        title = "Death or worsening heart failure by diabetes",
        xaxis = list(title = "Diabetes status"),
        yaxis = list(title = "Patients with outcome (%)"),
        barmode = "group"
      )
    
  })
  
  
  # ----------------------------------------------------------
  # SAFETY OUTCOME COMPARISON
  # ----------------------------------------------------------
  
  output$expert_safety_plot <- renderPlotly({
    
    dat <- expert_data()
    
    safety_variables <- c(
      "Mortality" = "DEATH",
      "Hospitalisation" = "HOSP",
      "Worsening heart failure" = "DWHF"
    )
    
    safety_data <- bind_rows(
      lapply(names(safety_variables), function(label) {
        
        variable <- safety_variables[[label]]
        
        dat %>%
          filter(!is.na(group), !is.na(.data[[variable]])) %>%
          group_by(group) %>%
          summarise(
            Patients = n(),
            Events = sum(.data[[variable]] == 1),
            Percentage = mean(.data[[variable]] == 1) * 100,
            .groups = "drop"
          ) %>%
          mutate(Outcome = label)
        
      })
    )
    
    plot_ly(
      data = safety_data,
      x = ~Outcome,
      y = ~Percentage,
      color = ~group,
      type = "bar",
      colors = treatment_colours,
      text = ~paste0(
        round(Percentage, 1),
        "% (",
        Events,
        "/",
        Patients,
        ")"
      ),
      textposition = "outside"
    ) %>%
      layout(
        title = "Recorded clinical outcomes by treatment group",
        xaxis = list(title = ""),
        yaxis = list(title = "Patients with outcome (%)"),
        barmode = "group"
      )
    
  })
  
  
  # ----------------------------------------------------------
  # DATA COMPLETENESS
  # ----------------------------------------------------------
  
  output$expert_complete_records <- renderText({
    
    dat <- expert_data()
    
    n_complete <- sum(complete.cases(dat))
    
    paste0(
      format(n_complete, big.mark = ","),
      " of ",
      format(nrow(dat), big.mark = ","),
      " records are complete across all variables (",
      round(100 * n_complete / nrow(dat), 1),
      "%)."
    )
    
  })
  
  
  output$expert_missing_table <- renderTable({
    
    dat <- expert_data()
    
    data.frame(
      Variable = names(dat),
      `Missing values` = colSums(is.na(dat)),
      `Missing (%)` = round(
        colMeans(is.na(dat)) * 100,
        2
      ),
      check.names = FALSE
    ) %>%
      arrange(desc(`Missing values`))
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  output$expert_missing_plot <- renderPlotly({
    
    dat <- expert_data()
    
    missing_plot_data <- data.frame(
      Variable = names(dat),
      Missing = colSums(is.na(dat)),
      Missing_Percentage = colMeans(is.na(dat)) * 100
    ) %>%
      filter(Missing > 0) %>%
      arrange(Missing_Percentage)
    
    if (nrow(missing_plot_data) == 0) {
      
      return(
        plot_ly() %>%
          layout(
            title = "No missing values found",
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE)
          )
      )
    }
    
    missing_plot_data$Variable <- factor(
      missing_plot_data$Variable,
      levels = missing_plot_data$Variable
    )
    
    missing_frames <- bind_rows(
      lapply(seq_len(nrow(missing_plot_data)), function(i) {
        
        missing_plot_data[1:i, ] %>%
          mutate(Frame = paste("Variables:", i))
        
      })
    )
    
    plot_ly(
      data = missing_frames,
      x = ~Missing_Percentage,
      y = ~Variable,
      frame = ~Frame,
      type = "bar",
      orientation = "h",
      marker = list(color = "#6e03ab"),
      text = ~paste0(round(Missing_Percentage, 1), "%"),
      textposition = "outside",
      hovertemplate = paste(
        "Variable: %{y}",
        "<br>Missing: %{x:.2f}%",
        "<extra></extra>"
      )
    ) %>%
      layout(
        title = "Missing values by variable",
        xaxis = list(title = "Missing values (%)"),
        yaxis = list(title = "Variable"),
        margin = list(l = 110, r = 50),
        showlegend = FALSE
      ) %>%
      animation_opts(
        frame = 800,
        transition = 400,
        redraw = TRUE
      ) %>%
      animation_slider(
        currentvalue = list(prefix = "Showing ")
      ) %>%
      animation_button(
        x = 1,
        xanchor = "right",
        y = 0,
        yanchor = "top"
      )
    
  })
  
  
  # ----------------------------------------------------------
  # SURVIVAL DATA READINESS CHECK
  # ----------------------------------------------------------
  
  output$expert_survival_check <- renderTable({
    
    dat <- expert_data()
    
    vars <- c(
      "DEATH",
      "DEATHDAY",
      "DWHF",
      "DWHFDAYS"
    )
    
    meanings <- c(
      "Confirm 0/1 event coding",
      "Confirm follow-up time for censored participants",
      "Confirm composite event definition",
      "Confirm follow-up time for all participants"
    )
    
    data.frame(
      Variable = vars,
      Available = vars %in% names(dat),
      
      Non_missing = vapply(
        vars,
        function(v) {
          if (v %in% names(dat)) {
            sum(!is.na(dat[[v]]))
          } else {
            NA_integer_
          }
        },
        integer(1)
      ),
      
      Meaning_to_confirm = meanings,
      check.names = FALSE
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # ----------------------------------------------------------
  # FOLLOW-UP TIME SUMMARY
  # ----------------------------------------------------------
  
  output$expert_followup_table <- renderTable({
    
    dat <- expert_data()
    
    time_variables <- intersect(
      c("DEATHDAY", "DWHFDAYS"),
      names(dat)
    )
    
    bind_rows(
      lapply(time_variables, function(variable) {
        
        x <- dat[[variable]]
        
        data.frame(
          Variable = variable,
          Non_missing = sum(!is.na(x)),
          Missing = sum(is.na(x)),
          Minimum = if (all(is.na(x))) NA else min(x, na.rm = TRUE),
          Median = if (all(is.na(x))) NA else median(x, na.rm = TRUE),
          Maximum = if (all(is.na(x))) NA else max(x, na.rm = TRUE)
        )
        
      })
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
}


# 5. RUN APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
