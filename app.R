
# ============================================================
# DIG TRIAL EXPLORER
# Complete Shiny application
# Standard mode + six-section Expert dashboard
# Expert-only filter sidebar
# ============================================================


# 1. PACKAGES
# ============================================================

required_packages <- c(
  "shiny", "shinyWidgets", "bslib", "ggplot2", "dplyr",
  "tidyr", "bsicons", "plotly", "hrbrthemes"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages)) {
  stop(
    "Install these packages before running the app: ",
    paste(missing_packages, collapse = ", ")
  )
}

invisible(lapply(required_packages, library, character.only = TRUE))


# 2. LOAD DATA
# ============================================================

if (file.exists("Data/DIG_clean.rds")) {
  
  dig <- readRDS("Data/DIG_clean.rds")
  
} else if (file.exists("Data/DIG-1.csv")) {
  
  dig <- read.csv("Data/DIG-1.csv", stringsAsFactors = FALSE)
  
} else {
  
  stop("DIG dataset not found. Put DIG_clean.rds or DIG-1.csv in the Data folder.")
  
}


required_variables <- c(
  "TRTMT", "AGE", "BMI", "SEX", "RACE", "DIABETES",
  "HYPERTEN", "DEATH", "HOSP", "DWHF", "DEATHDAY",
  "DWHFDAYS", "HEARTRTE", "PREVMI", "ANGINA", "SYSBP", "DIABP"
)

missing_variables <- setdiff(required_variables, names(dig))

if (length(missing_variables)) {
  stop("The dataset is missing: ", paste(missing_variables, collapse = ", "))
}


dig <- dig |>
  mutate(
    group = factor(
      TRTMT,
      levels = c(0, 1),
      labels = c("Placebo", "Digoxin")
    ),
    
    age_group = cut(
      AGE,
      breaks = c(-Inf, 60, 70, Inf),
      labels = c("Under 60", "60–69", "70 and over"),
      right = FALSE
    ),
    
    diabetes = factor(
      DIABETES,
      levels = c(0, 1),
      labels = c("No diabetes", "Diabetes")
    )
  )


# Original filter limits
age_min <- floor(min(dig$AGE, na.rm = TRUE))
age_max <- ceiling(max(dig$AGE, na.rm = TRUE))


# Treatment colours
treatment_colours <- c(
  Placebo = "#bd82ef",
  Digoxin = "#35bdf2"
)

standard_colours <- c(
  Placebo = "#6e03ab",
  Digoxin = "#0ac219"
)


# Helper functions
safe_percent <- function(x) {
  
  if (!length(x) || all(is.na(x))) {
    return(NA_real_)
  }
  
  mean(x == 1, na.rm = TRUE) * 100
}


fmt_pct <- function(x, digits = 1) {
  
  ifelse(
    is.finite(x),
    paste0(round(x, digits), "%"),
    "Not available"
  )
  
}


dark_plot_theme <- function() {
  
  theme_minimal(base_size = 12) +
    
    theme(
      plot.background = element_rect(fill = "#121e38", colour = NA),
      panel.background = element_rect(fill = "#121e38", colour = NA),
      panel.grid.major = element_line(colour = "#263757"),
      panel.grid.minor = element_blank(),
      
      axis.text = element_text(colour = "#aab8d0"),
      axis.title = element_text(colour = "#dce5f5"),
      
      plot.title = element_text(
        colour = "#e5eaf5",
        face = "bold"
      ),
      
      plot.subtitle = element_text(colour = "#aab8d0"),
      
      legend.background = element_rect(
        fill = "#121e38",
        colour = NA
      ),
      
      legend.text = element_text(colour = "#dce5f5"),
      legend.title = element_text(colour = "#dce5f5")
    )
  
}


plotly_dark_layout <- function(p) {
  
  p |> layout(
    paper_bgcolor = "#121e38",
    plot_bgcolor = "#121e38",
    font = list(color = "#dce5f5"),
    
    xaxis = list(
      gridcolor = "#263757",
      zerolinecolor = "#52617a"
    ),
    
    yaxis = list(
      gridcolor = "#263757",
      zerolinecolor = "#52617a"
    ),
    
    legend = list(font = list(color = "#dce5f5"))
  )
  
}


outcome_variables <- c(
  "Mortality" = "DEATH",
  "Hospitalisation" = "HOSP",
  "Death or worsening heart failure" = "DWHF"
)



# 3. USER INTERFACE
# ============================================================

ui <- page_navbar(
  
  id = "main_nav",
  
  title = "DIG Trial Explorer",
  
  header = tags$head(
    
    tags$style(HTML("

      :root {
        --navy: #0b1224;
        --sidebar: #070e1d;
        --panel: #121e38;
        --border: #263757;
        --cyan: #35bdf2;
        --purple: #bd82ef;
        --text: #e5eaf5;
        --muted: #aab8d0;
      }

      body {
        background: #f4f7fb;
        color: #253247;
      }

      .navbar {
        box-shadow: 0 2px 12px rgba(30,55,90,.08);
      }

      .navbar-brand {
        font-weight: 800;
        letter-spacing: .4px;
      }

      .navbar-nav {
        gap: 5px;
      }

      .overview-wrap {
        max-width: 1150px;
        margin: auto;
        padding: 22px 24px 35px;
      }

      .overview-wrap h1 {
        font-weight: 800;
      }

      .overview-banner {
        width:100%;
        max-height:430px;
        object-fit:cover;
        border-radius:16px;
      }

      .expert-dashboard {
        max-width: 1600px;
        margin: 0 auto;
        padding: 25px;
        background: var(--navy);
        color: var(--text);
        border-radius: 18px;
      }

      .dashboard-header {
        padding: 8px 4px 22px;
      }

      .dashboard-header h2 {
        color:var(--text);
        font-size:27px;
        font-weight:800;
        margin:0 0 7px;
      }

      .dashboard-header p {
        color:var(--muted);
        font-size:14px;
      }

      .dashboard-kpi {
        background:var(--panel);
        border:1px solid var(--border);
        border-radius:16px;
        padding:18px;
        min-height:135px;
        margin-bottom:18px;
      }

      .dashboard-kpi h6 {
        color:var(--muted);
        font-size:12px;
        margin-top:10px;
      }

      .dashboard-kpi h3 {
        color:var(--text);
        font-weight:800;
        font-size:23px;
        margin-top:5px;
      }

      .kpi-icon {
        color:var(--cyan);
        font-size:22px;
      }

      .dashboard-panel {
        background:var(--panel);
        border:1px solid var(--border);
        border-radius:16px;
        padding:20px;
        margin-bottom:20px;
        min-height:90px;
        overflow-x:auto;
      }

      .dashboard-panel h4 {
        color:var(--text);
        font-size:16px;
        font-weight:750;
        margin:0 0 13px;
      }

      .dashboard-panel p,
      .small-note {
        color:var(--muted);
        font-size:12px;
        line-height:1.6;
      }

      .dashboard-panel table {
        width:100%;
        color:var(--text);
        font-size:12px;
      }

      .dashboard-panel .table {
        --bs-table-bg: transparent;
        --bs-table-color: var(--text);
        --bs-table-border-color: var(--border);
        margin-bottom:0;
      }

      .dashboard-panel .table-striped>tbody>tr:nth-of-type(odd)>* {
        --bs-table-bg-type: rgba(255,255,255,.035);
        color:var(--text);
      }

      .chart-explanation {
        background:#172746;
        border-left:3px solid var(--cyan);
        border-radius:8px;
        padding:11px 13px;
        margin-top:12px;
        color:var(--muted);
        font-size:12px;
        line-height:1.6;
      }

      .expert-dashboard .form-control,
      .expert-dashboard .form-select {
        background:var(--panel);
        color:var(--text);
        border-color:var(--border);
      }

      .nav-pills .nav-link.active {
        background:#172746;
        border-left:3px solid var(--cyan);
      }

      /* EXPERT FILTER SIDEBAR */

      .bslib-sidebar-layout > .sidebar {
        background:#070e1d;
        color:#e5eaf5;
        border-right:1px solid #263757;
      }

      .bslib-sidebar-layout > .sidebar h4,
      .bslib-sidebar-layout > .sidebar label {
        color:#e5eaf5;
      }

      .bslib-sidebar-layout > .sidebar .form-control,
      .bslib-sidebar-layout > .sidebar .form-select {
        background:#121e38;
        color:#e5eaf5;
        border-color:#263757;
      }

      .bslib-sidebar-layout > .sidebar .shiny-input-container {
        margin-bottom:18px;
      }

      .filter-heading {
        color:#35bdf2;
        font-weight:800;
        font-size:17px;
        margin-bottom:20px;
      }

      .filter-description {
        color:#aab8d0;
        font-size:12px;
        line-height:1.6;
        margin-bottom:20px;
      }

      @media(max-width:768px) {
        .expert-dashboard {
          padding:12px;
        }

        .dashboard-panel {
          padding:14px;
        }
      }

    "))
    
  ),
  
  
  # ----------------------------------------------------------
  # STANDARD MODE: OVERVIEW
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Overview",
    
    div(
      class = "overview-wrap",
      
      div(
        style = "text-align:center;padding:35px 0 22px;",
        
        h1("Digoxin: an old medicine, a fair test"),
        
        p(
          "See who took part, what changed, and who benefited most.",
          style = "color:#6b7280;font-size:18px;"
        )
        
      ),
      
      hr(
        style = paste0(
          "height:9px;border:0;border-radius:8px;",
          "background:linear-gradient(to right,#0b5cbf,rgba(11,92,191,0));"
        )
      ),
      
      layout_columns(
        
        col_widths = c(6, 6),
        gap = "30px",
        
        if (file.exists("www/banner.png")) {
          
          tags$img(
            src = "banner.png",
            class = "overview-banner"
          )
          
        } else {
          
          div(
            style = paste0(
              "min-height:260px;border-radius:16px;",
              "background:linear-gradient(135deg,#dce8f8,#f5f8fc);",
              "display:flex;align-items:center;justify-content:center;",
              "color:#315c9b;"
            ),
            
            bs_icon("heart-pulse", size = "5em")
          )
          
        },
        
        layout_column_wrap(
          
          width = 1,
          gap = "18px",
          
          value_box(
            "Patients in the trial",
            textOutput("standard_total", inline = TRUE),
            showcase = bs_icon("people"),
            theme = "primary"
          ),
          
          value_box(
            "Heart failure hospital stays",
            "Explore the trial results",
            showcase = bs_icon("hospital"),
            theme = "primary"
          ),
          
          value_box(
            "Treatment comparison",
            "Placebo vs Digoxin",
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
    
    "Patients",
    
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
    
    "Did it help?",
    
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
    
    "Who benefited?",
    
    selectInput(
      "benefit_chart",
      "What would you like to see?",
      choices = c("By age", "By diabetes")
    ),
    
    plotOutput("benefit_plot", height = "500px")
    
  ),
  
  
  
  # ==========================================================
  # EXPERT DASHBOARD
  # ==========================================================
  
  
  # EXPERT OVERVIEW
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Expert Overview",
    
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
        
        lapply(
          
          list(
            c("people", "Total patients", "kpi_patients"),
            c("hospital", "Hospitalisations", "kpi_hospitalisations"),
            c("heart-pulse", "Overall mortality", "kpi_mortality"),
            c("clipboard-check", "Complete records", "kpi_complete")
          ),
          
          function(x) {
            
            column(
              3,
              
              div(
                class = "dashboard-kpi",
                
                div(
                  class = "kpi-icon",
                  bs_icon(x[1])
                ),
                
                h6(x[2]),
                
                h3(
                  textOutput(x[3], inline = TRUE)
                )
                
              )
              
            )
            
          }
          
        )
        
      ),
      
      div(
        class = "dashboard-panel",
        
        h4("Treatment outcomes"),
        
        p(
          "Observed outcome percentages in the Placebo and Digoxin groups."
        ),
        
        plotlyOutput(
          "expert_outcome_plot",
          height = "370px"
        ),
        
        div(
          class = "chart-explanation",
          "Lower percentages indicate fewer recorded events. These are unadjusted group comparisons."
        )
        
      ),
      
      fluidRow(
        
        column(
          6,
          
          div(
            class = "dashboard-panel",
            
            h4("Treatment effect estimates"),
            
            tableOutput("expert_effect_overview")
            
          )
          
        ),
        
        column(
          6,
          
          div(
            class = "dashboard-panel",
            
            h4("Key statistical findings"),
            
            tableOutput("expert_tests_overview")
            
          )
          
        )
        
      )
      
    )
    
  ),
  
  
  
  # BASELINE
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Baseline",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        
        h2("Baseline characteristics"),
        
        p(
          "Explore demographic and clinical characteristics of trial participants."
        )
        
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
            
            plotlyOutput("expert_age_plot", height = "390px")
            
          )
          
        ),
        
        column(
          6,
          
          div(
            class = "dashboard-panel",
            
            h4("BMI distribution by age"),
            
            plotlyOutput("expert_bmi_plot", height = "390px")
            
          )
          
        )
        
      ),
      
      fluidRow(
        
        column(
          6,
          
          div(
            class = "dashboard-panel",
            
            h4("Patient demographic profile"),
            
            plotlyOutput("expert_demographic_plot", height = "390px")
            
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
  
  
  
  # OUTCOMES
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Outcomes",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        
        h2("Treatment outcomes"),
        
        p(
          "Compare clinical outcomes and assess evidence for differences between groups."
        )
        
      ),
      
      div(
        class = "dashboard-panel",
        
        h4("Outcome percentages"),
        
        plotlyOutput("expert_outcome_detail", height = "390px")
        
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
          
          "Risk difference is Digoxin risk minus Placebo risk. Relative risk is the event risk in Digoxin divided by the event risk in Placebo."
          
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
  
  
  
  # SURVIVAL
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Survival",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        
        h2("Survival analysis"),
        
        p(
          "Check event and follow-up information before conducting survival analysis."
        )
        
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
        
        "These checks do not constitute a Kaplan–Meier analysis. Follow-up time for censored participants and event coding must be verified before survival estimates or a Cox model are produced."
        
      )
      
    )
    
  ),
  
  
  
  # SUBGROUPS
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Subgroups",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        
        h2("Subgroup analysis"),
        
        p(
          "Explore observed outcomes across age and diabetes groups."
        )
        
      ),
      
      div(
        class = "dashboard-panel",
        
        h4("Outcome by age group"),
        
        plotlyOutput("expert_subgroup_age", height = "390px")
        
      ),
      
      div(
        class = "dashboard-panel",
        
        h4("Outcome by diabetes status"),
        
        plotlyOutput("expert_subgroup_diabetes", height = "390px")
        
      ),
      
      div(
        class = "chart-explanation",
        
        "These charts describe observed subgroup percentages. They do not establish that treatment effects differ between subgroups; a formal treatment-by-subgroup interaction analysis is required."
        
      )
      
    )
    
  ),
  
  
  
  # SAFETY
  # ----------------------------------------------------------
  
  nav_panel(
    
    "Safety",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        
        h2("Safety and data quality"),
        
        p(
          "Review recorded clinical events and assess missing information."
        )
        
      ),
      
      div(
        class = "dashboard-panel",
        
        h4("Recorded clinical outcome comparison"),
        
        plotlyOutput("expert_safety_plot", height = "390px")
        
      ),
      
      fluidRow(
        
        column(
          6,
          
          div(
            class = "dashboard-panel",
            
            h4("Data completeness"),
            
            h5(textOutput("expert_complete_records")),
            
            plotlyOutput("expert_missing_plot", height = "400px")
            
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
  
  
  
  # EXPERT MODE SWITCH
  # ----------------------------------------------------------
  
  nav_item(
    
    div(
      style = "display:flex;align-items:center;padding:8px 16px;",
      
      input_switch(
        "expert_mode",
        "Expert",
        value = FALSE,
        width = "auto"
      )
      
    )
    
  ),
  
  
  
  # EXPERT-ONLY FILTER SIDEBAR
  # ----------------------------------------------------------
  
  sidebar = sidebar(
    
    id = "expert_filters",
    
    title = "Expert Filters",
    
    width = 270,
    
    open = "closed",
    
    conditionalPanel(
      
      condition = "input.expert_mode === true",
      
      div(
        class = "filter-heading",
        bs_icon("sliders", size = "1.2em"),
        " Patient filters"
      ),
      
      div(
        class = "filter-description",
        "Use these filters to refine the Expert dashboard analyses."
      ),
      
      checkboxGroupInput(
        
        "sex",
        
        "Sex",
        
        choices = c(
          "Male" = "1",
          "Female" = "2"
        ),
        
        selected = c("1", "2")
        
      ),
      
      hr(),
      
      checkboxGroupInput(
        
        "race",
        
        "Race",
        
        choices = c(
          "White" = "1",
          "Non-white" = "2"
        ),
        
        selected = c("1", "2")
        
      ),
      
      hr(),
      
      sliderInput(
        
        "age",
        
        "Age range",
        
        min = age_min,
        
        max = age_max,
        
        value = c(age_min, age_max)
        
      ),
      
      actionButton(
        
        "reset_filters",
        
        "Reset filters",
        
        icon = icon("rotate-left"),
        
        class = "btn-primary",
        
        width = "100%"
        
      ),
      
      hr(),
      
      p(
        "All six Expert dashboard sections respond to these filters.",
        class = "filter-description"
      )
      
    )
    
  ),
  
  
  
  # THEME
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
  )
  
)



# 4. SERVER
# ============================================================

server <- function(input, output, session) {
  
  
  # ----------------------------------------------------------
  # NAVIGATION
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
    
    hide_tabs <- if (expert) standard_tabs else expert_tabs
    
    show_tabs <- if (expert) expert_tabs else standard_tabs
    
    
    for (tab in hide_tabs) {
      bslib::nav_hide("main_nav", target = tab)
    }
    
    for (tab in show_tabs) {
      bslib::nav_show("main_nav", target = tab)
    }
    
    
    bslib::nav_select(
      "main_nav",
      selected = if (expert) "Expert Overview" else "Overview"
    )
    
    
    # Show sidebar only in Expert mode
    bslib::toggle_sidebar(
      id = "expert_filters",
      open = expert,
      session = session
    )
    
  }
  
  
  # Start in Standard mode
  session$onFlushed(
    
    function() {
      
      update_navigation(FALSE)
      
    },
    
    once = TRUE
    
  )
  
  
  # Switch between Standard and Expert modes
  observeEvent(
    
    input$expert_mode,
    
    {
      
      update_navigation(
        isTRUE(input$expert_mode)
      )
      
    },
    
    ignoreInit = TRUE
    
  )
  
  
  
  # ----------------------------------------------------------
  # STANDARD MODE DATA
  # Standard mode always uses the complete dataset
  # ----------------------------------------------------------
  
  standard_data <- reactive({
    
    dig
    
  })
  
  
  output$standard_total <- renderText({
    
    format(
      nrow(standard_data()),
      big.mark = ","
    )
    
  })
  
  
  
  # ----------------------------------------------------------
  # EXPERT MODE FILTERED DATA
  # Filters apply only to Expert mode
  # ----------------------------------------------------------
  
  expert_data <- reactive({
    
    d <- dig
    
    
    # Sex filter
    if (!is.null(input$sex) && length(input$sex) > 0) {
      
      d <- d |>
        filter(SEX %in% as.numeric(input$sex))
      
    } else {
      
      return(d[0, ])
      
    }
    
    
    # Race filter
    if (!is.null(input$race) && length(input$race) > 0) {
      
      d <- d |>
        filter(RACE %in% as.numeric(input$race))
      
    } else {
      
      return(d[0, ])
      
    }
    
    
    # Age filter
    if (!is.null(input$age)) {
      
      d <- d |>
        filter(
          AGE >= input$age[1],
          AGE <= input$age[2]
        )
      
    }
    
    
    d
    
  })
  
  
  
  # ----------------------------------------------------------
  # RESET EXPERT FILTERS
  # ----------------------------------------------------------
  
  observeEvent(
    
    input$reset_filters,
    
    {
      
      updateCheckboxGroupInput(
        session,
        "sex",
        selected = c("1", "2")
      )
      
      
      updateCheckboxGroupInput(
        session,
        "race",
        selected = c("1", "2")
      )
      
      
      updateSliderInput(
        session,
        "age",
        value = c(age_min, age_max)
      )
      
    }
    
  )
  
  
  
  # ==========================================================
  # STANDARD MODE: PATIENTS
  # ==========================================================
  
  output$age_plot <- renderPlot({
    
    d <- standard_data()
    
    req(input$patient_chart)
    
    
    if (input$patient_chart == "Age") {
      
      p <- ggplot(d, aes(AGE, fill = group)) +
        
        geom_histogram(
          binwidth = 5,
          alpha = .65,
          position = "identity",
          colour = "white",
          na.rm = TRUE
        ) +
        
        coord_cartesian(xlim = c(20, 95)) +
        
        labs(
          title = "How old were the patients?",
          x = "Age (years)",
          y = "Number of patients",
          fill = NULL
        )
      
      
    } else if (input$patient_chart == "BMI") {
      
      p <- ggplot(d, aes(BMI, fill = group)) +
        
        geom_histogram(
          binwidth = 2,
          alpha = .65,
          position = "identity",
          colour = "white",
          na.rm = TRUE
        ) +
        
        coord_cartesian(xlim = c(10, 60)) +
        
        labs(
          title = "Body mass index",
          x = "BMI (kg/m²)",
          y = "Number of patients",
          fill = NULL
        )
      
      
    } else if (input$patient_chart == "Heart rate") {
      
      p <- ggplot(d, aes(HEARTRTE, fill = group)) +
        
        geom_histogram(
          binwidth = 5,
          alpha = .65,
          position = "identity",
          colour = "white",
          na.rm = TRUE
        ) +
        
        labs(
          title = "Heart rate distribution",
          x = "Heart rate (beats/min)",
          y = "Number of patients",
          fill = NULL
        )
      
      
    } else if (input$patient_chart == "Blood pressure") {
      
      p <- ggplot(d) +
        
        geom_histogram(
          aes(SYSBP, fill = group),
          binwidth = 10,
          alpha = .55,
          position = "identity",
          na.rm = TRUE
        ) +
        
        labs(
          title = "Systolic blood pressure",
          x = "SYSBP (mmHg)",
          y = "Number of patients",
          fill = NULL
        )
      
      
    } else if (input$patient_chart == "Race") {
      
      p <- d |>
        
        mutate(
          race_label = factor(
            RACE,
            levels = c(1, 2),
            labels = c("White", "Non-white")
          )
        ) |>
        
        ggplot(aes(race_label, fill = group)) +
        
        geom_bar(
          position = "dodge",
          colour = "white"
        ) +
        
        coord_flip() +
        
        labs(
          title = "Ethnic background",
          x = NULL,
          y = "Number of patients",
          fill = NULL
        )
      
      
    } else {
      
      history <- d |>
        
        group_by(group) |>
        
        summarise(
          
          `Prior heart attack` = safe_percent(PREVMI),
          
          Angina = safe_percent(ANGINA),
          
          Diabetes = safe_percent(DIABETES),
          
          Hypertension = safe_percent(HYPERTEN),
          
          .groups = "drop"
          
        ) |>
        
        pivot_longer(
          -group,
          names_to = "condition",
          values_to = "percent"
        )
      
      
      p <- ggplot(
        history,
        aes(reorder(condition, percent), percent, fill = group)
      ) +
        
        geom_col(position = "dodge") +
        
        coord_flip() +
        
        labs(
          title = "Medical history",
          x = NULL,
          y = "Patients (%)",
          fill = NULL
        )
      
    }
    
    
    p +
      
      scale_fill_manual(values = standard_colours) +
      
      theme_ipsum() +
      
      theme(
        legend.position = "bottom"
      )
    
  })
  
  
  
  # ==========================================================
  # STANDARD MODE: DID IT HELP?
  # ==========================================================
  
  output$effect_plot <- renderPlot({
    
    d <- standard_data()
    
    req(input$effect_chart)
    
    
    if (input$effect_chart == "Over time") {
      
      summary <- d |>
        
        group_by(group) |>
        
        summarise(
          
          `Within 1 year` = mean(
            DWHF == 1 & DWHFDAYS <= 365,
            na.rm = TRUE
          ) * 100,
          
          `Within 2 years` = mean(
            DWHF == 1 & DWHFDAYS <= 730,
            na.rm = TRUE
          ) * 100,
          
          .groups = "drop"
          
        )
      
      
      subtitle <- paste(
        "Death or worsening heart failure recorded",
        "within the stated time"
      )
      
      
    } else {
      
      summary <- d |>
        
        group_by(group) |>
        
        summarise(
          
          Mortality = safe_percent(DEATH),
          
          `Death or worsening heart failure` = safe_percent(DWHF),
          
          .groups = "drop"
          
        )
      
      
      subtitle <- "Observed percentages in each treatment group"
      
    }
    
    
    long <- pivot_longer(
      summary,
      -group,
      names_to = "outcome",
      values_to = "percent"
    )
    
    
    ggplot(
      long,
      aes(outcome, percent, fill = group)
    ) +
      
      geom_col(
        position = position_dodge(.7),
        width = .6
      ) +
      
      geom_text(
        aes(label = fmt_pct(percent)),
        position = position_dodge(.7),
        vjust = -.45,
        size = 3.5
      ) +
      
      scale_fill_manual(values = standard_colours) +
      
      scale_y_continuous(
        limits = c(0, NA),
        expand = expansion(mult = c(0, .15))
      ) +
      
      theme_ipsum() +
      
      theme(
        legend.position = "bottom"
      ) +
      
      labs(
        title = "Did digoxin help?",
        subtitle = subtitle,
        x = NULL,
        y = "Patients (%)",
        fill = NULL
      )
    
  })
  
  
  
  # ==========================================================
  # STANDARD MODE: WHO BENEFITED?
  # ==========================================================
  
  output$benefit_plot <- renderPlot({
    
    d <- standard_data()
    
    req(input$benefit_chart)
    
    
    if (input$benefit_chart == "By age") {
      
      d <- d |>
        
        filter(!is.na(age_group)) |>
        
        group_by(age_group, group) |>
        
        summarise(
          percent = safe_percent(DWHF),
          .groups = "drop"
        )
      
      xvar <- "age_group"
      
      title <- "Death or worsening heart failure by age group"
      
      
    } else {
      
      d <- d |>
        
        filter(!is.na(diabetes)) |>
        
        group_by(diabetes, group) |>
        
        summarise(
          percent = safe_percent(DWHF),
          .groups = "drop"
        )
      
      xvar <- "diabetes"
      
      title <- "Death or worsening heart failure by diabetes status"
      
    }
    
    
    ggplot(
      d,
      aes(.data[[xvar]], percent, fill = group)
    ) +
      
      geom_col(
        position = position_dodge(.7),
        width = .6
      ) +
      
      geom_text(
        aes(label = fmt_pct(percent)),
        position = position_dodge(.7),
        vjust = -.45,
        size = 3.5
      ) +
      
      scale_fill_manual(values = standard_colours) +
      
      scale_y_continuous(
        limits = c(0, NA),
        expand = expansion(mult = c(0, .15))
      ) +
      
      theme_ipsum() +
      
      theme(
        legend.position = "bottom"
      ) +
      
      labs(
        title = title,
        x = NULL,
        y = "Patients (%)",
        fill = NULL
      )
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: KPIs
  # ==========================================================
  
  output$kpi_patients <- renderText({
    
    format(
      nrow(expert_data()),
      big.mark = ","
    )
    
  })
  
  
  output$kpi_hospitalisations <- renderText({
    
    d <- expert_data()
    
    n <- sum(d$HOSP == 1, na.rm = TRUE)
    
    den <- sum(!is.na(d$HOSP))
    
    if (den == 0) {
      return("Not available")
    }
    
    paste0(
      format(n, big.mark = ","),
      " (",
      round(100 * n / den, 1),
      "%)"
    )
    
  })
  
  
  output$kpi_mortality <- renderText({
    
    fmt_pct(
      safe_percent(expert_data()$DEATH)
    )
    
  })
  
  
  output$kpi_complete <- renderText({
    
    d <- expert_data()
    
    if (nrow(d) == 0) {
      return("Not available")
    }
    
    fmt_pct(
      mean(complete.cases(d)) * 100
    )
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: BASELINE TABLES
  # ==========================================================
  
  output$expert_characteristics <- renderTable({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    d |>
      
      group_by(group) |>
      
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
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    demo <- function(v, label, vals, labs) {
      
      z <- factor(
        d[[v]],
        levels = vals,
        labels = labs
      )
      
      as.data.frame(
        table(
          Treatment = d$group,
          Category = z,
          useNA = "ifany"
        )
      ) |>
        
        mutate(Variable = label) |>
        
        select(
          Variable,
          Treatment,
          Category,
          Patients = Freq
        )
      
    }
    
    
    bind_rows(
      
      demo(
        "SEX",
        "Sex",
        c(1, 2),
        c("Male", "Female")
      ),
      
      demo(
        "RACE",
        "Race",
        c(1, 2),
        c("White", "Non-white")
      ),
      
      demo(
        "DIABETES",
        "Diabetes",
        c(0, 1),
        c("No", "Yes")
      ),
      
      demo(
        "HYPERTEN",
        "Hypertension",
        c(0, 1),
        c("No", "Yes")
      )
      
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  # EXPERT AGE PLOT
  # ----------------------------------------------------------
  
  output$expert_age_plot <- renderPlotly({
    
    d <- expert_data() |>
      
      filter(
        !is.na(AGE),
        !is.na(group)
      ) |>
      
      mutate(
        Age_band = cut(
          AGE,
          breaks = seq(20, 100, 5),
          right = FALSE,
          include.lowest = TRUE
        )
      ) |>
      
      filter(!is.na(Age_band)) |>
      
      count(
        Age_band,
        group,
        name = "Patients"
      ) |>
      
      complete(
        Age_band,
        group,
        fill = list(Patients = 0)
      ) |>
      
      mutate(
        Plot_count = ifelse(
          group == "Placebo",
          -Patients,
          Patients
        )
      )
    
    
    p <- plot_ly(
      
      d,
      
      x = ~Plot_count,
      
      y = ~Age_band,
      
      color = ~group,
      
      type = "bar",
      
      orientation = "h",
      
      colors = treatment_colours,
      
      text = ~Patients,
      
      hovertemplate = paste0(
        "Age: %{y}<br>",
        "Patients: %{text}",
        "<extra>%{fullData.name}</extra>"
      )
      
    ) |>
      
      layout(
        
        title = "Age distribution by treatment group",
        
        xaxis = list(
          title = "Patients (Placebo shown to the left)"
        ),
        
        yaxis = list(
          title = "Age group",
          autorange = "reversed"
        ),
        
        barmode = "overlay",
        
        legend = list(
          orientation = "h",
          y = -0.2
        )
        
      )
    
    
    plotly_dark_layout(p)
    
  })
  
  
  
  # EXPERT BMI PLOT
  # ----------------------------------------------------------
  
  output$expert_bmi_plot <- renderPlotly({
    
    d <- expert_data() |>
      
      filter(
        !is.na(BMI),
        !is.na(AGE),
        !is.na(group)
      ) |>
      
      mutate(
        Age_band = cut(
          AGE,
          breaks = seq(20, 100, 10),
          right = FALSE,
          include.lowest = TRUE
        )
      )
    
    
    s <- d |>
      
      filter(!is.na(Age_band)) |>
      
      group_by(Age_band, group) |>
      
      summarise(
        Mean_BMI = mean(BMI, na.rm = TRUE),
        .groups = "drop"
      )
    
    
    p <- plot_ly(
      
      s,
      
      x = ~Age_band,
      
      y = ~Mean_BMI,
      
      color = ~group,
      
      type = "scatter",
      
      mode = "lines+markers",
      
      colors = treatment_colours,
      
      line = list(width = 3),
      
      marker = list(size = 8)
      
    ) |>
      
      layout(
        
        title = "Mean BMI across age groups",
        
        xaxis = list(title = "Age group"),
        
        yaxis = list(title = "Mean BMI (kg/m²)"),
        
        legend = list(
          orientation = "h",
          y = -0.2
        )
        
      )
    
    
    plotly_dark_layout(p)
    
  })
  
  
  
  # EXPERT DEMOGRAPHIC PLOT
  # ----------------------------------------------------------
  
  output$expert_demographic_plot <- renderPlotly({
    
    s <- expert_data() |>
      
      group_by(group) |>
      
      summarise(
        
        Male = mean(SEX == 1, na.rm = TRUE) * 100,
        
        White = mean(RACE == 1, na.rm = TRUE) * 100,
        
        Diabetes = mean(DIABETES == 1, na.rm = TRUE) * 100,
        
        Hypertension = mean(HYPERTEN == 1, na.rm = TRUE) * 100,
        
        .groups = "drop"
        
      ) |>
      
      pivot_longer(
        -group,
        names_to = "Characteristic",
        values_to = "Percentage"
      )
    
    
    p <- plot_ly(
      
      s,
      
      type = "scatterpolar",
      
      mode = "lines+markers",
      
      r = ~Percentage,
      
      theta = ~Characteristic,
      
      color = ~group,
      
      colors = treatment_colours,
      
      fill = "toself",
      
      line = list(width = 3)
      
    ) |>
      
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
    
    
    plotly_dark_layout(p)
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: OUTCOME SUMMARIES
  # ==========================================================
  
  output$expert_treatment_table <- renderTable({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    bind_rows(
      
      lapply(
        
        names(outcome_variables),
        
        function(label) {
          
          v <- outcome_variables[[label]]
          
          d |>
            
            filter(
              !is.na(group),
              !is.na(.data[[v]])
            ) |>
            
            group_by(group) |>
            
            summarise(
              
              Outcome = label,
              
              Patients = n(),
              
              Events = sum(.data[[v]] == 1),
              
              `Percentage (%)` = round(
                mean(.data[[v]] == 1) * 100,
                2
              ),
              
              .groups = "drop"
              
            )
          
        }
        
      )
      
    ) |>
      
      select(
        Outcome,
        Treatment = group,
        Patients,
        Events,
        `Percentage (%)`
      )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  # TREATMENT EFFECT ESTIMATES
  # ----------------------------------------------------------
  
  effect_summary <- function(d, label, variable) {
    
    z <- d |>
      
      filter(
        !is.na(group),
        !is.na(.data[[variable]])
      )
    
    
    n0 <- sum(z$group == "Placebo")
    
    n1 <- sum(z$group == "Digoxin")
    
    
    e0 <- sum(
      z$group == "Placebo" &
        z[[variable]] == 1
    )
    
    e1 <- sum(
      z$group == "Digoxin" &
        z[[variable]] == 1
    )
    
    
    p0 <- if (n0 > 0) e0 / n0 else NA_real_
    
    p1 <- if (n1 > 0) e1 / n1 else NA_real_
    
    
    ci_rd <- tryCatch(
      
      prop.test(
        c(e1, e0),
        c(n1, n0),
        correct = FALSE
      )$conf.int,
      
      error = function(e) {
        c(NA_real_, NA_real_)
      }
      
    )
    
    
    rr <- if (
      is.finite(p0) &&
      is.finite(p1) &&
      p0 > 0
    ) {
      p1 / p0
    } else {
      NA_real_
    }
    
    
    ci_rr <- if (
      e0 > 0 &&
      e1 > 0 &&
      n0 > e0 &&
      n1 > e1
    ) {
      
      se <- sqrt(
        1 / e1 - 1 / n1 +
          1 / e0 - 1 / n0
      )
      
      exp(
        log(rr) + c(-1, 1) * 1.96 * se
      )
      
    } else {
      
      c(NA_real_, NA_real_)
      
    }
    
    
    data.frame(
      
      Outcome = label,
      
      `Risk difference: Digoxin - Placebo (percentage points)` =
        
        if (
          is.finite(p0) &&
          is.finite(p1)
        ) {
          round(100 * (p1 - p0), 2)
        } else {
          NA
        },
      
      
      `95% CI for risk difference` =
        
        if (all(is.finite(ci_rd))) {
          
          paste0(
            round(100 * ci_rd[1], 2),
            " to ",
            round(100 * ci_rd[2], 2)
          )
          
        } else {
          
          "Not estimable"
          
        },
      
      
      `Relative risk` =
        
        if (is.finite(rr)) {
          round(rr, 3)
        } else {
          NA
        },
      
      
      `95% CI for relative risk` =
        
        if (all(is.finite(ci_rr))) {
          
          paste0(
            round(ci_rr[1], 3),
            " to ",
            round(ci_rr[2], 3)
          )
          
        } else {
          
          "Not estimable"
          
        },
      
      
      check.names = FALSE
      
    )
    
  }
  
  
  
  output$expert_effect_table <- renderTable({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    bind_rows(
      
      lapply(
        
        names(outcome_variables),
        
        function(label) {
          
          effect_summary(
            d,
            label,
            outcome_variables[[label]]
          )
          
        }
        
      )
      
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  output$expert_effect_overview <- renderTable({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    bind_rows(
      
      lapply(
        
        names(outcome_variables),
        
        function(label) {
          
          effect_summary(
            d,
            label,
            outcome_variables[[label]]
          )
          
        }
        
      )
      
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  # OUTCOME PLOT FUNCTION
  # ----------------------------------------------------------
  
  make_outcome_plot <- function(d) {
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    s <- bind_rows(
      
      lapply(
        
        names(outcome_variables),
        
        function(label) {
          
          v <- outcome_variables[[label]]
          
          d |>
            
            filter(
              !is.na(group),
              !is.na(.data[[v]])
            ) |>
            
            group_by(group) |>
            
            summarise(
              
              Total = n(),
              
              Events = sum(.data[[v]] == 1),
              
              Percentage = mean(.data[[v]] == 1) * 100,
              
              .groups = "drop"
              
            ) |>
            
            mutate(Outcome = label)
          
        }
        
      )
      
    )
    
    
    p <- plot_ly(
      
      s,
      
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
        Total,
        ")"
      ),
      
      hovertemplate = paste0(
        "Outcome: %{x}<br>",
        "Patients: %{text}<br>",
        "Percentage: %{y:.1f}%",
        "<extra>%{fullData.name}</extra>"
      )
      
    ) |>
      
      layout(
        
        title = "Recorded outcomes by treatment group",
        
        xaxis = list(title = ""),
        
        yaxis = list(
          title = "Patients with outcome (%)",
          rangemode = "tozero"
        ),
        
        barmode = "group",
        
        legend = list(
          orientation = "h",
          y = -0.2
        )
        
      )
    
    
    plotly_dark_layout(p)
    
  }
  
  
  
  output$expert_outcome_plot <- renderPlotly({
    
    make_outcome_plot(expert_data())
    
  })
  
  
  output$expert_outcome_detail <- renderPlotly({
    
    make_outcome_plot(expert_data())
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: STATISTICAL TESTS
  # ==========================================================
  
  make_test_table <- function(d) {
    
    
    chi_row <- function(v, label) {
      
      z <- d |>
        
        filter(
          !is.na(group),
          !is.na(.data[[v]])
        )
      
      
      tab <- table(
        z$group,
        z[[v]]
      )
      
      
      if (nrow(tab) < 2 || ncol(tab) < 2) {
        
        return(
          
          data.frame(
            
            Test = label,
            
            Statistic = NA,
            
            df = NA,
            
            `p-value` = NA,
            
            Interpretation = "Insufficient categories",
            
            check.names = FALSE
            
          )
          
        )
        
      }
      
      
      test <- tryCatch(
        
        suppressWarnings(chisq.test(tab)),
        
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
        
        Statistic = round(
          unname(test$statistic),
          3
        ),
        
        df = unname(test$parameter),
        
        `p-value` = signif(
          test$p.value,
          4
        ),
        
        Interpretation = ifelse(
          test$p.value < .05,
          "p < 0.05",
          "p ≥ 0.05"
        ),
        
        check.names = FALSE
        
      )
      
    }
    
    
    
    t_row <- function(v, label) {
      
      z <- d |>
        
        filter(
          !is.na(group),
          !is.na(.data[[v]])
        )
      
      
      test <- tryCatch(
        
        t.test(
          z[[v]] ~ z$group
        ),
        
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
        
        Statistic = round(
          unname(test$statistic),
          3
        ),
        
        df = round(
          unname(test$parameter),
          2
        ),
        
        `p-value` = signif(
          test$p.value,
          4
        ),
        
        Interpretation = ifelse(
          test$p.value < .05,
          "p < 0.05",
          "p ≥ 0.05"
        ),
        
        check.names = FALSE
        
      )
      
    }
    
    
    
    bind_rows(
      
      chi_row(
        "HOSP",
        "Chi-square: treatment vs hospitalisation"
      ),
      
      chi_row(
        "DEATH",
        "Chi-square: treatment vs mortality"
      ),
      
      t_row(
        "AGE",
        "Welch t-test: age"
      ),
      
      t_row(
        "BMI",
        "Welch t-test: BMI"
      )
      
    )
    
  }
  
  
  
  output$expert_tests_table <- renderTable({
    
    make_test_table(expert_data())
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  output$expert_tests_overview <- renderTable({
    
    make_test_table(expert_data())
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  # P-VALUE PLOT
  # ----------------------------------------------------------
  
  output$expert_pvalue_plot <- renderPlot({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    pvals <- c(
      
      "Mortality" = tryCatch(
        
        chisq.test(
          table(d$group, d$DEATH)
        )$p.value,
        
        error = function(e) NA_real_
        
      ),
      
      "Hospitalisation" = tryCatch(
        
        chisq.test(
          table(d$group, d$HOSP)
        )$p.value,
        
        error = function(e) NA_real_
        
      ),
      
      "Age difference" = tryCatch(
        
        t.test(
          AGE ~ group,
          data = d
        )$p.value,
        
        error = function(e) NA_real_
        
      ),
      
      "BMI difference" = tryCatch(
        
        t.test(
          BMI ~ group,
          data = d
        )$p.value,
        
        error = function(e) NA_real_
        
      )
      
    )
    
    
    z <- data.frame(
      
      Test = names(pvals),
      
      P_value = as.numeric(pvals)
      
    ) |>
      
      filter(is.finite(P_value)) |>
      
      mutate(
        
        Significance = ifelse(
          P_value < .05,
          "p < 0.05",
          "p ≥ 0.05"
        )
        
      )
    
    
    validate(
      need(
        nrow(z) > 0,
        "No valid statistical tests could be calculated."
      )
    )
    
    
    ggplot(
      
      z,
      
      aes(
        P_value,
        reorder(Test, P_value),
        colour = Significance
      )
      
    ) +
      
      geom_vline(
        xintercept = .05,
        linetype = "dashed",
        colour = "#f08b8b"
      ) +
      
      geom_segment(
        aes(
          x = 0,
          xend = P_value,
          yend = reorder(Test, P_value)
        ),
        colour = "#52617a"
      ) +
      
      geom_point(size = 4) +
      
      scale_colour_manual(
        
        values = c(
          "p < 0.05" = "#35bdf2",
          "p ≥ 0.05" = "#bd82ef"
        )
        
      ) +
      
      scale_x_continuous(
        limits = c(0, 1),
        breaks = seq(0, 1, .2)
      ) +
      
      labs(
        
        title = "Statistical evidence",
        
        subtitle = "Dashed line: p = 0.05",
        
        x = "P-value",
        
        y = NULL,
        
        colour = NULL
        
      ) +
      
      dark_plot_theme() +
      
      theme(
        legend.position = "bottom"
      )
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: SUBGROUPS
  # ==========================================================
  
  subgroup_plot <- function(d, variable, title, x_title) {
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    s <- d |>
      
      filter(
        !is.na(.data[[variable]]),
        !is.na(group),
        !is.na(DWHF)
      ) |>
      
      group_by(
        .data[[variable]],
        group
      ) |>
      
      summarise(
        
        Patients = n(),
        
        Events = sum(DWHF == 1),
        
        Percentage = mean(DWHF == 1) * 100,
        
        .groups = "drop"
        
      )
    
    
    names(s)[1] <- "Subgroup"
    
    
    p <- plot_ly(
      
      s,
      
      x = ~Subgroup,
      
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
      
      hovertemplate = paste0(
        x_title,
        ": %{x}<br>",
        "Outcome: %{text}<br>",
        "Rate: %{y:.1f}%",
        "<extra>%{fullData.name}</extra>"
      )
      
    ) |>
      
      layout(
        
        title = title,
        
        xaxis = list(title = x_title),
        
        yaxis = list(
          title = "Patients with outcome (%)"
        ),
        
        barmode = "group",
        
        legend = list(
          orientation = "h",
          y = -0.2
        )
        
      )
    
    
    plotly_dark_layout(p)
    
  }
  
  
  
  output$expert_subgroup_age <- renderPlotly({
    
    subgroup_plot(
      
      expert_data(),
      
      "age_group",
      
      "Death or worsening heart failure by age",
      
      "Age group"
      
    )
    
  })
  
  
  
  output$expert_subgroup_diabetes <- renderPlotly({
    
    subgroup_plot(
      
      expert_data(),
      
      "diabetes",
      
      "Death or worsening heart failure by diabetes",
      
      "Diabetes status"
      
    )
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: SAFETY
  # ==========================================================
  
  output$expert_safety_plot <- renderPlotly({
    
    make_outcome_plot(expert_data())
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: DATA COMPLETENESS
  # ==========================================================
  
  output$expert_complete_records <- renderText({
    
    d <- expert_data()
    
    if (nrow(d) == 0) {
      return("No patients match the selected filters.")
    }
    
    
    n <- sum(complete.cases(d))
    
    
    paste0(
      
      format(n, big.mark = ","),
      
      " of ",
      
      format(nrow(d), big.mark = ","),
      
      " records complete across all variables (",
      
      round(100 * n / nrow(d), 1),
      
      "%)."
      
    )
    
  })
  
  
  
  output$expert_missing_table <- renderTable({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    data.frame(
      
      Variable = names(d),
      
      `Missing values` = colSums(is.na(d)),
      
      `Missing (%)` = round(
        colMeans(is.na(d)) * 100,
        2
      ),
      
      check.names = FALSE
      
    ) |>
      
      arrange(
        desc(`Missing values`)
      )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  output$expert_missing_plot <- renderPlotly({
    
    d <- expert_data()
    
    validate(
      need(nrow(d) > 0, "No patients match the selected filters.")
    )
    
    
    s <- data.frame(
      
      Variable = names(d),
      
      Missing = colSums(is.na(d)),
      
      Missing_Percentage = colMeans(is.na(d)) * 100
      
    ) |>
      
      filter(Missing > 0) |>
      
      arrange(Missing_Percentage)
    
    
    if (!nrow(s)) {
      
      p <- plot_ly() |>
        
        layout(
          
          title = "No missing values found",
          
          paper_bgcolor = "#121e38",
          
          plot_bgcolor = "#121e38",
          
          font = list(color = "#dce5f5")
          
        )
      
      return(p)
      
    }
    
    
    s$Variable <- factor(
      s$Variable,
      levels = s$Variable
    )
    
    
    p <- plot_ly(
      
      s,
      
      x = ~Missing_Percentage,
      
      y = ~Variable,
      
      type = "bar",
      
      orientation = "h",
      
      marker = list(
        color = "#bd82ef"
      ),
      
      text = ~paste0(
        round(Missing_Percentage, 1),
        "%"
      ),
      
      hovertemplate = paste0(
        "Variable: %{y}<br>",
        "Missing: %{x:.2f}%",
        "<extra></extra>"
      )
      
    ) |>
      
      layout(
        
        title = "Missing values by variable",
        
        xaxis = list(
          title = "Missing values (%)"
        ),
        
        yaxis = list(
          title = "Variable"
        ),
        
        showlegend = FALSE,
        
        margin = list(
          l = 110,
          r = 35
        )
        
      )
    
    
    plotly_dark_layout(p)
    
  })
  
  
  
  # ==========================================================
  # EXPERT MODE: SURVIVAL READINESS
  # Deliberately no Kaplan-Meier until censoring time is verified
  # ==========================================================
  
  output$expert_survival_check <- renderTable({
    
    d <- expert_data()
    
    
    vars <- c(
      "DEATH",
      "DEATHDAY",
      "DWHF",
      "DWHFDAYS"
    )
    
    
    meanings <- c(
      
      "Check 0/1 event coding",
      
      "Verify time for participants without the event",
      
      "Confirm composite event definition",
      
      "Verify follow-up time for all participants"
      
    )
    
    
    data.frame(
      
      Variable = vars,
      
      Available = vars %in% names(d),
      
      Non_missing = vapply(
        
        vars,
        
        function(v) {
          
          sum(!is.na(d[[v]]))
          
        },
        
        integer(1)
        
      ),
      
      Meaning_to_confirm = meanings,
      
      check.names = FALSE
      
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
  output$expert_followup_table <- renderTable({
    
    d <- expert_data()
    
    
    vars <- intersect(
      c("DEATHDAY", "DWHFDAYS"),
      names(d)
    )
    
    
    bind_rows(
      
      lapply(
        
        vars,
        
        function(v) {
          
          x <- d[[v]]
          
          
          data.frame(
            
            Variable = v,
            
            Non_missing = sum(!is.na(x)),
            
            Missing = sum(is.na(x)),
            
            Minimum = if (all(is.na(x))) {
              NA_real_
            } else {
              min(x, na.rm = TRUE)
            },
            
            Median = if (all(is.na(x))) {
              NA_real_
            } else {
              median(x, na.rm = TRUE)
            },
            
            Maximum = if (all(is.na(x))) {
              NA_real_
            } else {
              max(x, na.rm = TRUE)
            }
            
          )
          
        }
        
      )
      
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  
}



# 5. RUN APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)
