# ============================================================
# DIG TRIAL EXPLORER
# ============================================================

# 1. LOAD PACKAGES

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(hrbrthemes)
library(tidyr)
library(bsicons)
library(plotly)
library(shinyWidgets)
library(shinyjs)
library(htmlwidgets)


# ============================================================
# 2. LOAD AND PREPARE DATA
# ============================================================

if (file.exists("Data/DIG_clean.rds")) {
  dig <- readRDS("Data/DIG_clean.rds")
} else {
  dig <- read.csv("Data/DIG-1.csv")
}

dig$group <- factor(
  dig$TRTMT,
  levels = c(0, 1),
  labels = c("Placebo", "Digoxin")
)

dig$age_group <- cut(
  dig$AGE,
  breaks = c(0, 60, 70, 100),
  labels = c("Under 60", "60–69", "70 and over"),
  right = FALSE
)

dig$diabetes <- factor(
  dig$DIABETES,
  levels = c(0, 1),
  labels = c("No diabetes", "Diabetes")
)
# Original filter limits
age_min <- floor(min(dig$AGE, na.rm = TRUE))
age_max <- ceiling(max(dig$AGE, na.rm = TRUE))

# Colours for the Expert charts: coral for placebo, teal for digoxin
treatment_colours <- c(
  Placebo = "#F4845F",
  Digoxin = "#1FB5A8"
)

# Standard mode keeps its original purple and green
standard_colours <- c(
  Placebo = "#6e03ab",
  Digoxin = "#0ac219"
)

accent_teal  <- "#7B61FF"
signif_col   <- "#7B61FF"
neutral_col  <- "#B8C0CC"

# Helper functions
safe_percent <- function(x) {
  if (!length(x) || all(is.na(x))) {
    return(NA_real_)
  }
  mean(x == 1, na.rm = TRUE) * 100
}

fmt_pct <- function(x, digits = 1) {
  ifelse(is.finite(x), paste0(round(x, digits), "%"), "Not available")
}


# --- Animation helpers ---
# plotly animates by flipping through frames, so these helpers build
# a data frame with one copy of the data for every frame.

# Bars start fast and slow down near the end, which feels less robotic
ease_steps <- function(n = 18) {
  t <- seq_len(n) / n
  1 - (1 - t)^3
}

# Copies the data once per frame. The `shown` column climbs from 0 up to the real number.
grow_data <- function(df, value, n = 18) {
  e <- ease_steps(n)
  bind_rows(lapply(seq_len(n), function(i) {
    out <- df
    out$step <- i
    out$shown <- out[[value]] * e[i]
    out
  }))
}

# For line charts: frame 1 has the first point, frame 2 the first two, and so on
reveal_data <- function(df, order_col) {
  idx <- sort(unique(df[[order_col]]))
  bind_rows(lapply(seq_along(idx), function(i) {
    out <- df[df[[order_col]] <= idx[i], ]
    out$step <- i
    out
  }))
}

# Shared look for the Expert charts: no background, plain font, light grid
plotly_layout <- function(p, title = "") {
  p |> layout(
    paper_bgcolor = "rgba(0,0,0,0)",
    plot_bgcolor  = "rgba(0,0,0,0)",
    font = list(color = "#333", family = "Helvetica, Arial, sans-serif"),
    title = list(
      text = title,
      x = 0.02,
      xanchor = "left",
      font = list(size = 15, color = "#1f3a5f")
    ),
    margin = list(t = 60),
    xaxis = list(gridcolor = "#ececec", zerolinecolor = "#bbb"),
    yaxis = list(gridcolor = "#ececec", zerolinecolor = "#bbb"),
    legend = list(font = list(color = "#333"))
  )
}

# Starts the animation as soon as the chart shows up.
# Keeps a small Replay button and hides the slider.
finish_animated <- function(p) {
  p |>
    animation_opts(frame = 40, transition = 0, redraw = TRUE) |>
    animation_slider(hide = TRUE) |>
    animation_button(
      x = 1, xanchor = "right",
      y = 1.04, yanchor = "bottom",
      label = "Replay"
    ) |>
    htmlwidgets::onRender("
      function(el, x) {
        setTimeout(function() {
          if (window.Plotly && el && el.data) {
            Plotly.animate(el, null, {
              frame: {duration: 40, redraw: true},
              transition: {duration: 0},
              mode: 'immediate'
            });
          }
        }, 200);
      }
    ")
}

# One function for most of the bar charts, so I'm not repeating myself
animated_bars <- function(df, cat, value,
                          horizontal = FALSE,
                          colours = treatment_colours,
                          cat_title = "", value_title = "", title = "",
                          label_col = NULL, hover_col = NULL,
                          value_range = NULL) {
  
  df <- as.data.frame(df)
  df$.cat <- df[[cat]]
  df$.val <- df[[value]]
  df$.lab <- if (is.null(label_col)) "" else as.character(df[[label_col]])
  df$.hover <- if (is.null(hover_col)) {
    as.character(round(df$.val, 1))
  } else {
    as.character(df[[hover_col]])
  }
  
  hi <- suppressWarnings(max(df$.val, na.rm = TRUE))
  
  if (is.null(value_range)) {
    value_range <- c(0, if (is.finite(hi) && hi > 0) hi * 1.2 else 1)
  }
  
  fr <- grow_data(df, ".val")
  pos <- if (is.null(label_col)) "none" else "outside"
  
  if (horizontal) {
    
    p <- plot_ly(
      fr,
      x = ~shown, y = ~.cat, color = ~group, frame = ~step,
      type = "bar", orientation = "h", colors = colours,
      text = ~.lab, textposition = pos, cliponaxis = FALSE,
      hovertext = ~.hover,
      hovertemplate = "%{y}<br>%{hovertext}<extra>%{fullData.name}</extra>"
    ) |>
      layout(
        xaxis = list(title = value_title, range = value_range),
        yaxis = list(title = cat_title)
      )
    
  } else {
    
    p <- plot_ly(
      fr,
      x = ~.cat, y = ~shown, color = ~group, frame = ~step,
      type = "bar", colors = colours,
      text = ~.lab, textposition = pos, cliponaxis = FALSE,
      hovertext = ~.hover,
      hovertemplate = "%{x}<br>%{hovertext}<extra>%{fullData.name}</extra>"
    ) |>
      layout(
        xaxis = list(title = cat_title),
        yaxis = list(title = value_title, range = value_range)
      )
    
  }
  
  p |>
    layout(
      barmode = "group",
      legend = list(orientation = "h", y = -0.25)
    ) |>
    plotly_layout(title) |>
    finish_animated()
  
}

# A short "what this shows" note that sits right under a chart
chart_note <- function(...) {
  div(
    class = "chart-note",
    span(class = "chart-note-label", "What this shows: "),
    ...
  )
}

outcome_variables <- c(
  "Mortality" = "DEATH",
  "Hospitalisation" = "HOSP",
  "Death or worsening heart failure" = "DWHF"
)


# ============================================================
# 3. USER INTERFACE
# ============================================================

ui <- page_navbar(
  
  # ----------------------------------------------------------
  # OVERVIEW
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Overview",
    
    div(
      class = "overview-wrap",
      
      div(
        style = "padding: 40px 0 44px;",
        
        span("The DIG Trial", class = "hero-pill"),
        
        h1(
          class = "hero-title",
          span("Digoxin:", style = "font-style: italic;"),
          " an old medicine, ",
          span("a fair test", class = "hero-accent")
        ),
        
        p(
          "See who took part, what changed, and who benefited most.",
          class = "hero-sub"
        )
      ),
      
      layout_columns(
        col_widths = c(5, 7),
        gap = "40px",
        
        div(
          class = "banner-wrap card-link",
          onclick = "Shiny.setInputValue('go_expert', Math.random())",
          tags$img(
            src = "banner.png",
            style = "width: 100%; height: 100%; max-height: 440px;
            object-fit: cover; border-radius: 12px;"
          ),
          span(class = "read-more", "Read more", bs_icon("arrow-right"))
        ),
        
        layout_column_wrap(
          width = 1,
          gap = "24px",
          
          value_box(height = "130px", class = "card-link",
                    onclick = "Shiny.setInputValue('go_page', 'Patients', {priority: 'event'})",
                    showcase_layout = showcase_left_center(width = 0.2),
            title = "Patients in the trial",
            value = "6,800",
            showcase = bs_icon("people"),
            div(class = "vb-deco", bs_icon("people-fill"))
          ),
          
          value_box(height = "130px", class = "card-link",
                    onclick = "Shiny.setInputValue('go_page', 'Did it help?', {priority: 'event'})",
                    showcase_layout = showcase_left_center(width = 0.2),
            title = "Heart failure hospital stays",
            value = span(
              style = "display: inline-flex; align-items: center; gap: 14px; white-space: nowrap;",
              "35% → 27%",
              span(class = "badge-down badge-right",
                   span("↓", style = "font-size: 2.2em; font-weight: 700;"),
                   span(span("8", class = "badge-num"), HTML("percentage<br>points")))
            ),
            showcase = bs_icon("hospital", style = "color: #1667d0;")
          ),
          
          value_box(height = "130px",
                    class = "vb-wave card-link",
                    onclick = "Shiny.setInputValue('go_page', 'Who benefited?', {priority: 'event'})",
                    showcase_layout = showcase_left_center(width = 0.2),
            title = "Lower risk of hospital stay",
            value = span("23% "),
            showcase = bs_icon("heart-pulse", style = "color: #1667d0;")
          )  
        )
      )
    )
  ),

  
  
  # ----------------------------------------------------------
  # PATIENTS
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Patients",
    
    selectInput(
      inputId = "patient_chart",
      label = "What would you like to see?",
      choices = c(
        "Age",
        "BMI",
        "Heart rate",
        "Blood pressure",
        "Race",
        "Medical history"
      )
    ),
    
    plotlyOutput("age_plot", height = "460px")
  ),
  
  
  # ----------------------------------------------------------
  # DID IT HELP?
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Did it help?",
    
    selectInput(
      inputId = "effect_chart",
      label = "What would you like to see?",
      choices = c("Overall result", "Over time")
    ),
    
    plotlyOutput("effect_plot", height = "460px")
  ),
  
  
  # ----------------------------------------------------------
  # WHO BENEFITED?
  # ----------------------------------------------------------
  
  nav_panel(
    title = "Who benefited?",
    
    selectInput(
      inputId = "benefit_chart",
      label = "What would you like to see?",
      choices = c("By age", "By diabetes")
    ),
    
    plotlyOutput("benefit_plot", height = "460px")
  ),
  
  
  # ----------------------------------------------------------
  # EXPERT MODE SWITCH
  # ----------------------------------------------------------
  
  nav_item(
    div(
      style = "position: absolute; right: 40px; top: 50%;
      transform: translateY(-50%); margin-top: 10px;",
      radioGroupButtons(inputId = "mode", choices = c("Basic", "Expert"), 
                        selected = "Basic")
      )
    ),
  
  
  # ==========================================================
  # EXPERT DASHBOARD
  # ==========================================================
  
  nav_panel(
    "Expert",
    layout_sidebar(
      border = FALSE,
      border_radius = FALSE,
      padding = 0,
      gap = 0,
      class = "ex-layout",
      sidebar = sidebar(
        id = "expert_side",
        width = 190,
        open = "always",
        div(class = "ex-head", bs_icon("heart-pulse"), "Expert"),
        radioGroupButtons(
          inputId = "expert_section",
          choiceNames = list(
            tagList(bs_icon("grid"), "Overview"),
            tagList(bs_icon("people"), "Baseline"),
            tagList(bs_icon("bar-chart"), "Outcomes"),
            tagList(bs_icon("clock-history"), "Survival"),
            tagList(bs_icon("diagram-3"), "Subgroups"),
            tagList(bs_icon("shield-check"), "Safety")
          ),
          choiceValues = c("Expert Overview", "Baseline", "Outcomes",
                           "Survival", "Subgroups", "Safety"),
          selected = "Expert Overview",
          direction = "vertical"
        ),
        accordion(
          id = "ex_acc",
          open = FALSE,
          accordion_panel(
            title = "Filters", value = "ex_filters", icon = bs_icon("funnel"),
            checkboxGroupInput("ex_sex", "Sex",
                               choices = c("Male" = 1, "Female" = 2), selected = c(1, 2)),
            checkboxGroupInput("ex_race", "Race",
                               choices = c("White" = 1, "Non-white" = 2), selected = c(1, 2)),
            sliderInput("ex_age", "Age", min = 21, max = 90, value = c(21, 90)),
            actionLink("ex_reset", tagList(bs_icon("arrow-counterclockwise"), " Reset"))
          )
        )
      ),
      div(
        class = "ex-mode",
        radioGroupButtons(inputId = "mode2", choices = c("Basic", "Expert"),
                          selected = "Expert")
      ),
      navset_hidden(
        id = "expert_pages",
  
  # EXPERT OVERVIEW
  nav_panel_hidden(
    
    "Expert Overview",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("DIG Trial Dashboard"),
        p("An overview of trial participants, treatment outcomes and data quality.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Key figures"),
        tags$table(
          class = "table table-bordered kpi-table",
          tags$thead(
            tags$tr(
              tags$th("Total patients"),
              tags$th("Hospitalisations"),
              tags$th("Overall mortality"),
              tags$th("Complete records")
            )
          ),
          tags$tbody(
            tags$tr(
              tags$td(textOutput("kpi_patients", inline = TRUE)),
              tags$td(textOutput("kpi_hospitalisations", inline = TRUE)),
              tags$td(textOutput("kpi_mortality", inline = TRUE)),
              tags$td(textOutput("kpi_complete", inline = TRUE))
            )
          )
        )
      ),
      
      div(
        class = "dashboard-panel",
        h4("Treatment outcomes"),
        p("Observed outcome percentages in the Placebo and Digoxin groups."),
        plotlyOutput("expert_outcome_plot", height = "370px"),
        
        chart_note("Each pair of bars compares the Placebo and Digoxin groups on one outcome. A shorter bar means fewer patients had that event. These are plain percentages, so a small gap could just be chance.")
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
  nav_panel_hidden(
    
    "Baseline",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Baseline characteristics"),
        p("Explore demographic and clinical characteristics of trial participants.")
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
            plotlyOutput("expert_age_plot", height = "390px"),
            
            chart_note("Placebo patients are on the left and Digoxin patients on the right. If both sides have a similar shape, the two groups were about the same age at the start, which is what we hope to see.")
          )
        ),
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("BMI distribution by age"),
            plotlyOutput("expert_bmi_plot", height = "390px"),
            
            chart_note("Each line follows the average BMI (weight relative to height) as patients get older. Lines that stay close together mean the two groups were similar.")
          )
        )
        
      ),
      
      fluidRow(
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Patient demographic profile"),
            plotlyOutput("expert_demographic_plot", height = "390px"),
            
            chart_note("This shows what share of each group were male, White, had diabetes or had high blood pressure. Bars of similar length mean the groups were well matched.")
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
  nav_panel_hidden(
    
    "Outcomes",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Treatment outcomes"),
        p("Compare clinical outcomes and assess evidence for differences between groups.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome percentages"),
        plotlyOutput("expert_outcome_detail", height = "390px"),
        
        chart_note("Each pair of bars compares the Placebo and Digoxin groups on one outcome. A shorter bar means fewer patients had that event. These are plain percentages, so a small gap could just be chance.")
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
            plotlyOutput("expert_pvalue_plot", height = "320px"),
            
            chart_note("A p-value shows how likely a gap this big is to be just chance. A bar shorter than the dashed line (0.05) is unlikely to be chance. For age and BMI we want long bars, because that means no real difference between the groups.")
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
  nav_panel_hidden(
    
    "Survival",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Survival analysis"),
        p("Check event and follow-up information before conducting survival analysis.")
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
  nav_panel_hidden(
    
    "Subgroups",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Subgroup analysis"),
        p("Explore observed outcomes across age and diabetes groups.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome by age group"),
        plotlyOutput("expert_subgroup_age", height = "390px"),
        
        chart_note("Each cluster is one age group. Inside it, compare the Placebo and Digoxin bars to see how many patients died or got worse heart failure.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Outcome by diabetes status"),
        plotlyOutput("expert_subgroup_diabetes", height = "390px"),
        
        chart_note("Each cluster is patients with or without diabetes. Inside it, compare the Placebo and Digoxin bars to see how many patients died or got worse heart failure.")
      ),
      
      div(
        class = "chart-explanation",
        "These charts describe observed subgroup percentages. They do not establish that treatment effects differ between subgroups; a formal treatment-by-subgroup interaction analysis is required."
      )
      
    )
    
  ),
  
  
  # SAFETY
  nav_panel_hidden(
    
    "Safety",
    
    div(
      class = "expert-dashboard",
      
      div(
        class = "dashboard-header",
        h2("Safety and data quality"),
        p("Review recorded clinical events and assess missing information.")
      ),
      
      div(
        class = "dashboard-panel",
        h4("Recorded clinical outcome comparison"),
        plotlyOutput("expert_safety_plot", height = "390px"),
        
        chart_note("The same outcomes as before, shown again as a safety check. If the Digoxin bars were clearly taller than the Placebo bars, that would be a warning sign.")
      ),
      
      fluidRow(
        
        column(
          6,
          div(
            class = "dashboard-panel",
            h4("Data completeness"),
            h5(textOutput("expert_complete_records")),
            plotlyOutput("expert_missing_plot", height = "400px"),
            
            chart_note("Longer bars mean more information is missing for that measure. Short bars mean the data is almost complete.")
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
    
  )
)
)
),
    
  
  # ----------------------------------------------------------
  # NAVIGATION BAR SETTINGS
  # ----------------------------------------------------------
  
  title = tagList(bs_icon("heart-pulse", style = "color: #2a9ee6;"), " DIG Trial"),
  id = "main_nav",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    primary = "#1667d0",
    bg = "#ffffff",
    fg = "#253247"
  ),
  
  navbar_options = navbar_options(
    collapsible = FALSE
  ),
  
  header = tagList(useShinyjs(), tags$style("

    .navbar-brand {
    font-weight: 800; color: #0f2546 !important;
      letter-spacing: 1px; font-size: 1.5rem;
    }

    .navbar-collapse {
      justify-content: center;
    }

    .navbar-nav {
      flex-grow: 0;
      margin: 0 auto;
      background: white; border: 1px solid #b9d4f2; box-shadow: 0 12px 32px rgba(22, 103, 208, .18);
      border-radius: 999px;
      padding: 10px 12px;
      gap: 16px;
    }

    .navbar-nav .nav-link {
      border-radius: 999px;
      padding: 13px 30px !important;
      color: #2a4a75 !important;
    }

    .navbar-nav .nav-link.active {
      background: #1667d0;
      color: white !important;
    }
    .navbar-nav .nav-link:focus { box-shadow: none !important; outline: none; }

    .overview-wrap {
      max-width: 1100px;
      margin: 0 auto !important;
      padding: 0 24px 24px;
    }
    .hero-pill {
      display: inline-block; background: #e2f1fc; color: #1667d0;
      font-weight: 600; font-size: 15px; padding: 6px 18px;
      border-radius: 999px; margin-bottom: 18px;
    }
    .hero-title {
      font-weight: 800; font-size: 3rem; color: #0f2546;
      letter-spacing: -0.5px; margin-bottom: 14px;
    }
    .hero-accent {
      position: relative; font-style: italic; padding-right: 6px;
      background: linear-gradient(90deg, #1667d0, #2a9ee6);
      -webkit-background-clip: text; background-clip: text; color: transparent;
    }
    .hero-accent::after {
      content: ''; position: absolute; left: 10%; right: -15%; bottom: -6px;
      height: 4px; border-radius: 50%;
      background: linear-gradient(90deg, transparent, rgba(42, 158, 230, .55), transparent);
    }
    .hero-sub {color: #43597a; font-size: 20px; margin: 0; }

      body {
        background:
        linear-gradient(180deg, #eef6fd 0%, #ffffff 480px) no-repeat,
        #ffffff;
        color: #253247;
    }
    .badge-down {
      display: inline-flex; align-items: center; gap: 10px;
      white-space: normal; text-align: left; line-height: 1.1;
      background: #e2f1fc; color: #0e6db0;
      border-radius: 18px; padding: 10px 16px;
      font-size: 0.3em; font-weight: 600;
      box-shadow: 0 4px 14px rgba(14, 109, 176, .12);
    }
    .badge-num { display: block; font-size: 2em; font-weight: 800; }
    .vb-deco {
      position: absolute; right: 20px; bottom: -28px;
      font-size: 150px; line-height: 1; color: #1667d0; opacity: .18;
      pointer-events: none;
    }
       .vb-wave {
      background:
        url('data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 viewBox=%220 0 400 130%22 preserveAspectRatio=%22none%22%3E%3Cpath d=%22M90 130 C170 120 210 70 290 62 S370 35 400 28 L400 130 Z%22 fill=%22rgba(42,158,230,0.12)%22/%3E%3Cpath d=%22M170 130 C240 122 280 92 330 88 S385 72 400 70 L400 130 Z%22 fill=%22rgba(42,158,230,0.20)%22/%3E%3C/svg%3E')
          no-repeat right bottom / 100% 100%,
        white !important;
       }
    
    .bslib-value-box {
      border-radius: 20px !important; overflow: hidden;
      box-shadow: 0 8px 24px rgba(22, 103, 208, .08);
      border: 1px solid #e4edf6 !important; background-color: #ffffff !important;
    }
    .bslib-value-box .value-box-showcase { color: #1667d0; }
    .bslib-value-box .value-box-showcase .bi { width: 60px; height: 60px; }
    .bslib-value-box .value-box-value {
      font-size: 2.8rem !important;
      font-weight: 800;
      color: #0f2546;
      line-height: 1.1;
    }
    .badge-right {
      position: absolute; right: 24px; top: 50%; transform: translateY(-50%);
    }
        /* SIDEBAR */
    #filters {
      background:
        url('data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 viewBox=%220 0 300 140%22 preserveAspectRatio=%22none%22%3E%3Cpath d=%22M0 140 L0 90 C60 60 120 110 190 85 S270 50 300 60 L300 140 Z%22 fill=%22rgba(59,130,246,0.10)%22/%3E%3Cpath d=%22M0 140 L0 115 C70 95 140 130 210 108 S280 90 300 95 L300 140 Z%22 fill=%22rgba(59,130,246,0.16)%22/%3E%3C/svg%3E')
          no-repeat left bottom / 100% 140px,
        linear-gradient(180deg, #f7fbff 0%, #e2f1fc 100%) !important;
      border-right: none !important;
    }
    #filters .sidebar-content { background: transparent !important; position: relative; }
    .sidebar-heart {
      position: absolute; right: -20px; bottom: 10px; z-index: 0;
      font-size: 180px; line-height: 1; color: #1667d0; opacity: .08;
      pointer-events: none;
    }
    .sidebar .accordion { position: relative; z-index: 1; }
    .sidebar .shiny-input-container { margin-bottom: 0 !important; }
    .sidebar .shiny-options-group {
      display: flex; flex-direction: column; gap: 14px;
    }
    .sidebar .checkbox { margin: 0; }
    .sidebar .checkbox label {
      display: flex; align-items: center; gap: 10px; margin: 0;
    }
    .sidebar .checkbox label,
    .sidebar .checkbox span { color: #0f2546 !important; font-size: 1.05rem; }
    .sidebar input[type='checkbox'] {
      width: 1.25em; height: 1.25em; margin: 0; accent-color: #1667d0;
    }
    .sidebar input[type='checkbox']:checked {
      background-color: #1667d0 !important; border-color: #1667d0 !important;
    }
    .filter-head {
      display: flex; justify-content: space-between; align-items: center;
      font-size: 1.4rem; font-weight: 800; color: #0f2546; margin: 8px 0 12px;
    }
    .filter-head .bi { color: #1667d0; }
    .filter-head a { font-size: 0.95rem; font-weight: 500; color: #6b7280; text-decoration: none; }
    .sidebar .accordion { --bs-accordion-border-width: 0; --bs-accordion-bg: transparent; }
    .sidebar .accordion-item {
      background: white; border-radius: 16px !important; overflow: hidden;
      margin-bottom: 14px; box-shadow: 0 6px 18px rgba(30, 55, 90, .07);
    }
    .sidebar .accordion-button,
    .sidebar .accordion-button:not(.collapsed) {
      background: white; color: #0f2546; font-weight: 700; font-size: 1.1rem;
      box-shadow: none;
    }
    .sidebar .accordion-icon { color: #1667d0; font-size: 1.3em; }
    .sidebar .accordion-body {
      background: #eef6fd; border-radius: 12px; margin: 0 12px 12px; padding: 16px 18px;
    }
    .sidebar .form-check-input {
      width: 1.25em; height: 1.25em; border-radius: 6px;
    }
    .sidebar .form-check-input:checked {
      background-color: #1667d0 !important; border-color: #1667d0 !important;
    }
    .sidebar .form-check-label { font-size: 1.05rem; color: #0f2546 !important; }
    .irs--shiny .irs-bar {
      background: linear-gradient(90deg, #2a9ee6, #1667d0); border: none;
    }
    .irs--shiny .irs-handle { background: white; border: none; box-shadow: 0 2px 8px rgba(0, 0, 0, .2); }
    .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {
      background: #1667d0; border-radius: 8px; font-weight: 600; padding: 3px 8px;
    }

    /* BASIC / EXPERT TOGGLE */
    :is(#mode, #mode2) .btn-group-container-sw {
      border: 1.5px solid #1667d0; border-radius: 999px; overflow: hidden;
      background: white; box-shadow: 0 4px 14px rgba(22, 103, 208, .10);
    }
    :is(#mode, #mode2) .btn {
      border: none !important; border-radius: 0 !important;
      background: white; color: #1667d0; font-weight: 600; padding: 8px 26px;
    }
    :is(#mode, #mode2) .btn.active,
    :is(#mode, #mode2) .btn:has(input:checked),
    :is(#mode, #mode2) .btn-check:checked + .btn {
    background: #1667d0 !important;
    color: white !important;
    }
    :is(#mode, #mode2) .btn:focus { box-shadow: none; }
    .tab-pane[data-value='Patients'] .modebar,
    .tab-pane[data-value='Did it help?'] .modebar,
    .tab-pane[data-value='Who benefited?'] .modebar { display: none !important; }
    .card-link { cursor: pointer; transition: transform .2s, box-shadow .2s; }
    .card-link:hover {
      transform: translateY(-4px);
      box-shadow: 0 14px 30px rgba(30, 55, 90, .16) !important;
    }
    .banner-wrap { position: relative; height: 100%; border-radius: 12px; }
    .read-more {
      position: absolute; left: 20px; bottom: 20px;
      display: inline-flex; align-items: center; gap: 8px;
      background: rgba(255, 255, 255, .92); color: #1667d0;
      font-weight: 700; padding: 10px 20px; border-radius: 999px;
      box-shadow: 0 6px 18px rgba(0, 0, 0, .15); transition: all .2s;
    }
    .banner-wrap:hover .read-more { background: #1667d0; color: white; }

    .navbar {
    background: transparent !important; box-shadow: none !important;
      padding-top: 18px !important;
      padding-bottom: 18px !important;
    }
    .card {
      border: 1px solid #e5eaf2;
      border-radius: 14px;
      box-shadow: 0 4px 16px rgba(35, 55, 85, .05);
      margin-bottom: 12px;
    }

    .card-header {
      background: #ffffff;
      color: #263b5a;
      font-weight: 700;
      border-bottom: 1px solid #edf0f5;
      padding: 14px 18px;
    }

    .card-body {
      padding: 18px;
    }

      /* ---------- Expert mode: plain report look ---------- */

      .expert-dashboard {
        max-width: 1200px;
        margin: 0 auto;
        padding: 22px 28px 40px;
        background: #ffffff;
        color: #222;
        border: 1px solid #dbe1ea;
        border-top: 4px solid #1f4e79;
      }

      .dashboard-header {
        margin-bottom: 22px;
        padding-bottom: 10px;
        border-bottom: 1px solid #c9d1dc;
      }

      .dashboard-header h2 {
        font-family: Georgia, 'Times New Roman', serif;
        font-size: 27px;
        font-weight: 700;
        color: #1f3a5f;
        margin: 0 0 4px;
      }

      .dashboard-header p {
        color: #5c6675;
        font-size: 14px;
        margin: 0;
      }

      /* Sections */
      .dashboard-panel {
        background: transparent;
        border: none;
        padding: 6px 0 4px;
        margin-bottom: 26px;
        overflow-x: auto;
      }

      .dashboard-panel h4 {
        font-family: Georgia, 'Times New Roman', serif;
        color: #1f3a5f;
        font-size: 18px;
        font-weight: 700;
        margin: 0 0 10px;
      }

      .dashboard-panel h5 {
        color: #444;
        font-size: 13px;
        font-weight: 400;
        margin-bottom: 8px;
      }

      .dashboard-panel p,
      .small-note {
        color: #5c6675;
        font-size: 13px;
        line-height: 1.6;
      }

      /* Charts sit in a soft frame, with a short note stuck underneath */
      .dashboard-panel .html-widget {
        box-sizing: border-box;
        border: 1px solid #c9d3e0;
        border-bottom: none;
        border-radius: 8px 8px 0 0;
        padding: 10px 10px 4px;
        background: #ffffff;
      }

      .chart-note {
        border: 1px solid #c9d3e0;
        border-top: 1px dashed #c9d3e0;
        border-radius: 0 0 8px 8px;
        background: #f6f9fc;
        padding: 9px 14px;
        margin-bottom: 4px;
        font-size: 13px;
        line-height: 1.55;
        color: #4a5568;
      }

      .chart-note-label {
        font-weight: 700;
        color: #1f3a5f;
      }

      /* Tables: full grid, tinted header */
      .dashboard-panel table {
        width: 100%;
        font-size: 13px;
      }

      .dashboard-panel .table {
        --bs-table-bg: #ffffff;
        --bs-table-color: #222;
        --bs-table-striped-bg: #f4f7fb;
        --bs-table-striped-color: #222;
        margin-bottom: 0;
        border: 1px solid #b9c3d1;
      }

      .dashboard-panel .table > :not(caption) > * > * {
        border: 1px solid #d3dae4;
        padding: 7px 10px;
      }

      .dashboard-panel .table > thead > tr > th {
        background: #e6edf6;
        color: #1f3a5f;
        font-weight: 600;
        border-bottom: 2px solid #1f4e79;
      }

      /* Key figures table */
      .kpi-table td {
        font-family: Georgia, 'Times New Roman', serif;
        font-size: 24px;
        font-weight: 700;
        color: #1f3a5f;
        text-align: center;
        padding: 14px 10px !important;
      }

      .kpi-table th {
        text-align: center;
      }

      /* Notes */
      .chart-explanation {
        margin-top: 10px;
        padding: 0;
        color: #5c6675;
        font-size: 12.5px;
        font-style: italic;
        line-height: 1.6;
      }
      
    /* EXPERT SIDEBAR (dark) */
    .main:has(.tab-pane[data-value='Expert'].active) { padding: 0 !important; }
    #expert_side {
      background: #0b1120 !important;
      border-right: 1px solid rgba(255, 255, 255, .06) !important;
    }
    #expert_side .sidebar-content { padding: 22px 0 !important; gap: 0; }
    .ex-head {
      display: flex; align-items: center; gap: 12px;
      font-size: 1.15rem; font-weight: 700; color: #ffffff;
      margin: 0 24px 22px;
    }
    .ex-head .bi { color: #4fb3f6; width: 1.2em; height: 1.2em; }
    #expert_section, #expert_section .btn-group-container-sw,
    #expert_section .btn-group-vertical { width: 100% !important; }
    #expert_section .btn {
      text-align: left; border: none !important; border-radius: 0 !important;
      background: transparent; color: #8b9bb8; font-size: 0.95rem;
      padding: 11px 24px; margin: 0;
    }
    #expert_section .btn .bi { margin-right: 12px; }
    #expert_section .btn:hover { background: rgba(255, 255, 255, .04); color: #cbd5e1; }
    #expert_section .btn.active,
    #expert_section .btn:has(input:checked) {
      background: #19223a !important; color: #ffffff !important;
      box-shadow: inset 3px 0 0 #4fb3f6;
    }
    #expert_side .accordion { --bs-accordion-bg: transparent; }
    #expert_side .accordion-item {
      background: transparent !important; border: none;
      border-top: 1px solid rgba(255, 255, 255, .08);
      border-radius: 0 !important; box-shadow: none; margin: 22px 0 0;
    }
    #expert_side .accordion-button,
    #expert_side .accordion-button:not(.collapsed) {
      background: transparent !important; color: #cbd5e1;
      font-size: 0.95rem; font-weight: 600; padding: 14px 24px;
    }
    #expert_side .accordion-button::after { filter: invert(1) opacity(.6); }
    #expert_side .accordion-icon { color: #4fb3f6; font-size: 1em; }
    #expert_side .accordion-body { background: transparent !important; margin: 0; padding: 4px 24px 16px; }
    #expert_side .control-label { font-size: 0.75rem; font-weight: 600; color: #8b9bb8; letter-spacing: .5px; }
    #expert_side .shiny-input-container { margin-bottom: 14px !important; }
    #expert_side .shiny-options-group { flex-direction: row !important; gap: 20px; }
    #expert_side .checkbox label,
    #expert_side .checkbox span { color: #cbd5e1 !important; font-size: 0.9rem !important; }
    #expert_side input[type='checkbox'] { accent-color: #4fb3f6; }
    #expert_side .irs--shiny .irs-line { background: #1f2a44; border: none; }
    #expert_side .irs--shiny .irs-bar,
    #expert_side .irs--shiny .irs-from,
    #expert_side .irs--shiny .irs-to { background: #4fb3f6; color: #0b1120; }
    #expert_side .irs--shiny .irs-min,
    #expert_side .irs--shiny .irs-max { background: rgba(255, 255, 255, .08); color: #8b9bb8; }
    #expert_side .irs--shiny .irs-grid-text { color: #8b9bb8; }
    #ex_reset { font-size: 0.8rem; color: #8b9bb8; text-decoration: none; }
    #ex_reset:hover { color: #4fb3f6; }
    #expert_side .accordion-button:focus,
    #expert_side .accordion-button:not(.collapsed) { box-shadow: none !important; }
    #expert_side .accordion-collapse { border-top: none !important; }
    .navbar-nav:has(.nav-link.active[data-value='Expert']) { visibility: hidden; }
    body:has(.tab-pane[data-value='Expert'].active) .navbar { display: none !important; }
    /* Expert content: flush with sidebar and top */
    .ex-layout > .main { padding: 0 !important; position: relative; }
    .ex-layout .expert-dashboard {
      max-width: none !important; margin: 0 !important; border: none !important;
      padding: 0 40px 40px !important;
    }
    /* Dark title bar; the Basic/Expert toggle sits inside it */
    .ex-layout .dashboard-header {
      display: flex; flex-direction: column; justify-content: center;
      height: 112px; margin: 0 -40px 28px !important;
      padding: 0 280px 0 40px !important;
      background: #111a2e; border-bottom: none !important;
    }
    .ex-layout .dashboard-header h2 { color: #ffffff !important; }
    .ex-layout .dashboard-header p { color: #8b9bb8 !important; }
    .ex-layout .dashboard-header { position: relative; }
    .ex-mode {
      position: absolute; top: 50%; right: 40px; z-index: 20;
      transform: translateY(-50%);
    }
    /* Dark version of the toggle, only inside Expert */
    #mode2 .btn-group-container-sw {
      background: #0b1120 !important;
      border: 1px solid rgba(255, 255, 255, .14) !important;
      box-shadow: none !important;
    }
    #mode2 .btn { background: transparent !important; color: #8b9bb8 !important; }
    #mode2 .btn.active,
    #mode2 .btn:has(input:checked),
    #mode2 .btn-check:checked + .btn {
      background: #1e3a8a !important; color: #ffffff !important;
    }
  ")),
  
  # ----------------------------------------------------------
  # SIDEBAR FILTERS
  # ----------------------------------------------------------
  sidebar = sidebar(
    id = "filters",
    open = "closed",
    width = 300,
    
    div(
      class = "filter-head",
      span(bs_icon("funnel"), " Filters"),
      actionLink("reset_filters", tagList(bs_icon("arrow-counterclockwise"), " Reset"))
    ),
    
    accordion(
      open = TRUE,
      accordion_panel(
        title = "Sex", icon = bs_icon("gender-male"),
        checkboxGroupInput("sex", NULL, choices = c("Male" = 1, "Female" = 2), selected = c(1, 2))
      ),
      accordion_panel(
        title = "Race", icon = bs_icon("people"),
        checkboxGroupInput("race", NULL, choices = c("White" = 1, "Non-white" = 2), selected = c(1, 2))
      ),
      accordion_panel(
        title = "Age", icon = bs_icon("calendar3"),
        sliderInput("age", NULL, min = 21, max = 90, value = c(21, 90))
      )
    ),
    div(class = "sidebar-heart", bs_icon("heart-pulse"))
  )
)


# ============================================================
# 4. SERVER
# ============================================================

server <- function(input, output, session) {
  
  # ----------------------------------------------------------
  # COMMON FILTERED DATA
  # ----------------------------------------------------------
  
  filtered_data <- reactive({
    
    dig %>%
      filter(
        SEX %in% as.numeric(input$sex),
        RACE %in% as.numeric(input$race),
        AGE >= input$age[1],
        AGE <= input$age[2]
      )
    
  })
  
  standard_tabs <- c("Overview", "Patients", "Did it help?", "Who benefited?")
  
  expert_tabs <- "Expert"
  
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
      selected = if (expert) "Expert" else "Overview"
    )
  }
  
  expert_data <- reactive({
    dig %>%
      filter(
        SEX %in% as.numeric(input$ex_sex),
        RACE %in% as.numeric(input$ex_race),
        AGE >= input$ex_age[1],
        AGE <= input$ex_age[2]
      )
  })
  
  observeEvent(input$mode, {
    update_navigation(input$mode == "Expert")
  })
  
  observeEvent(input$reset_filters, {
    updateCheckboxGroupInput(session, "sex", selected = c(1, 2))
    updateCheckboxGroupInput(session, "race", selected = c(1, 2))
    updateSliderInput(session, "age", value = c(21, 90))
  })
  observeEvent(input$go_page, {
    nav_select("main_nav", input$go_page)
  })
  
  observeEvent(input$go_expert, {
    updateRadioGroupButtons(session, "mode", selected = "Expert")
  })
  
  # Sidebar: locked on Overview and in Expert, open on the three Basic pages
  observeEvent(input$main_nav, {
    if (input$main_nav %in% c("Overview", "Expert")) {
      toggle_sidebar("filters", open = FALSE)
      shinyjs::hide(selector = ".collapse-toggle")
    } else {
      toggle_sidebar("filters", open = TRUE)
      shinyjs::show(selector = ".collapse-toggle")
    }
  })
  
  # Expert sidebar navigation
  observeEvent(input$expert_section, {
    nav_select("expert_pages", input$expert_section)
    # Move the Basic/Expert toggle into this page's title bar
    shinyjs::runjs(sprintf(
      "var t = document.querySelector('.ex-mode');
       var h = document.querySelector(\".tab-pane[data-value='%s'] .dashboard-header\");
       if (t && h) h.appendChild(t);",
      input$expert_section
    ))
  })
  
  # Expert filters reset
  observeEvent(input$ex_reset, {
    updateCheckboxGroupInput(session, "ex_sex", selected = c(1, 2))
    updateCheckboxGroupInput(session, "ex_race", selected = c(1, 2))
    updateSliderInput(session, "ex_age", value = c(21, 90))
  })
  
  # Second Basic/Expert toggle shown in Expert mode
  observeEvent(input$mode2, {
    updateRadioGroupButtons(session, "mode", selected = input$mode2)
  }, ignoreInit = TRUE)
  
  observeEvent(input$mode, {
    updateRadioGroupButtons(session, "mode2", selected = input$mode)
  }, ignoreInit = TRUE)
  
  
  # ----------------------------------------------------------
  # PATIENTS
  # ----------------------------------------------------------
  
  
  output$age_plot <- renderPlotly({
    filtered <- filtered_data()
    if (input$patient_chart == "Age") {
      Age <- filtered %>%
        ggplot( aes(x=AGE, fill=group)) +
        geom_histogram( color="#e9ecef", alpha=0.6, position = 'identity', binwidth = 5) +
        scale_fill_manual(values=c("#8ec5ff", "#1e3a8a")) +
        theme_ipsum() +
        coord_cartesian(xlim = c(20, 95)) +
        labs(title = "How old were the patients?",
             x = "Age (years)",
             y = "Number of patients",
             fill = "")
      ggplotly(Age) %>% style(hovertemplate = "Age: %{x}<br>Patients: %{y}<extra>%{fullData.name}</extra>")
    } else if (input$patient_chart == "BMI"){
      Bmi <- filtered %>%
        ggplot( aes(x=BMI, fill=group)) +
        geom_histogram( color="#e9ecef", alpha=0.6, position = 'identity', binwidth = 2, na.rm = TRUE) +
        scale_fill_manual(values=c("#8ec5ff", "#1e3a8a")) +
        theme_ipsum() +
        coord_cartesian(xlim = c(10, 60)) +
        labs(title = "Body weight of the patients",
             x = "BMI (kg/m²)",
             y = "Number of patients",
             fill = "")
      ggplotly(Bmi) %>% style(hovertemplate = "BMI: %{x}<br>Patients: %{y}<extra>%{fullData.name}</extra>")
    } else if (input$patient_chart == "Heart rate"){ 
      HR <- filtered %>%
        ggplot( aes(x=HEARTRTE, fill=group)) +
        geom_histogram( color="#e9ecef", alpha=0.6, position = 'identity', binwidth = 5, na.rm = TRUE) +
        scale_fill_manual(values=c("#8ec5ff", "#1e3a8a")) +
        theme_ipsum() +
        coord_cartesian(xlim = c(30, 160)) +
        labs(title = "What were the patients' heart rates?",
             x = "Heart rate (beats/min)",
             y = "Number of patients",
             fill = "")
      ggplotly(HR) %>% style(hovertemplate = "Heart rate: %{x} bpm<br>Patients: %{y}<extra>%{fullData.name}</extra>")
    }else if (input$patient_chart == "Blood pressure"){
      BP <- ggplot(filtered) +
        geom_histogram( aes(x = SYSBP, y = after_stat(count), fill= group), color="#e9ecef",alpha = 0.6, position = 'identity', binwidth = 10, na.rm = TRUE) +
        geom_histogram( aes(x = DIABP, y = -after_stat(count), fill= group), color="#e9ecef", alpha = 0.6, position = 'identity', binwidth = 10, na.rm = TRUE) +
        theme_ipsum() +
        labs(title = "Blood pressure was almost identical in both groups",
             x = "Blood pressure(mmHg)",
             y = "Number of patients",
             fill = "") +
        scale_fill_manual(values = c("#8ec5ff", "#1e3a8a")) +
        annotate("text", x = 190, y = 300, label = "Systolic") +
        annotate("text", x = 40, y = -300, label = "Diastolic") +
        scale_y_continuous(labels = abs)
      BP
    }else if (input$patient_chart == "Race"){
      filtered$race <- factor(filtered$RACE, levels = c(1, 2), labels = c("White", "Non-white"))
      Race <- ggplot(filtered, aes(x = race, fill = group)) +
        geom_bar(position = "dodge", color = "#e9ecef", width = 0.4) +
        coord_flip() +
        scale_fill_manual(values = c("#8ec5ff", "#1e3a8a")) +
        theme_ipsum() + theme(legend.position = "bottom") +
        guides(fill = guide_legend(reverse = TRUE)) +
        labs(title = "Ethnic background of the patients",
             x = "",
             y = "Number of patients",
             fill = "")
      ggplotly(Race) %>% style(hovertemplate = "%{y}<br>Patients: %{x}<extra>%{fullData.name}</extra>")
    }else if (input$patient_chart == "Medical history"){
      history <- filtered %>%
        group_by(group) %>%
        summarise(
          `Prior heart attack`  = mean(PREVMI,   na.rm = TRUE) * 100,
          `Angina`              = mean(ANGINA,   na.rm = TRUE) * 100,
          `Diabetes`            = mean(DIABETES, na.rm = TRUE) * 100,
          `High blood pressure` = mean(HYPERTEN, na.rm = TRUE) * 100
        )
      history_long <- history %>%
        pivot_longer(cols = -group, names_to = "condition", values_to = "percent")
      
      History <- ggplot(history_long, aes(x = reorder(condition, percent), y = percent, fill = group)) +
        geom_col(position = "dodge", color = "#e9ecef", width = 0.4) +
        coord_flip() +
        scale_fill_manual(values = c("#8ec5ff", "#1e3a8a")) +
        theme_ipsum() +
        theme(legend.position = "bottom") +
        guides(fill = guide_legend(reverse = TRUE)) +
        labs(title = "Medical history of the patients",
             x = "",
             y = "Percentage of patients (%)",
             fill = "")
      ggplotly(History) %>% style(hovertemplate = "%{y}<br>%{x:.1f}% of patients<extra>%{fullData.name}</extra>")  }  
  })
  
 
  # ----------------------------------------------------------
  # DID IT HELP?
  # ----------------------------------------------------------
  
  output$effect_plot <- renderPlotly({
    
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
      
      ggplotly(ggplot(
        effect_long,
        aes(x = outcome, y = percent, fill = group)
      ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        geom_bar(
          position = position_dodge(width = 0.6),
          stat = "identity",
          color = "#e9ecef",
          width = 0.4
        ) +
        scale_fill_manual(
          values = c("#8ec5ff", "#1e3a8a")
        ) +
        theme_ipsum() +
        theme(
          legend.position = "bottom"
        ) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        labs(
          title = "Same survival, fewer hospital stays",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )) %>% style(hovertemplate = "%{x}<br>%{y:.1f}% of patients<extra>%{fullData.name}</extra>")
      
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
      
      ggplotly(ggplot(
        by_year_long,
        aes(x = time, y = percent, fill = group)
      ) +
        geom_bar(
          position = position_dodge(width = 0.6),
          stat = "identity",
          color = "#e9ecef",
          width = 0.6
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(
          values = c("#8ec5ff", "#1e3a8a")
        ) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        theme_ipsum() +
        theme(
          legend.position = "bottom"
        ) +
        labs(
          title = "Did digoxin help?",
          subtitle = "Died or hospitalised for heart failure, over time",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )) %>% style(hovertemplate = "%{x}<br>%{y:.1f}% of patients<extra>%{fullData.name}</extra>")
    }
    
  })
  
  
  # ----------------------------------------------------------
  # WHO BENEFITED?
  # ----------------------------------------------------------
  
  output$benefit_plot <- renderPlotly({
    
    filtered <- filtered_data()
    
    if (input$benefit_chart == "By age") {
      
      benefit <- filtered %>%
        group_by(age_group, group, .drop = FALSE) %>%
        summarise(
          percent = mean(DWHF, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      ggplotly(ggplot(
        benefit,
        aes(x = age_group, y = percent, fill = group)
      ) +
        geom_bar(
          position = position_dodge(width = 0.6),
          stat = "identity",
          color = "#e9ecef",
          width = 0.6
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(
          values = c("#8ec5ff", "#1e3a8a")
        ) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        scale_x_discrete(
          drop = FALSE
        ) +
        theme_ipsum() +
        theme(
          legend.position = "bottom"
        ) +
        labs(
          title = "Who benefited most?",
          subtitle = "Died or hospitalised for heart failure, by age group",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )) %>% style(hovertemplate = "%{x}<br>%{y:.1f}% of patients<extra>%{fullData.name}</extra>")
      
    } else if (input$benefit_chart == "By diabetes") {
      
      benefit_diab <- filtered %>%
        group_by(diabetes, group) %>%
        summarise(
          percent = mean(DWHF, na.rm = TRUE) * 100,
          .groups = "drop"
        )
      
      ggplotly(ggplot(
        benefit_diab,
        aes(x = diabetes, y = percent, fill = group)
      ) +
        geom_bar(
          position = position_dodge(width = 0.6),
          stat = "identity",
          color = "#e9ecef",
          width = 0.6
        ) +
        geom_text(
          aes(label = paste0(round(percent, 1), "%")),
          position = position_dodge(width = 0.6),
          vjust = -0.5
        ) +
        scale_fill_manual(
          values = c("#8ec5ff", "#1e3a8a")
        ) +
        scale_y_continuous(
          expand = expansion(mult = c(0, 0.1))
        ) +
        theme_ipsum() +
        theme(
          legend.position = "bottom"
        ) +
        labs(
          title = "Who benefited most?",
          subtitle = "Died or hospitalised for heart failure, by diabetes",
          x = "",
          y = "Percentage of patients (%)",
          fill = ""
        )) %>% style(hovertemplate = "%{x}<br>%{y:.1f}% of patients<extra>%{fullData.name}</extra>")
    }
    
  })
  
  
  # ==========================================================
  # EXPERT MODE: KPIs
  # ==========================================================
  
  output$kpi_patients <- renderText({
    format(nrow(expert_data()), big.mark = ",")
  })
  
  output$kpi_hospitalisations <- renderText({
    
    d <- expert_data()
    
    n <- sum(d$HOSP == 1, na.rm = TRUE)
    den <- sum(!is.na(d$HOSP))
    
    if (den == 0) {
      return("Not available")
    }
    
    paste0(
      format(n, big.mark = ","), " (", round(100 * n / den, 1), "%)"
    )
    
  })
  
  output$kpi_mortality <- renderText({
    fmt_pct(safe_percent(expert_data()$DEATH))
  })
  
  output$kpi_complete <- renderText({
    
    d <- expert_data()
    
    if (nrow(d) == 0) {
      return("Not available")
    }
    
    fmt_pct(mean(complete.cases(d)) * 100)
    
  })
  
  
  # ==========================================================
  # EXPERT MODE: BASELINE TABLES
  # ==========================================================
  
  output$expert_characteristics <- renderTable({
    
    d <- expert_data()
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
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
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    demo <- function(v, label, vals, labs) {
      
      z <- factor(d[[v]], levels = vals, labels = labs)
      
      as.data.frame(
        table(Treatment = d$group, Category = z, useNA = "ifany")
      ) |>
        mutate(Variable = label) |>
        select(Variable, Treatment, Category, Patients = Freq)
      
    }
    
    bind_rows(
      demo("SEX", "Sex", c(1, 2), c("Male", "Female")),
      demo("RACE", "Race", c(1, 2), c("White", "Non-white")),
      demo("DIABETES", "Diabetes", c(0, 1), c("No", "Yes")),
      demo("HYPERTEN", "Hypertension", c(0, 1), c("No", "Yes"))
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # Age pyramid: placebo on the left, digoxin on the right
  output$expert_age_plot <- renderPlotly({
    
    d <- expert_data() |>
      filter(!is.na(AGE), !is.na(group)) |>
      mutate(
        Age_band = cut(
          AGE, breaks = seq(20, 100, 5),
          right = FALSE, include.lowest = TRUE
        )
      ) |>
      filter(!is.na(Age_band)) |>
      count(Age_band, group, name = "Patients") |>
      complete(Age_band, group, fill = list(Patients = 0)) |>
      mutate(Plot_count = ifelse(group == "Placebo", -Patients, Patients))
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    m <- max(d$Patients) * 1.1
    ticks <- pretty(c(-m, m))
    
    plot_ly(
      grow_data(as.data.frame(d), "Plot_count"),
      x = ~shown, y = ~Age_band, color = ~group, frame = ~step,
      type = "bar", orientation = "h", colors = treatment_colours,
      text = ~Patients,
      hovertemplate = paste0(
        "Age: %{y}<br>Patients: %{text}<extra>%{fullData.name}</extra>"
      )
    ) |>
      layout(
        barmode = "overlay",
        xaxis = list(
          title = "Patients (Placebo to the left)",
          range = c(-m, m),
          tickvals = ticks,
          ticktext = abs(ticks)
        ),
        yaxis = list(title = "Age group", autorange = "reversed"),
        legend = list(orientation = "h", y = -0.25)
      ) |>
      plotly_layout() |>
      finish_animated()
    
  })
  
  
  # Average BMI by age band. The lines draw themselves left to right
  output$expert_bmi_plot <- renderPlotly({
    
    s <- expert_data() |>
      filter(!is.na(BMI), !is.na(AGE), !is.na(group)) |>
      mutate(
        Age_band = cut(
          AGE, breaks = seq(20, 100, 10),
          right = FALSE, include.lowest = TRUE
        )
      ) |>
      filter(!is.na(Age_band)) |>
      group_by(Age_band, group) |>
      summarise(Mean_BMI = mean(BMI, na.rm = TRUE), .groups = "drop")
    
    validate(need(nrow(s) > 0, "No patients match the selected filters."))
    
    s$Age_band <- droplevels(s$Age_band)
    s$idx <- as.integer(s$Age_band)
    
    plot_ly(
      reveal_data(as.data.frame(s), "idx"),
      x = ~Age_band, y = ~Mean_BMI, color = ~group, frame = ~step,
      type = "scatter", mode = "lines+markers", colors = treatment_colours,
      line = list(width = 3), marker = list(size = 9),
      hovertemplate = paste0(
        "Age %{x}<br>Mean BMI: %{y:.1f}<extra>%{fullData.name}</extra>"
      )
    ) |>
      layout(
        xaxis = list(
          title = "Age group",
          categoryorder = "array",
          categoryarray = levels(s$Age_band)
        ),
        yaxis = list(
          title = "Mean BMI (kg/m²)",
          range = c(min(s$Mean_BMI) - 1, max(s$Mean_BMI) + 1)
        ),
        legend = list(orientation = "h", y = -0.25)
      ) |>
      plotly_layout() |>
      finish_animated()
    
  })
  
  
  # Share of each group by sex, race, diabetes and hypertension
  output$expert_demographic_plot <- renderPlotly({
    
    validate(need(nrow(expert_data()) > 0, "No patients match the selected filters."))
    
    s <- expert_data() |>
      group_by(group) |>
      summarise(
        Male = mean(SEX == 1, na.rm = TRUE) * 100,
        White = mean(RACE == 1, na.rm = TRUE) * 100,
        Diabetes = mean(DIABETES == 1, na.rm = TRUE) * 100,
        Hypertension = mean(HYPERTEN == 1, na.rm = TRUE) * 100,
        .groups = "drop"
      ) |>
      pivot_longer(-group, names_to = "Characteristic", values_to = "Percentage")
    
    s$lab <- paste0(round(s$Percentage, 1), "%")
    
    animated_bars(
      s, "Characteristic", "Percentage",
      horizontal = TRUE,
      value_title = "Patients (%)",
      label_col = "lab",
      value_range = c(0, 110)
    )
    
  })
  
  
  # ==========================================================
  # EXPERT MODE: OUTCOME SUMMARIES
  # ==========================================================
  
  output$expert_treatment_table <- renderTable({
    
    d <- expert_data()
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    bind_rows(
      
      lapply(
        
        names(outcome_variables),
        
        function(label) {
          
          v <- outcome_variables[[label]]
          
          d |>
            filter(!is.na(group), !is.na(.data[[v]])) |>
            group_by(group) |>
            summarise(
              Outcome = label,
              Patients = n(),
              Events = sum(.data[[v]] == 1),
              `Percentage (%)` = round(mean(.data[[v]] == 1) * 100, 2),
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
  effect_summary <- function(d, label, variable) {
    
    z <- d |>
      filter(!is.na(group), !is.na(.data[[variable]]))
    
    n0 <- sum(z$group == "Placebo")
    n1 <- sum(z$group == "Digoxin")
    
    e0 <- sum(z$group == "Placebo" & z[[variable]] == 1)
    e1 <- sum(z$group == "Digoxin" & z[[variable]] == 1)
    
    p0 <- if (n0 > 0) e0 / n0 else NA_real_
    p1 <- if (n1 > 0) e1 / n1 else NA_real_
    
    ci_rd <- tryCatch(
      prop.test(c(e1, e0), c(n1, n0), correct = FALSE)$conf.int,
      error = function(e) c(NA_real_, NA_real_)
    )
    
    rr <- if (is.finite(p0) && is.finite(p1) && p0 > 0) {
      p1 / p0
    } else {
      NA_real_
    }
    
    ci_rr <- if (e0 > 0 && e1 > 0 && n0 > e0 && n1 > e1) {
      
      se <- sqrt(1 / e1 - 1 / n1 + 1 / e0 - 1 / n0)
      
      exp(log(rr) + c(-1, 1) * 1.96 * se)
      
    } else {
      
      c(NA_real_, NA_real_)
      
    }
    
    data.frame(
      
      Outcome = label,
      
      `Risk difference: Digoxin - Placebo (percentage points)` =
        if (is.finite(p0) && is.finite(p1)) {
          round(100 * (p1 - p0), 2)
        } else {
          NA
        },
      
      `95% CI for risk difference` =
        if (all(is.finite(ci_rd))) {
          paste0(round(100 * ci_rd[1], 2), " to ", round(100 * ci_rd[2], 2))
        } else {
          "Not estimable"
        },
      
      `Relative risk` =
        if (is.finite(rr)) round(rr, 3) else NA,
      
      `95% CI for relative risk` =
        if (all(is.finite(ci_rr))) {
          paste0(round(ci_rr[1], 3), " to ", round(ci_rr[2], 3))
        } else {
          "Not estimable"
        },
      
      check.names = FALSE
      
    )
    
  }
  
  
  effect_table <- function(d) {
    
    bind_rows(
      lapply(
        names(outcome_variables),
        function(label) {
          effect_summary(d, label, outcome_variables[[label]])
        }
      )
    )
    
  }
  
  
  output$expert_effect_table <- renderTable({
    
    d <- expert_data()
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    effect_table(d)
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  output$expert_effect_overview <- renderTable({
    
    d <- expert_data()
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    effect_table(d)
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # OUTCOME PLOT FUNCTION
  make_outcome_plot <- function(d) {
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    s <- bind_rows(
      lapply(
        names(outcome_variables),
        function(label) {
          v <- outcome_variables[[label]]
          d |>
            filter(!is.na(group), !is.na(.data[[v]])) |>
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
    
    s$lab <- paste0(round(s$Percentage, 1), "%")
    s$hov <- paste0(
      round(s$Percentage, 1), "% (", s$Events, "/", s$Total, " patients)"
    )
    
    animated_bars(
      s, "Outcome", "Percentage",
      value_title = "Patients with outcome (%)",
      label_col = "lab", hover_col = "hov"
    )
    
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
    
    failed_row <- function(label, msg) {
      data.frame(
        Test = label,
        Statistic = NA,
        df = NA,
        `p-value` = NA,
        Interpretation = msg,
        check.names = FALSE
      )
    }
    
    chi_row <- function(v, label) {
      
      z <- d |>
        filter(!is.na(group), !is.na(.data[[v]]))
      
      tab <- table(z$group, z[[v]])
      
      if (nrow(tab) < 2 || ncol(tab) < 2) {
        return(failed_row(label, "Insufficient categories"))
      }
      
      test <- tryCatch(
        suppressWarnings(chisq.test(tab)),
        error = function(e) NULL
      )
      
      if (is.null(test)) {
        return(failed_row(label, "Test could not be calculated"))
      }
      
      data.frame(
        Test = label,
        Statistic = round(unname(test$statistic), 3),
        df = unname(test$parameter),
        `p-value` = signif(test$p.value, 4),
        Interpretation = ifelse(test$p.value < .05, "p < 0.05", "p ≥ 0.05"),
        check.names = FALSE
      )
      
    }
    
    t_row <- function(v, label) {
      
      z <- d |>
        filter(!is.na(group), !is.na(.data[[v]]))
      
      test <- tryCatch(
        t.test(z[[v]] ~ z$group),
        error = function(e) NULL
      )
      
      if (is.null(test)) {
        return(failed_row(label, "Test could not be calculated"))
      }
      
      data.frame(
        Test = label,
        Statistic = round(unname(test$statistic), 3),
        df = round(unname(test$parameter), 2),
        `p-value` = signif(test$p.value, 4),
        Interpretation = ifelse(test$p.value < .05, "p < 0.05", "p ≥ 0.05"),
        check.names = FALSE
      )
      
    }
    
    bind_rows(
      chi_row("HOSP", "Chi-square: treatment vs hospitalisation"),
      chi_row("DEATH", "Chi-square: treatment vs mortality"),
      t_row("AGE", "Welch t-test: age"),
      t_row("BMI", "Welch t-test: BMI")
    )
    
  }
  
  output$expert_tests_table <- renderTable({
    make_test_table(expert_data())
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  output$expert_tests_overview <- renderTable({
    make_test_table(expert_data())
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  # P-VALUE PLOT
  output$expert_pvalue_plot <- renderPlotly({
    
    d <- expert_data()
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    pvals <- c(
      "Mortality" = tryCatch(
        chisq.test(table(d$group, d$DEATH))$p.value,
        error = function(e) NA_real_
      ),
      "Hospitalisation" = tryCatch(
        chisq.test(table(d$group, d$HOSP))$p.value,
        error = function(e) NA_real_
      ),
      "Age difference" = tryCatch(
        t.test(AGE ~ group, data = d)$p.value,
        error = function(e) NA_real_
      ),
      "BMI difference" = tryCatch(
        t.test(BMI ~ group, data = d)$p.value,
        error = function(e) NA_real_
      )
    )
    
    z <- data.frame(
      Test = names(pvals),
      P_value = as.numeric(pvals)
    ) |>
      filter(is.finite(P_value)) |>
      arrange(P_value) |>
      mutate(
        Significance = ifelse(P_value < .05, "p < 0.05", "p ≥ 0.05"),
        Label = format(signif(P_value, 3), scientific = FALSE)
      )
    
    validate(
      need(nrow(z) > 0, "No valid statistical tests could be calculated.")
    )
    
    z$Test <- factor(z$Test, levels = z$Test)
    
    plot_ly(
      grow_data(z, "P_value"),
      x = ~shown, y = ~Test, color = ~Significance, frame = ~step,
      type = "bar", orientation = "h",
      colors = c("p < 0.05" = signif_col, "p ≥ 0.05" = neutral_col),
      text = ~Label,
      hovertemplate = "%{y}<br>p = %{text}<extra></extra>"
    ) |>
      layout(
        xaxis = list(title = "P-value", range = c(0, 1)),
        yaxis = list(title = "", autorange = "reversed"),
        shapes = list(list(
          type = "line", x0 = .05, x1 = .05, y0 = 0, y1 = 1, yref = "paper",
          line = list(color = "#555", dash = "dash", width = 1.5)
        )),
        annotations = list(list(
          x = .05, y = 1, yref = "paper", text = "p = 0.05",
          showarrow = FALSE, xanchor = "left", yanchor = "bottom",
          font = list(size = 11, color = "#555")
        )),
        legend = list(orientation = "h", y = -0.3)
      ) |>
      plotly_layout() |>
      finish_animated()
    
  })
  
  
  # ==========================================================
  # EXPERT MODE: SUBGROUPS
  # ==========================================================
  
  subgroup_plot <- function(d, variable, title, x_title) {
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    s <- d |>
      filter(
        !is.na(.data[[variable]]),
        !is.na(group),
        !is.na(DWHF)
      ) |>
      group_by(.data[[variable]], group) |>
      summarise(
        Patients = n(),
        Events = sum(DWHF == 1),
        Percentage = mean(DWHF == 1) * 100,
        .groups = "drop"
      )
    
    names(s)[1] <- "Subgroup"
    
    s$lab <- paste0(round(s$Percentage, 1), "%")
    s$hov <- paste0(
      round(s$Percentage, 1), "% (", s$Events, "/", s$Patients, " patients)"
    )
    
    animated_bars(
      s, "Subgroup", "Percentage",
      cat_title = x_title,
      value_title = "Patients with outcome (%)",
      label_col = "lab", hover_col = "hov"
    )
    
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
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    data.frame(
      Variable = names(d),
      `Missing values` = colSums(is.na(d)),
      `Missing (%)` = round(colMeans(is.na(d)) * 100, 2),
      check.names = FALSE
    ) |>
      arrange(desc(`Missing values`))
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  output$expert_missing_plot <- renderPlotly({
    
    d <- expert_data()
    
    validate(need(nrow(d) > 0, "No patients match the selected filters."))
    
    s <- data.frame(
      Variable = names(d),
      Missing = colSums(is.na(d)),
      Missing_Percentage = colMeans(is.na(d)) * 100
    ) |>
      filter(Missing > 0) |>
      arrange(Missing_Percentage)
    
    if (!nrow(s)) {
      
      return(
        plot_ly() |>
          layout(
            title = "No missing values found",
            paper_bgcolor = "rgba(0,0,0,0)",
            plot_bgcolor = "rgba(0,0,0,0)",
            font = list(color = "#333")
          )
      )
      
    }
    
    s$Variable <- factor(s$Variable, levels = s$Variable)
    s$Label <- paste0(round(s$Missing_Percentage, 1), "%")
    
    plot_ly(
      grow_data(s, "Missing_Percentage"),
      x = ~shown, y = ~Variable, frame = ~step,
      type = "bar", orientation = "h",
      marker = list(color = accent_teal),
      text = ~Label,
      hovertemplate = "%{y}<br>Missing: %{text}<extra></extra>"
    ) |>
      layout(
        xaxis = list(
          title = "Missing values (%)",
          range = c(0, max(s$Missing_Percentage) * 1.15)
        ),
        yaxis = list(title = ""),
        showlegend = FALSE,
        margin = list(l = 110, r = 35)
      ) |>
      plotly_layout() |>
      finish_animated()
    
  })
  
  
  # ==========================================================
  # EXPERT MODE: SURVIVAL READINESS
  # Deliberately no Kaplan-Meier until censoring time is verified
  # ==========================================================
  
  output$expert_survival_check <- renderTable({
    
    d <- expert_data()
    
    vars <- c("DEATH", "DEATHDAY", "DWHF", "DWHFDAYS")
    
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
        function(v) sum(!is.na(d[[v]])),
        integer(1)
      ),
      Meaning_to_confirm = meanings,
      check.names = FALSE
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  
  output$expert_followup_table <- renderTable({
    
    d <- expert_data()
    
    vars <- intersect(c("DEATHDAY", "DWHFDAYS"), names(d))
    
    bind_rows(
      
      lapply(
        
        vars,
        
        function(v) {
          
          x <- d[[v]]
          
          data.frame(
            Variable = v,
            Non_missing = sum(!is.na(x)),
            Missing = sum(is.na(x)),
            Minimum = if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE),
            Median = if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE),
            Maximum = if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
          )
          
        }
        
      )
      
    )
    
  }, striped = TRUE, bordered = TRUE, spacing = "s")
}


# ============================================================
# 5. RUN THE APPLICATION
# ============================================================

shinyApp(ui = ui, server = server)