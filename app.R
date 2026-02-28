# ============================================================================
# DCEA-India: Distributional Cost-Effectiveness Analysis Platform
# Version: 2.0.0-prototype
# Author: Abhijit Pakhare, RRC-HTA AIIMS Bhopal
# Framework: Cookson R, Griffin S, Norheim OF et al. (OUP Handbook)
# ============================================================================

# --- Dependencies ---
# Required packages (installed automatically on shinyapps.io)
# "shiny", "shinydashboard", "shinyjs", "shinyWidgets",
# "tidyverse", "data.table", "readxl", "writexl",
# "ggplot2", "plotly", "DT", "markdown"

library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyWidgets)
library(tidyverse)
library(data.table)
library(readxl)
library(writexl)
library(ggplot2)
library(plotly)
library(DT)

# --- Source modules ---
source("data/india_health_data.R")
source("R/dcea_engine.R")
source("R/inequality_measures.R")

# ============================================================================
# UI
# ============================================================================
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = span(
      "DCEA-India",
      style = "font-weight:700; font-size:18px;"
    ),
    titleWidth = 280,
    tags$li(class = "dropdown",
            tags$span(style = "color:#ecf0f1; padding:15px; font-size:12px;",
                      "v2.0-prototype | RRC-HTA, AIIMS Bhopal"))
  ),

  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "main_tabs",
      menuItem("Home", tabName = "home", icon = icon("home")),
      menuItem("Inequality Explorer", tabName = "inequality", icon = icon("balance-scale"),
               badgeLabel = "HEAT", badgeColor = "aqua"),
      hr(style = "border-color:#4a6785; margin:5px 15px;"),
      menuItem("1. Indian Data Browser", tabName = "data_browser", icon = icon("database")),
      menuItem("2. Define Subgroups", tabName = "subgroups", icon = icon("users")),
      menuItem("3. Baseline Health", tabName = "baseline", icon = icon("heartbeat")),
      menuItem("4. Intervention", tabName = "intervention", icon = icon("prescription")),
      menuItem("5. Parameters", tabName = "parameters", icon = icon("sliders-h")),
      menuItem("6. Run DCEA", tabName = "run_dcea", icon = icon("play-circle")),
      menuItem("7. Results & Equity", tabName = "results", icon = icon("chart-bar")),
      menuItem("8. Report", tabName = "report", icon = icon("file-alt")),
      hr(style = "border-color:#4a6785; margin:5px 15px;"),
      menuItem("Case Studies", tabName = "case_studies", icon = icon("book-open")),
      menuItem("About", tabName = "about", icon = icon("info-circle")),
      hr(style = "border-color:#4a6785; margin:5px 15px;"),
      menuItem("DCEA Tutorial", tabName = "tutorial", icon = icon("graduation-cap"),
               badgeLabel = "Learn", badgeColor = "green")
    )
  ),

  dashboardBody(
    useShinyjs(),

    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #f4f6f9; }
      .box-header { font-weight: 600; }
      .info-box-number { font-size: 20px; }
      .nav-tabs-custom>.tab-content { padding: 15px; }
      .tutorial-step { background: #eaf4fe; border-left: 4px solid #3498db;
                       padding: 15px; margin: 10px 0; border-radius: 4px; }
      .formula-box { background: #fefce8; border: 1px solid #eab308;
                     padding: 15px; border-radius: 6px; margin: 10px 0;
                     font-family: 'Courier New', monospace; }
      .data-source { font-size: 11px; color: #7f8c8d; font-style: italic; }
      .metric-highlight { background: #d4edda; padding: 8px 12px; border-radius: 4px;
                          display: inline-block; margin: 3px; font-weight: 600; }
      .metric-warn { background: #fff3cd; padding: 8px 12px; border-radius: 4px;
                     display: inline-block; margin: 3px; font-weight: 600; }
    "))),

    tabItems(

      # ====== HOME ======
      tabItem(tabName = "home",
        fluidRow(
          box(width = 12, status = "primary", solidHeader = TRUE,
              title = "DCEA-India: Equity-Informed Health Technology Assessment Toolkit",
              fluidRow(
                column(8,
                  h4("From Inequality Measurement to Decision-Support"),
                  p("This platform is India's first toolkit for Distributional Cost-Effectiveness Analysis,
                    analogous to WHO's HEAT but purpose-built for equity-informed HTA. It integrates national
                    survey data (NFHS-5, NSSO, SRS, GBD) with DCEA methodology developed at the Centre for
                    Health Economics, University of York."),
                  p("The platform has three integrated modules:"),
                  tags$ol(
                    tags$li(strong("Inequality Explorer:"), " Measure and visualize health inequalities across
                      Indian dimensions (wealth, caste, urban/rural, state) using standard inequality measures
                      — equiplots, concentration curves, Atkinson index, SII, and more."),
                    tags$li(strong("QALE Estimation:"), " Construct quality-adjusted life expectancy stratified
                      by equity-relevant subgroups from survey mortality data and GBD disability weights."),
                    tags$li(strong("DCEA Engine:"), " Evaluate how health interventions change inequality —
                      computing equity-weighted net health benefit, opportunity cost allocation, and the
                      Health Equity Impact Plane.")
                  ),
                  hr(),
                  h5("Workflow"),
                  p("Explore inequality\u2192  Define subgroups\u2192  Set baseline QALE\u2192  Enter intervention\u2192  Configure parameters  \u2192  Run DCEA  \u2192  Visualize equity-efficiency trade-offs  \u2192  Generate report")
                ),
                column(4,
                  wellPanel(style = "background:#eaf4fe;",
                    h5(icon("balance-scale"), " Inequality Explorer"),
                    p("HEAT-equivalent inequality measurement"),
                    h5(icon("database"), " Built-in Data"),
                    p("NFHS-5, NSSO 75th, SRS, GBD 2021"),
                    h5(icon("calculator"), " Full DCEA Pipeline"),
                    p("NHB, equity weights, Atkinson index, HEIP"),
                    h5(icon("graduation-cap"), " Tutorials & Case Studies"),
                    p("8 published Indian CEA studies")
                  )
                )
              )
          )
        ),
        fluidRow(
          infoBox("Module 1", "Inequality Explorer", icon = icon("balance-scale"), color = "aqua", width = 3),
          infoBox("Module 2", "QALE Estimation", icon = icon("heartbeat"), color = "green", width = 3),
          infoBox("Module 3", "DCEA Engine", icon = icon("calculator"), color = "purple", width = 3),
          infoBox("Data", "NFHS-5 · NSSO · GBD", icon = icon("database"), color = "blue", width = 3)
        )
      ),

      # ====== INEQUALITY EXPLORER (HEAT-equivalent) ======
      tabItem(tabName = "inequality",
        fluidRow(
          box(width = 12, status = "info", solidHeader = TRUE,
              title = span(icon("balance-scale"), " Health Inequality Explorer"),
              p("Explore health inequalities across Indian dimensions — analogous to",
                tags$a(href="https://www.who.int/data/inequality-monitor/assessment_toolkit",
                       "WHO's HEAT toolkit", target="_blank"),
                "but with Indian survey data. Select an indicator and inequality dimension below."),
              p(class = "data-source", "Data sources: NFHS-5 (2019-21), NSSO 75th Round, SRS Life Tables, GBD 2021")
          )
        ),
        fluidRow(
          box(width = 4, status = "primary",
              title = "Settings",
              selectInput("ineq_indicator", "Health Indicator",
                choices = c(
                  "Under-5 Mortality Rate" = "u5mr",
                  "Infant Mortality Rate" = "imr",
                  "Neonatal Mortality Rate" = "nmr",
                  "Life Expectancy" = "le",
                  "Health-Adjusted Life Expectancy" = "hale",
                  "Hypertension Prevalence" = "htn",
                  "Diabetes Prevalence" = "diabetes",
                  "Tobacco Use" = "tobacco",
                  "Healthcare Utilisation (Public)" = "public_util",
                  "Out-of-Pocket Expenditure" = "oope"
                ), selected = "hale"),
              selectInput("ineq_dimension", "Inequality Dimension",
                choices = c(
                  "Wealth Quintile" = "wealth",
                  "Social Group (Caste)" = "caste",
                  "Urban/Rural" = "location",
                  "State" = "state"
                ), selected = "wealth"),
              sliderInput("ineq_epsilon", "Inequality Aversion (ε)",
                          min = 0, max = 5, value = 1, step = 0.25),
              actionButton("run_inequality", "Compute Inequality Measures",
                           icon = icon("calculator"),
                           class = "btn-primary btn-block",
                           style = "margin-top:15px;")
          ),
          box(width = 8, status = "info",
              title = "Summary Measures of Inequality",
              DT::DTOutput("ineq_summary_table"),
              br(),
              div(style = "background:#eaf4fe; padding:10px; border-radius:5px;",
                h5("Interpretation Guide"),
                p(tags$b("Simple measures"), " (Gap, Ratio): compare extreme groups only."),
                p(tags$b("Regression-based"), " (SII, RII): use all subgroups; ordered dimensions only."),
                p(tags$b("Concentration Index"), ": systematic relationship between health and socioeconomic rank."),
                p(tags$b("Atkinson Index"), ": inequality-aversion weighted; maps to DCEA equity weights."),
                p(tags$b("Theil Index"), ": decomposable; useful for between/within group analysis.")
              )
          )
        ),
        fluidRow(
          tabBox(width = 12, title = "Inequality Visualisations",
            tabPanel("Equiplot",
              plotly::plotlyOutput("ineq_equiplot", height = "450px"),
              p(class = "data-source", "Equiplot: each dot is a subgroup; horizontal line shows range. Inspired by WHO HEAT.")
            ),
            tabPanel("Bar Chart",
              plotly::plotlyOutput("ineq_barchart", height = "450px")
            ),
            tabPanel("Concentration Curve",
              plotly::plotlyOutput("ineq_conc_curve", height = "450px"),
              p(class = "data-source", "Concentration curve: departure from the 45° line indicates inequality. Below = pro-rich; above = pro-poor.")
            ),
            tabPanel("Atkinson Sensitivity",
              plotly::plotlyOutput("ineq_atkinson_sensitivity", height = "450px"),
              p(class = "data-source", "Shows how inequality increases with greater aversion to inequality (higher ε).")
            )
          )
        )
      ),

      # ====== TUTORIAL (moved to end) ======
      tabItem(tabName = "tutorial",
        fluidRow(
          box(width = 12, title = "DCEA Technical Tutorial",
              status = "success", solidHeader = TRUE,
              tabsetPanel(

                tabPanel("1. Foundations",
                  br(),
                  h4("From CEA to DCEA: Incorporating Equity"),
                  p("Standard cost-effectiveness analysis (CEA) evaluates interventions by comparing aggregate
                    incremental costs and health outcomes. The decision rule is simple: adopt if the Incremental
                    Cost-Effectiveness Ratio (ICER = \u0394C/\u0394E) falls below the willingness-to-pay threshold k.
                    This implicitly treats a QALY gained by anyone as equally valuable, regardless of who gains it."),
                  p("Distributional CEA (DCEA) extends this framework by disaggregating costs and effects across
                    equity-relevant population subgroups and applying social welfare functions that can reflect
                    societal preferences for reducing health inequality. DCEA was formalized by Cookson, Griffin,
                    Norheim and colleagues at the Centre for Health Economics, University of York."),
                  div(class = "tutorial-step",
                    h5("Core Question DCEA Answers"),
                    p("Given that an intervention changes both (a) the total amount of health and (b) how health
                      is distributed across groups, what is its overall social value when society cares about both
                      efficiency and equity?")
                  ),
                  h4("The Seven-Step DCEA Framework"),
                  p("Following Asaria et al. (2016) and the OUP Handbook (Cookson et al. 2020):"),
                  tags$ol(
                    tags$li(strong("Define equity-relevant subgroups"), " using socioeconomic stratifiers
                      (e.g., wealth quintile, caste, rural/urban). These are 'equity-relevant' because
                      health differences across them are considered unfair/avoidable (Sen 2002, Norheim 2009)."),
                    tags$li(strong("Estimate baseline lifetime health (QALE)"), " for each subgroup.
                      QALE = quality-adjusted life expectancy, combining mortality (life tables) and morbidity
                      (health-related quality of life weights). This establishes the 'starting position'."),
                    tags$li(strong("Estimate subgroup-specific intervention effects (\u0394E\u1d62)"), " in QALYs.
                      These may differ by subgroup due to differential prevalence, severity, access, adherence,
                      biological response, or coverage patterns."),
                    tags$li(strong("Estimate subgroup-specific costs (\u0394C\u1d62)"), " and allocate health opportunity
                      costs. The cost of funding an intervention displaces other healthcare; this displacement
                      falls differentially on subgroups depending on their reliance on publicly-funded services."),
                    tags$li(strong("Calculate Net Health Benefit (NHB)"), " per subgroup, accounting for both
                      the direct health gain and the opportunity cost of displaced healthcare."),
                    tags$li(strong("Apply equity weights"), " derived from a social welfare function (typically
                      Atkinson) parameterized by inequality aversion \u03b5. This produces equity-weighted NHB."),
                    tags$li(strong("Present results"), " on the Health Equity Impact Plane and across a range
                      of \u03b5 values so decision-makers can see trade-offs explicitly.")
                  ),
                  p(class = "data-source",
                    "Key references: Cookson et al. (2009) Health Econ Policy Law; Asaria et al. (2016) Med Decis Making;
                     Cookson, Griffin, Norheim & Culyer eds. (2020) OUP Handbook.")
                ),

                tabPanel("2. Mathematical Framework",
                  br(),
                  h4("Formal DCEA Model Specification"),

                  h5("2.1 Net Health Benefit"),
                  div(class = "formula-box",
                    p(strong("NHB\u1d62 = \u0394E\u1d62 - (\u0394C\u1d62 / k) - h\u1d52\u1d56\u1d56\u1d62")),
                    tags$ul(
                      tags$li("\u0394E\u1d62 = incremental health effect (QALYs) for subgroup i"),
                      tags$li("\u0394C\u1d62 = incremental cost (INR) for subgroup i"),
                      tags$li("k = cost-effectiveness threshold (INR/QALY)"),
                      tags$li("h\u1d52\u1d56\u1d56\u1d62 = health opportunity cost allocated to subgroup i")
                    ),
                    p("The threshold k converts monetary costs to health units (QALYs). Supply-side estimates
                      for India range from INR 25,000 (Ochalek et al. 2018) to INR 170,000 (1\u00d7 GDP per capita).
                      The choice of k materially affects NHB and should be subjected to sensitivity analysis.")
                  ),

                  h5("2.2 Opportunity Cost Allocation"),
                  div(class = "formula-box",
                    p(strong("h\u1d52\u1d56\u1d56\u1d62 = (\u03b1\u1d62 \u00b7 C_total / k) / \u03c0\u1d62")),
                    p("where \u03b1\u1d62 is the share of displaced health borne by subgroup i, and \u03c0\u1d62 is the population share."),
                    p("Four scenarios implemented:"),
                    tags$ul(
                      tags$li(strong("Uniform:"), " \u03b1\u1d62 = 1/n (equal per-capita displacement)"),
                      tags$li(strong("Proportional:"), " \u03b1\u1d62 \u221d public healthcare utilization share (NSSO 75th data)"),
                      tags$li(strong("Pro-poor:"), " \u03b1\u1d62 higher for poorer quintiles (they depend more on public system)"),
                      tags$li(strong("Pro-rich:"), " \u03b1\u1d62 higher for richer quintiles (if displacement falls on tertiary care)")
                    ),
                    p("In India, NSSO 75th Round shows 48.5% of poorest quintile uses public outpatient care vs.
                      15.2% of richest. The 'proportional' scenario is therefore the most empirically grounded default.")
                  ),

                  h5("2.3 Atkinson Inequality Index"),
                  div(class = "formula-box",
                    p(strong("A(\u03b5) = 1 - EDE(\u03b5) / \u03bc")),
                    p("For \u03b5 \u2260 1:  EDE = [\u03a3\u1d62 \u03c0\u1d62 \u00b7 h\u1d62^(1-\u03b5)]^(1/(1-\u03b5))"),
                    p("For \u03b5 = 1:  EDE = exp[\u03a3\u1d62 \u03c0\u1d62 \u00b7 ln(h\u1d62)]  (geometric mean)"),
                    p("Properties:"),
                    tags$ul(
                      tags$li("A \u2208 [0, 1]; A=0 means perfect equality"),
                      tags$li("\u03b5=0: EDE = arithmetic mean (utilitarian; inequality irrelevant)"),
                      tags$li("\u03b5=1: EDE = geometric mean (prioritarian)"),
                      tags$li("\u03b5\u21922: increasingly Rawlsian (focus on worst-off)"),
                      tags$li("\u03b5\u2192\u221e: EDE \u2192 min(h\u1d62) (maximin)"),
                      tags$li("The EDE is the level of health which, if enjoyed equally by all, would yield
                               the same social welfare as the actual unequal distribution.")
                    )
                  ),

                  h5("2.4 Equity Weights"),
                  div(class = "formula-box",
                    p(strong("w\u1d62 = h\u1d62^(-\u03b5) / \u03a3\u2c7c (\u03c0\u2c7c \u00b7 h\u2c7c^(-\u03b5))")),
                    p("These are the marginal social welfare weights: the rate at which social welfare
                      increases per unit of health gained by subgroup i. Lower baseline health \u2192 higher
                      weight (when \u03b5 > 0). At \u03b5=1, weight is inversely proportional to health level."),
                    p("Example: If Q1 QALE=43.5 and Q5 QALE=57.6, then at \u03b5=1:"),
                    p("w_Q1/w_Q5 = (57.6/43.5) = 1.32 (Q1 gains valued 32% more)")
                  ),

                  h5("2.5 Social Welfare & Equity-Weighted NHB"),
                  div(class = "formula-box",
                    p(strong("EW-NHB = \u03a3\u1d62 \u03c0\u1d62 \u00b7 w\u1d62 \u00b7 NHB\u1d62")),
                    p("Decision rule:"),
                    tags$ul(
                      tags$li("If EW-NHB > 0: intervention is socially desirable (incorporating equity preference)"),
                      tags$li("If EW-NHB > pop NHB: intervention favours disadvantaged groups"),
                      tags$li("If EW-NHB < pop NHB: gains are concentrated among better-off"),
                      tags$li("If EW-NHB < 0 but pop NHB > 0: efficient but inequitable")
                    )
                  )
                ),

                tabPanel("3. Indian Context & Data",
                  br(),
                  h4("Health Inequality in India: The Case for DCEA"),

                  p("India has among the steepest socioeconomic health gradients globally. The gap between
                    the poorest and richest wealth quintile is striking across every health indicator
                    measured by NFHS-5 (2019-21)."),

                  div(class = "tutorial-step",
                    h5("Key Gradients (NFHS-5)"),
                    p("Under-5 mortality: Q1 ~59 vs Q5 ~19 per 1000 (3.1\u00d7 ratio)"),
                    p("Estimated HALE gap: ~16.6 years between poorest and richest quintile"),
                    p("Institutional delivery: 78% (Q1) vs 98% (Q5)"),
                    p("Diabetes prevalence: 6-8% (Q1) vs 17-22% (Q5) [reverse gradient]"),
                    p("Catastrophic health expenditure (>10%): 28.5% (Q1) vs 8.2% (Q5)"),
                    p("Public hospital utilization: 48.5% (Q1) vs 15.2% (Q5) [NSSO 75th]")
                  ),

                  h5("Why This Matters for HTAIn"),
                  p("HTAIn currently evaluates technologies using standard CEA. When HTAIn recommends
                    including PD-first for kidney failure (ICER: dominant, saving INR 92,105/patient)
                    or HPV vaccination (ICER: INR 5,693/QALY), these aggregate ICERs say nothing about:"),
                  tags$ul(
                    tags$li("Whether the poorest quintiles can actually access these technologies"),
                    tags$li("Whether the opportunity cost of funding falls disproportionately on the poor"),
                    tags$li("Whether the intervention narrows or widens the existing health gap"),
                    tags$li("How the recommendation changes if we value equality alongside efficiency")
                  ),

                  h5("Indian Data Ecosystem for DCEA"),
                  p("India has a rich data infrastructure that can support DCEA:"),
                  tags$ul(
                    tags$li(strong("NFHS-5 unit-level data:"), " Individual records with wealth index, caste,
                      location, and health indicators for stratified estimation. Available from IIPS/DHS Program."),
                    tags$li(strong("NSSO 75th Round:"), " Healthcare expenditure and utilization by MPCE quintile.
                      Essential for estimating subgroup-specific opportunity cost distributions."),
                    tags$li(strong("SRS abridged life tables:"), " State and rural/urban specific age-sex mortality
                      for constructing stratified life tables and QALE estimates."),
                    tags$li(strong("GBD 2021:"), " Disability weights, HALE, DALY estimates with India
                      subnational disaggregation. Critical for morbidity adjustment."),
                    tags$li(strong("PM-JAY claims data:"), " Emerging source for utilization patterns and cost
                      data across socioeconomic groups covered under national health insurance.")
                  ),

                  h5("Threshold Debate in India"),
                  p("The choice of CE threshold is contested. This platform supports sensitivity analysis across:"),
                  tags$ul(
                    tags$li("Supply-side: INR 25,000/QALY (Ochalek et al. 2018) \u2014 marginal health system productivity"),
                    tags$li("GDP-based: INR 85,000-170,000/QALY (0.5-1\u00d7 GDP per capita)"),
                    tags$li("Demand-side: INR 420,000/QALY (VSL-based)")
                  ),
                  p("The supply-side estimate is most theoretically consistent with the DCEA framework (as it
                    directly estimates health opportunity costs), but HTAIn studies commonly use GDP-based thresholds.")
                ),

                tabPanel("4. HEIP & Interpretation",
                  br(),
                  h4("Reading DCEA Results"),

                  h5("Health Equity Impact Plane (HEIP)"),
                  p("The HEIP (Love-Koh et al. 2019) is the equity analogue of the cost-effectiveness plane.
                    It plots:"),
                  tags$ul(
                    tags$li(strong("Y-axis:"), " Change in total population health (\u0394\u03bc)"),
                    tags$li(strong("X-axis:"), " Change in health inequality (\u0394A, Atkinson index)")
                  ),
                  p("The four quadrants represent:"),
                  tags$ul(
                    tags$li(strong("NW (top-left):"), " More health AND less inequality \u2014 ",
                            span("WIN-WIN", style = "color:#27ae60; font-weight:bold"),
                            ". Adopt regardless of \u03b5."),
                    tags$li(strong("NE (top-right):"), " More health BUT more inequality \u2014 ",
                            span("TRADE-OFF", style = "color:#e67e22; font-weight:bold"),
                            ". Decision depends on \u03b5."),
                    tags$li(strong("SE (bottom-right):"), " Less health AND more inequality \u2014 ",
                            span("LOSE-LOSE", style = "color:#e74c3c; font-weight:bold"),
                            ". Reject regardless of \u03b5."),
                    tags$li(strong("SW (bottom-left):"), " Less health BUT less inequality \u2014 ",
                            span("TRADE-OFF", style = "color:#e67e22; font-weight:bold"),
                            ". Decision depends on \u03b5.")
                  ),
                  p("As \u03b5 varies, the trajectory on the HEIP shifts along the x-axis (the inequality
                    measure changes with the index parameter). This trajectory helps visualize robustness."),

                  h5("Interpreting EW-NHB"),
                  tags$ul(
                    tags$li("EW-NHB > 0 AND > pop NHB: Intervention is both efficient and pro-poor"),
                    tags$li("EW-NHB > 0 BUT < pop NHB: Efficient overall but gains favour the better-off"),
                    tags$li("EW-NHB < 0 BUT pop NHB > 0: Efficient but so inequitable that it reduces social welfare"),
                    tags$li("EW-NHB < 0 AND pop NHB < 0: Neither efficient nor equitable")
                  ),

                  h5("Choosing \u03b5: What Values are Defensible?"),
                  p("There is no single 'correct' \u03b5. Empirical estimates and normative arguments suggest:"),
                  tags$ul(
                    tags$li("\u03b5 = 0: No concern for distribution (implicitly assumed in standard CEA)"),
                    tags$li("\u03b5 = 0.5-1.0: Moderate concern, consistent with revealed preferences in UK tax policy
                             (Atkinson & Brandolini 2010)"),
                    tags$li("\u03b5 = 1.0-2.0: Strong concern, consistent with elicited preferences (Robson et al. 2017)"),
                    tags$li("\u03b5 > 2.0: Very strong priority to worst-off; approaching Rawlsian maximin")
                  ),
                  p("Best practice: present results across the full range \u03b5 = 0 to 3, showing how the
                    decision changes (or doesn't) with different equity preferences."),

                  h5("Sensitivity Analysis"),
                  p("Key parameters to vary:"),
                  tags$ul(
                    tags$li("Inequality aversion (\u03b5): always present range"),
                    tags$li("CE threshold (k): supply-side vs. GDP-based vs. demand-side"),
                    tags$li("Opportunity cost scenario: who bears displacement"),
                    tags$li("Subgroup effect heterogeneity: differential coverage, adherence, efficacy"),
                    tags$li("PSA: jointly vary \u0394E and \u0394C distributions")
                  )
                ),

                tabPanel("5. R Implementation",
                  br(),
                  h4("Technical Implementation in R"),

                  h5("Core Functions (dcea_engine.R)"),
                  p("The engine implements all DCEA computations as pure functions:"),
                  tags$pre(style = "background:#f8f9fa; padding:15px; border-radius:4px; overflow-x:auto;", "
# Key functions:
calculate_baseline_qale(life_expectancy, utility_weights)
calculate_nhb(delta_E, delta_C, threshold, h_opp)
allocate_opportunity_costs(total_cost, threshold, scenario, ...)
calculate_atkinson(health, epsilon, pop_weights)
compute_equity_weights(health, epsilon, pop_weights)
calculate_ew_nhb(nhb, eq_weights, pop_weights)
social_welfare(health, epsilon, pop_weights)

# Pipeline function:
run_dcea(baseline_qale, delta_E, delta_C, pop_weights,
         threshold, epsilon, opp_cost_scenario, ...)
# Returns: nhb, ew_nhb, icer, health distributions,
#          equity weights, Atkinson pre/post, sensitivity

# PSA:
run_psa(baseline_qale, delta_E_mean, delta_E_se,
        delta_C_mean, delta_C_se, ..., n_sim = 1000)
"),

                  h5("Data Module (india_health_data.R)"),
                  p("Pre-loaded stratified estimates with documented provenance:"),
                  tags$ul(
                    tags$li("[D] = Direct from published report/table"),
                    tags$li("[M] = Modelled from published aggregates using known gradients"),
                    tags$li("[P] = From peer-reviewed publication (cited)")
                  ),
                  p("The generate_subgroups() function creates cross-stratified groups (Wealth \u00d7 Caste \u00d7
                    Location) with HALE estimates interpolated from multiple data sources."),

                  h5("Extending the Platform"),
                  p("Planned enhancements (fellowship roadmap):"),
                  tags$ol(
                    tags$li("Replace [M] estimates with unit-level NFHS-5 microdata analysis"),
                    tags$li("Build stratified life tables using SRS data by deprivation index"),
                    tags$li("Develop decision model templates (Markov, microsimulation) with DCEA wrapper"),
                    tags$li("Validate equity weight computation against CHE York DCEA tools"),
                    tags$li("Add Kolm absolute inequality index as alternative to Atkinson"),
                    tags$li("Implement extended dominance analysis for multiple interventions"),
                    tags$li("Connect to PM-JAY claims database for real utilization patterns")
                  ),

                  h5("Key References"),
                  tags$ol(style = "font-size:12px;",
                    tags$li("Cookson R, Drummond M, Weatherly H (2009). Explicit incorporation of equity.
                            Health Econ Policy Law 4(2):231-245."),
                    tags$li("Asaria M, Griffin S, Cookson R et al. (2015). DCEA of health care programmes.
                            Med Decis Making 35(5):623-636."),
                    tags$li("Love-Koh J, Asaria M, Cookson R, Griffin S (2015). The Social Distribution of Health.
                            Med Decis Making 35(8):1011-1029."),
                    tags$li("Cookson R, Griffin S, Norheim OF, Culyer AJ eds. (2020). Distributional
                            Cost-Effectiveness Analysis. Oxford University Press."),
                    tags$li("Ochalek J, Lomas J, Claxton K (2018). Estimating health opportunity costs
                            in LMICs. BMJ Global Health 3:e000964."),
                    tags$li("Love-Koh J, Cookson R, Claxton K, Griffin S (2020). DCEA Comes of Age.
                            Value in Health 23(1):118-119."),
                    tags$li("Prinja S et al. (2020). Cost effectiveness of cervical cancer screening in India.
                            PLOS ONE 15(9):e0238291."),
                    tags$li("Seetharam S et al. (2022). PD-first initiative in India: CEA.
                            Kidney Int Reports 7:309-320."),
                    tags$li("Gupta R et al. (2021). CE of hypertension management in India.
                            Global Heart 16(1):37.")
                  )
                )
              )
          )
        )
      ),

      # ====== DATA BROWSER ======
      tabItem(tabName = "data_browser",
        fluidRow(
          box(width = 12, title = "Indian Health Data Browser", status = "info", solidHeader = TRUE,
              p("Explore pre-loaded stratified estimates from national surveys. These feed directly into the DCEA model."),
              p(class = "data-source", "Sources: NFHS-5 (2019-21), NSSO 75th Round (2017-18), SRS, GBD 2021. Note: some estimates are modelled from published aggregates.")
          )
        ),
        fluidRow(
          box(width = 6, title = "Select Dataset", status = "primary",
              selectInput("data_select", "Choose dataset:",
                          choices = c("Mortality by Wealth (NFHS-5)" = "mortality_wealth",
                                      "Life Expectancy by Wealth" = "le_wealth",
                                      "Risk Factors by Wealth (NFHS-5)" = "rf_wealth",
                                      "Healthcare Utilization by Wealth" = "util_wealth",
                                      "Expenditure by Wealth (NSSO 75th)" = "exp_wealth",
                                      "Health by Caste/Social Group" = "by_caste",
                                      "Health by Rural/Urban" = "by_location",
                                      "Health by State" = "by_state",
                                      "GBD Disability Weights" = "dw",
                                      "CE Thresholds for India" = "thresholds",
                                      "HTAIn Case Studies" = "case_studies")),
              actionButton("btn_load_data", "Load Dataset", class = "btn-primary")
          ),
          box(width = 6, title = "Quick Summary", status = "success",
              verbatimTextOutput("data_summary_text")
          )
        ),
        fluidRow(
          box(width = 12, title = "Data Table",
              DT::dataTableOutput("data_browser_table")),
          box(width = 12, title = "Visualization",
              plotlyOutput("data_browser_plot", height = "450px"))
        )
      ),

      # ====== SUBGROUPS ======
      tabItem(tabName = "subgroups",
        fluidRow(
          box(width = 12, title = "Step 1: Define Population Subgroups",
              status = "info", solidHeader = TRUE,
              p("Select equity-relevant stratification variables. The app generates cross-stratified
                subgroups and assigns baseline health estimates from Indian survey data."),
              fluidRow(
                column(4,
                  checkboxGroupInput("strat_vars", "Stratification Variables:",
                    choices = c("Wealth Quintile" = "wealth",
                                "Caste/Social Group" = "caste",
                                "Rural/Urban" = "location"),
                    selected = "wealth")
                ),
                column(4,
                  numericInput("n_wealth_q", "Number of wealth groups:", value = 5, min = 2, max = 5),
                  helpText("Standard: 5 quintiles (NFHS-5)")
                ),
                column(4,
                  br(),
                  actionButton("btn_gen_subgroups", "Generate Subgroups",
                               class = "btn-success btn-lg", style = "width:100%;")
                )
              ),
              hr(),
              h5("Generated Subgroups:"),
              DT::dataTableOutput("subgroups_table"),
              br(),
              textOutput("subgroups_count")
          )
        )
      ),

      # ====== BASELINE ======
      tabItem(tabName = "baseline",
        fluidRow(
          box(width = 12, title = "Step 2: Baseline Lifetime Health (QALE)",
              status = "info", solidHeader = TRUE,
              p("Baseline Quality-Adjusted Life Expectancy is estimated from survey data.
                You can adjust parameters or upload custom estimates."),
              fluidRow(
                column(3, numericInput("national_hale", "National HALE (years):", value = 60.3, min = 40, max = 75, step = 0.1)),
                column(3, numericInput("utility_adj", "Average utility weight:", value = 0.85, min = 0.5, max = 1, step = 0.01)),
                column(3, selectInput("baseline_source", "Data source:",
                                      choices = c("NFHS-5 + GBD modelled" = "nfhs_gbd",
                                                  "Custom upload" = "custom"))),
                column(3, br(), actionButton("btn_calc_baseline", "Calculate Baseline",
                                             class = "btn-success btn-lg", style = "width:100%;"))
              ),
              conditionalPanel("input.baseline_source == 'custom'",
                fileInput("file_baseline", "Upload baseline QALE (CSV/Excel)", accept = c(".csv", ".xlsx"))
              ),
              hr(),
              fluidRow(
                column(6, DT::dataTableOutput("baseline_table")),
                column(6, plotlyOutput("baseline_plot", height = "400px"))
              )
          )
        )
      ),

      # ====== INTERVENTION ======
      tabItem(tabName = "intervention",
        fluidRow(
          box(width = 12, title = "Step 3: Intervention Costs & Effectiveness",
              status = "info", solidHeader = TRUE,
              fluidRow(
                column(3, textInput("intervention_name", "Intervention name:", value = "")),
                column(3, textInput("comparator_name", "Comparator:", value = "Status quo")),
                column(2, numericInput("time_horizon", "Time horizon (yr):", value = 10, min = 1, max = 50)),
                column(2, numericInput("discount_rate", "Discount rate (%):", value = 3, min = 0, max = 10, step = 0.5)),
                column(2, selectInput("load_case_study", "Load example:",
                                      choices = c("(none)" = "none",
                                                  "PD-first vs HD (CKD)" = "1",
                                                  "VIA 5yr screening (Cervix)" = "2",
                                                  "HPV vaccination (Cervix)" = "3",
                                                  "HPV self-sampling (Cervix)" = "4",
                                                  "HTN control programme (CVD)" = "5",
                                                  "4-mo moxifloxacin (TB)" = "6",
                                                  "BPaL for MDR-TB" = "7",
                                                  "Rotavac (Child health)" = "8")))
              ),
              hr(),
              p("Enter or edit per-subgroup incremental costs (\u0394C in INR) and health effects (\u0394E in QALYs).
                You can also upload a CSV/Excel file."),
              fileInput("file_intervention", "Upload intervention data (CSV/Excel):", accept = c(".csv", ".xlsx")),
              DT::dataTableOutput("intervention_table"),
              br(),
              actionButton("btn_save_intervention", "Save Intervention Data", class = "btn-primary")
          )
        )
      ),

      # ====== PARAMETERS ======
      tabItem(tabName = "parameters",
        fluidRow(
          box(width = 4, title = "Cost-Effectiveness Threshold",
              status = "primary", solidHeader = TRUE,
              numericInput("ce_threshold", "Threshold (INR/QALY):", value = 100000,
                           min = 10000, max = 1000000, step = 10000),
              helpText("Supply-side (Ochalek): ~INR 25,000 | 1x GDP/cap: ~INR 170,000"),
              radioButtons("threshold_type", "Basis:",
                           choices = c("Supply-side (health opportunity cost)" = "supply",
                                       "Demand-side (WTP/VSL)" = "demand",
                                       "Custom" = "custom"),
                           selected = "custom")
          ),
          box(width = 4, title = "Inequality Aversion (\u03b5)",
              status = "success", solidHeader = TRUE,
              sliderInput("epsilon", "\u03b5 value:", min = 0, max = 5, value = 1, step = 0.1),
              helpText("\u03b5=0: utilitarian | \u03b5=1: prioritarian (log) | \u03b5=2: strong egalitarian"),
              checkboxInput("show_eps_range", "Show results across \u03b5 range", value = TRUE)
          ),
          box(width = 4, title = "Opportunity Cost Distribution",
              status = "warning", solidHeader = TRUE,
              radioButtons("opp_scenario", "Who bears displaced health?",
                           choices = c("Uniform per-capita" = "uniform",
                                       "Proportional to public utilization" = "proportional",
                                       "Pro-poor (poor bear more)" = "pro_poor",
                                       "Pro-rich (rich bear more)" = "pro_rich"),
                           selected = "proportional"),
              helpText("In India, poorer quintiles depend more on public health system,
                       so displacement from public spending may affect them more.")
          )
        ),
        fluidRow(
          box(width = 6, title = "Equity Weights Preview",
              DT::dataTableOutput("eq_weights_preview")),
          box(width = 6, title = "Opportunity Cost Shares",
              DT::dataTableOutput("opp_shares_preview"))
        )
      ),

      # ====== RUN DCEA ======
      tabItem(tabName = "run_dcea",
        fluidRow(
          box(width = 12, title = "Step 6: Execute DCEA", status = "success", solidHeader = TRUE,
              fluidRow(
                column(4,
                  h5("Analysis Options"),
                  checkboxInput("run_psa", "Run Probabilistic Sensitivity Analysis (PSA)", value = FALSE),
                  conditionalPanel("input.run_psa",
                    numericInput("n_psa", "Number of PSA simulations:", value = 1000, min = 100, max = 10000, step = 100)
                  )
                ),
                column(4,
                  h5("Pre-run Checklist"),
                  uiOutput("checklist_ui")
                ),
                column(4,
                  br(), br(),
                  actionButton("btn_run", "RUN DCEA", class = "btn-primary btn-lg",
                               style = "width:100%; height:60px; font-size:18px;"),
                  br(), br(),
                  textOutput("run_status")
                )
              )
          )
        ),
        fluidRow(
          box(width = 12, title = "Summary Results",
              DT::dataTableOutput("summary_results_table"),
              br(),
              verbatimTextOutput("model_summary_text"))
        )
      ),

      # ====== RESULTS ======
      tabItem(tabName = "results",
        fluidRow(
          box(width = 12, title = "DCEA Results & Equity Analysis", status = "success", solidHeader = TRUE,
              tabsetPanel(
                tabPanel("NHB by Subgroup",
                  br(),
                  fluidRow(
                    column(7, plotlyOutput("plot_nhb", height = "500px")),
                    column(5, DT::dataTableOutput("table_nhb"))
                  )
                ),
                tabPanel("Health Distribution",
                  br(),
                  plotlyOutput("plot_health_dist", height = "500px"),
                  br(),
                  fluidRow(
                    column(6, DT::dataTableOutput("table_ineq_indices")),
                    column(6, plotlyOutput("plot_lorenz", height = "400px"))
                  )
                ),
                tabPanel("Health Equity Impact Plane",
                  br(),
                  plotlyOutput("plot_heip", height = "600px"),
                  p(class = "data-source",
                    "NW quadrant = win-win (more health, less inequality).
                     NE = trade-off. SE = lose-lose. SW = trade-off.")
                ),
                tabPanel("Sensitivity (\u03b5)",
                  br(),
                  plotlyOutput("plot_eps_sensitivity", height = "500px"),
                  br(),
                  DT::dataTableOutput("table_eps_sensitivity")
                ),
                tabPanel("PSA Results",
                  br(),
                  conditionalPanel("!input.run_psa",
                    p("Enable PSA in the Run DCEA tab to see probabilistic results.")),
                  plotlyOutput("plot_psa_scatter", height = "500px"),
                  br(),
                  plotlyOutput("plot_psa_ceac", height = "400px")
                )
              )
          )
        )
      ),

      # ====== REPORT ======
      tabItem(tabName = "report",
        fluidRow(
          box(width = 12, title = "Generate Report", status = "info", solidHeader = TRUE,
              fluidRow(
                column(4,
                  checkboxGroupInput("report_sections", "Include sections:",
                    choices = c("Executive Summary" = "summary",
                                "Methods" = "methods",
                                "Data Sources" = "data",
                                "Results Tables" = "tables",
                                "Visualizations" = "plots",
                                "Sensitivity Analysis" = "sensitivity",
                                "Interpretation" = "interpret"),
                    selected = c("summary", "methods", "tables", "plots"))
                ),
                column(4,
                  textInput("report_author", "Author:", value = ""),
                  textInput("report_institution", "Institution:", value = "RRC-HTA, AIIMS Bhopal")
                ),
                column(4,
                  br(),
                  downloadButton("btn_download_excel", "Download Excel Results", class = "btn-info btn-lg", style = "width:100%;"),
                  br(), br(),
                  downloadButton("btn_download_html", "Download HTML Report", class = "btn-success btn-lg", style = "width:100%;")
                )
              )
          )
        )
      ),

      # ====== CASE STUDIES ======
      tabItem(tabName = "case_studies",
        fluidRow(
          box(width = 12, title = "Published Cost-Effectiveness Studies from India",
              status = "primary", solidHeader = TRUE,
              p("Real ICERs and cost-effectiveness results from peer-reviewed publications.
                These represent the evidence base that HTAIn and similar bodies use for decision-making.
                A key gap: none of these studies include distributional/equity analysis."),
              DT::dataTableOutput("case_studies_table"),
              br(),
              h5("Sources"),
              DT::dataTableOutput("case_studies_sources"),
              br(),
              p(class = "data-source",
                "All values directly from published peer-reviewed studies. [D] = values extracted from paper.
                 See source column for full citation. Full DCEA extension of these studies would require
                 subgroup-level disaggregation of costs and effects.")
          )
        )
      ),

      # ====== ABOUT ======
      tabItem(tabName = "about",
        fluidRow(
          box(width = 8, title = "About DCEA-India", status = "info", solidHeader = TRUE,
              h4("Project"),
              p("DCEA-India is a prototype platform for conducting Distributional Cost-Effectiveness
                Analysis within India's Health Technology Assessment (HTAIn) ecosystem. It combines
                health inequality measurement (analogous to WHO's HEAT) with the DCEA methodology
                developed at the Centre for Health Economics, University of York."),
              p("Developed at the Regional Resource Centre for HTA, AIIMS Bhopal."),
              h4("Methodology"),
              p("Based on the DCEA framework developed at CHE, University of York:"),
              tags$ul(
                tags$li("Cookson R, Drummond M, Weatherly H (2009). Explicit incorporation of equity
                         considerations into economic evaluation. Health Economics, Policy and Law."),
                tags$li("Asaria M, Griffin S, Cookson R, Whyte S, Tappenden P (2015). Distributional
                         Cost-Effectiveness Analysis of health care programmes. Medical Decision Making."),
                tags$li("Cookson R, Griffin S, Norheim OF, Culyer AJ, eds. (2020). Distributional
                         Cost-Effectiveness Analysis. Oxford University Press."),
                tags$li("WHO (2023). Health Equity Assessment Toolkit (HEAT): Technical Notes.")
              ),
              h4("Development Approach"),
              p("This prototype was developed using an ", strong("AI-assisted coding workflow"),
                ". The application code, including the DCEA engine, inequality measures module,
                data integration, and Shiny interface, was generated with the assistance of ",
                strong("Claude (Anthropic)"), " — a large language model — under the direction,
                domain expertise, and review of the lead developer."),
              p("Specifically:"),
              tags$ul(
                tags$li(strong("Conceptual design, methodology, and domain expertise:"),
                  " Abhijit Pakhare (epidemiologist, data scientist, HTA researcher)"),
                tags$li(strong("Code generation and implementation:"),
                  " AI-assisted (Claude, Anthropic) with human review and iterative refinement"),
                tags$li(strong("Data curation:"),
                  " Health estimates drawn from published Indian survey reports (NFHS-5, NSSO, SRS, GBD).
                  Some stratified estimates are modelled from published aggregates and should be treated
                  as illustrative until validated with unit-level microdata."),
                tags$li(strong("Quality assurance:"),
                  " All outputs reviewed for epidemiological plausibility and methodological correctness
                  by the lead developer. Code is open-source for community review.")
              ),
              p(style = "font-style:italic; color:#7f8c8d;",
                "Transparency note: AI-assisted development accelerates prototyping but does not replace
                domain expertise. The scientific validity of DCEA results depends on input data quality,
                methodological choices, and expert interpretation — not on the coding tool used."),
              h4("Development Roadmap"),
              tags$ol(
                tags$li(strong("[Current]"), " Prototype with Inequality Explorer + core DCEA engine"),
                tags$li("Integration with NFHS-5/6 unit-level microdata for precise subgroup estimates"),
                tags$li("Extended health state life tables by equity strata (QALE module)"),
                tags$li("Decision model templates (Markov, microsimulation) with DCEA wrapper"),
                tags$li("Validation against CHE York DCEA tools"),
                tags$li("Training module for HTAIn network researchers")
              ),
              h4("Developer"),
              p(strong("Abhijit Pakhare"), " — Professor, Community & Family Medicine;
                Lead, Regional Resource Centre for HTA, AIIMS Bhopal"),
              p("DCEA methodology: Centre for Health Economics, University of York")
          ),
          box(width = 4, title = "Technical Details",
              p(strong("Version:"), "2.0.0-prototype"),
              p(strong("Language:"), "R + Shiny"),
              p(strong("License:"), "MIT"),
              p(strong("Live App:"),
                tags$a(href = "https://rchtaaiimsbhopal.shinyapps.io/DECA-India/",
                       "rchtaaiimsbhopal.shinyapps.io/DECA-India", target = "_blank")),
              p(strong("Repository:"),
                tags$a(href = "https://github.com/drpakhare/DECA-India",
                       "github.com/drpakhare/DECA-India", target = "_blank")),
              hr(),
              p(strong("Data Sources:")),
              tags$ul(style = "font-size:12px;",
                tags$li("NFHS-5 (2019-21), IIPS Mumbai"),
                tags$li("NSSO 75th Round (2017-18)"),
                tags$li("Sample Registration System, RGI"),
                tags$li("Global Burden of Disease 2021, IHME"),
                tags$li("HTAIn published study reports")
              ),
              hr(),
              p(strong("AI-Assisted Development")),
              tags$ul(style = "font-size:12px;",
                tags$li("Code: Claude (Anthropic)"),
                tags$li("Direction & review: Lead developer"),
                tags$li("Domain expertise: Epidemiology, HTA"),
                tags$li("All code: Open-source (MIT)")
              )
          )
        )
      )
    ) # end tabItems
  ) # end dashboardBody
) # end dashboardPage


# ============================================================================
# SERVER
# ============================================================================
server <- function(input, output, session) {

  # --- Reactive values ---
  rv <- reactiveValues(
    subgroups = NULL,
    baseline = NULL,
    intervention = NULL,
    results = NULL,
    psa_results = NULL,
    status = ""
  )

  # ====== DATA BROWSER ======
  selected_data <- reactiveVal(NULL)

  observeEvent(input$btn_load_data, {
    df <- switch(input$data_select,
      "mortality_wealth" = nfhs5_mortality_by_wealth,
      "le_wealth" = life_expectancy_by_wealth,
      "rf_wealth" = nfhs5_risk_factors_by_wealth,
      "util_wealth" = healthcare_utilization_by_wealth,
      "exp_wealth" = nsso75_expenditure_by_wealth,
      "by_caste" = nfhs5_by_caste,
      "by_location" = nfhs5_by_location,
      "by_state" = nfhs5_by_state,
      "dw" = gbd_disability_weights,
      "thresholds" = india_ce_thresholds,
      "case_studies" = htain_case_studies
    )
    selected_data(df)
  })

  output$data_browser_table <- DT::renderDataTable({
    req(selected_data())
    DT::datatable(selected_data(), options = list(pageLength = 15, scrollX = TRUE),
                  rownames = FALSE)
  })

  output$data_summary_text <- renderText({
    req(selected_data())
    df <- selected_data()
    paste0("Rows: ", nrow(df), " | Columns: ", ncol(df),
           "\nVariables: ", paste(names(df), collapse = ", "))
  })

  output$data_browser_plot <- renderPlotly({
    req(selected_data())
    df <- selected_data()

    if (input$data_select == "mortality_wealth") {
      plot_ly(df, x = ~label, y = ~u5mr, type = "bar", name = "U5MR",
              marker = list(color = "#e74c3c")) %>%
        add_trace(y = ~imr, name = "IMR", marker = list(color = "#3498db")) %>%
        add_trace(y = ~nmr, name = "NMR", marker = list(color = "#2ecc71")) %>%
        layout(title = "Mortality Rates by Wealth Quintile (NFHS-5)",
               xaxis = list(title = "Wealth Quintile"),
               yaxis = list(title = "Rate per 1000 live births"),
               barmode = "group")

    } else if (input$data_select == "le_wealth") {
      plot_ly(df, x = ~label, y = ~le_both, type = "bar", name = "Life Expectancy",
              marker = list(color = "#3498db")) %>%
        add_trace(y = ~hale_both, name = "HALE", marker = list(color = "#2ecc71")) %>%
        layout(title = "Life Expectancy & HALE by Wealth Quintile",
               xaxis = list(title = ""), yaxis = list(title = "Years"),
               barmode = "group")

    } else if (input$data_select == "exp_wealth") {
      plot_ly(df, x = ~label, y = ~avg_hosp_exp_public, type = "bar", name = "Public",
              marker = list(color = "#3498db")) %>%
        add_trace(y = ~avg_hosp_exp_private, name = "Private", marker = list(color = "#e74c3c")) %>%
        layout(title = "Average Hospitalization Expenditure (NSSO 75th)",
               xaxis = list(title = ""), yaxis = list(title = "INR per case"),
               barmode = "group")

    } else if (input$data_select == "by_state") {
      plot_ly(df, x = ~reorder(state, hale_both), y = ~hale_both, type = "bar",
              marker = list(color = ~hale_both, colorscale = "Viridis", showscale = TRUE)) %>%
        layout(title = "HALE by State", xaxis = list(title = "", tickangle = -45),
               yaxis = list(title = "HALE (years)"))

    } else if (input$data_select == "by_caste") {
      plot_ly(df, x = ~group, y = ~hale_both, type = "bar", name = "HALE",
              marker = list(color = "#2ecc71")) %>%
        layout(title = "HALE by Caste/Social Group", xaxis = list(title = ""),
               yaxis = list(title = "Years"))

    } else {
      plot_ly() %>% layout(title = "Select a dataset with numeric variables for visualization")
    }
  })

  # ====== SUBGROUPS ======
  observeEvent(input$btn_gen_subgroups, {
    sg <- generate_subgroups(
      vars = input$strat_vars,
      n_wealth = input$n_wealth_q,
      include_caste = "caste" %in% input$strat_vars,
      include_location = "location" %in% input$strat_vars
    )
    rv$subgroups <- sg
    showNotification(paste0("Generated ", nrow(sg), " subgroups"), type = "message")
  })

  output$subgroups_table <- DT::renderDataTable({
    req(rv$subgroups)
    DT::datatable(rv$subgroups, options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE)
  })

  output$subgroups_count <- renderText({
    req(rv$subgroups)
    paste0("Total subgroups: ", nrow(rv$subgroups))
  })

  # ====== BASELINE ======
  observeEvent(input$btn_calc_baseline, {
    req(rv$subgroups)
    bl <- rv$subgroups
    bl$qale <- estimate_qale(bl$hale, 1 - input$utility_adj)
    rv$baseline <- bl
    showNotification("Baseline QALE calculated", type = "message")
  })

  output$baseline_table <- DT::renderDataTable({
    req(rv$baseline)
    df <- rv$baseline %>% select(-pop_weight) %>%
      mutate(across(where(is.numeric), ~round(., 2)))
    DT::datatable(df, options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE)
  })

  output$baseline_plot <- renderPlotly({
    req(rv$baseline)
    df <- rv$baseline
    if ("wealth_label" %in% names(df) && !("caste" %in% names(df)) && !("location" %in% names(df))) {
      plot_ly(df, x = ~wealth_label, y = ~qale, type = "bar",
              marker = list(color = ~qale, colorscale = "Blues", showscale = FALSE)) %>%
        layout(title = "Baseline QALE by Subgroup", xaxis = list(title = ""),
               yaxis = list(title = "QALE (years)"))
    } else {
      labels <- apply(df[, setdiff(names(df), c("subgroup_id", "pop_weight", "hale", "qale"))],
                       1, paste, collapse = " / ")
      plot_ly(x = labels, y = df$qale, type = "bar",
              marker = list(color = df$qale, colorscale = "Blues", showscale = TRUE)) %>%
        layout(title = "Baseline QALE by Subgroup",
               xaxis = list(title = "", tickangle = -45),
               yaxis = list(title = "QALE (years)"))
    }
  })

  # ====== INTERVENTION ======
  observeEvent(input$load_case_study, {
    req(input$load_case_study != "none")
    idx <- as.integer(input$load_case_study)
    cs <- htain_case_studies[idx, ]
    updateTextInput(session, "intervention_name", value = cs$intervention)
    updateTextInput(session, "comparator_name", value = cs$comparator)
  })

  output$intervention_table <- DT::renderDataTable({
    req(rv$subgroups)
    n <- nrow(rv$subgroups)

    # Default values or from case study
    base_dC <- 15000
    base_dE <- 0.5
    if (!is.null(input$load_case_study) && input$load_case_study != "none") {
      idx <- as.integer(input$load_case_study)
      cs <- htain_case_studies[idx, ]
      base_dC <- abs(as.numeric(cs$delta_cost_inr))
      dE_val <- as.numeric(cs$delta_qaly)
      if (!is.na(dE_val)) base_dE <- dE_val
    }

    # Create gradient: poorer quintiles may have different coverage/effect
    wealth_q <- rv$subgroups$wealth_q
    coverage_grad <- seq(0.3, 0.7, length.out = max(wealth_q))[wealth_q]
    effect_grad <- seq(1.2, 0.8, length.out = max(wealth_q))[wealth_q]

    df <- data.frame(
      subgroup_id = rv$subgroups$subgroup_id,
      label = apply(rv$subgroups[, setdiff(names(rv$subgroups),
                    c("subgroup_id", "pop_weight", "hale")), drop = FALSE],
                    1, paste, collapse = " / "),
      delta_C_INR = round(abs(base_dC) * coverage_grad),
      delta_E_QALY = round(base_dE * effect_grad, 3),
      coverage = round(coverage_grad, 2),
      stringsAsFactors = FALSE
    )

    rv$intervention <- df
    DT::datatable(df, editable = "cell", options = list(pageLength = 20, scrollX = TRUE),
                  rownames = FALSE)
  })

  observeEvent(input$intervention_table_cell_edit, {
    info <- input$intervention_table_cell_edit
    if (!is.null(rv$intervention)) {
      rv$intervention[info$row, info$col + 1] <- info$value
    }
  })

  observeEvent(input$btn_save_intervention, {
    showNotification("Intervention data saved", type = "message")
  })

  # ====== PARAMETERS (previews) ======
  output$eq_weights_preview <- DT::renderDataTable({
    req(rv$baseline)
    health <- rv$baseline$qale
    pw <- rv$baseline$pop_weight
    ew <- compute_equity_weights(health, input$epsilon, pw)
    df <- data.frame(
      Subgroup = 1:length(health),
      QALE = round(health, 1),
      Equity_Weight = round(ew, 3),
      Relative = round(ew / min(ew), 2)
    )
    DT::datatable(df, options = list(dom = "t", pageLength = 50), rownames = FALSE)
  })

  output$opp_shares_preview <- DT::renderDataTable({
    req(rv$baseline)
    n <- nrow(rv$baseline)
    util <- healthcare_utilization_by_wealth$public_outpatient_pct[rv$baseline$wealth_q]
    opp <- allocate_opportunity_costs(100000, input$ce_threshold, input$opp_scenario,
                                      utilization_shares = util / 100,
                                      pop_weights = rv$baseline$pop_weight, n_subgroups = n)
    df <- data.frame(
      Subgroup = 1:n,
      Share_pct = round(opp$shares * 100, 1),
      h_opp_per_cap = round(opp$h_opp_per_capita, 4)
    )
    DT::datatable(df, options = list(dom = "t", pageLength = 50), rownames = FALSE)
  })

  # ====== RUN DCEA ======
  output$checklist_ui <- renderUI({
    checks <- c(
      if (!is.null(rv$subgroups)) "\u2705 Subgroups defined" else "\u274c Subgroups not defined",
      if (!is.null(rv$baseline)) "\u2705 Baseline QALE calculated" else "\u274c Baseline not set",
      if (!is.null(rv$intervention)) "\u2705 Intervention data entered" else "\u274c Intervention not entered",
      paste0("\u2705 Threshold: INR ", format(input$ce_threshold, big.mark = ",")),
      paste0("\u2705 \u03b5 = ", input$epsilon)
    )
    HTML(paste(checks, collapse = "<br>"))
  })

  observeEvent(input$btn_run, {
    req(rv$baseline, rv$intervention)

    showNotification("Running DCEA...", type = "message", duration = 2)

    tryCatch({
      n <- nrow(rv$baseline)
      util_shares <- healthcare_utilization_by_wealth$public_outpatient_pct[rv$baseline$wealth_q] / 100

      res <- run_dcea(
        baseline_qale = rv$baseline$qale,
        delta_E = rv$intervention$delta_E_QALY,
        delta_C = rv$intervention$delta_C_INR,
        pop_weights = rv$baseline$pop_weight,
        threshold = input$ce_threshold,
        epsilon = input$epsilon,
        opp_cost_scenario = input$opp_scenario,
        utilization_shares = util_shares,
        discount_rate = input$discount_rate / 100,
        time_horizon = input$time_horizon
      )

      rv$results <- res
      rv$status <- "Analysis complete"

      # Run PSA if requested
      if (input$run_psa) {
        showNotification("Running PSA...", type = "message", duration = 3)
        psa <- run_psa(
          baseline_qale = rv$baseline$qale,
          delta_E_mean = rv$intervention$delta_E_QALY,
          delta_E_se = rv$intervention$delta_E_QALY * 0.2,
          delta_C_mean = rv$intervention$delta_C_INR,
          delta_C_se = rv$intervention$delta_C_INR * 0.25,
          pop_weights = rv$baseline$pop_weight,
          threshold = input$ce_threshold,
          epsilon = input$epsilon,
          opp_cost_scenario = input$opp_scenario,
          utilization_shares = util_shares,
          n_sim = input$n_psa
        )
        rv$psa_results <- psa
      }

      showNotification("DCEA complete!", type = "message")
    }, error = function(e) {
      rv$status <- paste("Error:", e$message)
      showNotification(paste("Error:", e$message), type = "error")
    })
  })

  output$run_status <- renderText({ rv$status })

  output$summary_results_table <- DT::renderDataTable({
    req(rv$results)
    r <- rv$results
    df <- data.frame(
      Metric = c("Total Programme Cost (INR)", "Total QALYs Gained",
                 "ICER (INR/QALY)", "Population NHB (QALYs)", "Equity-Weighted NHB",
                 "Atkinson Index (Baseline)", "Atkinson Index (Post)",
                 "Inequality Change", "EDE Baseline", "EDE Post"),
      Value = c(format(round(r$total_cost), big.mark = ","),
                round(r$total_qaly, 3),
                format(round(r$icer), big.mark = ","),
                round(sum(r$pop_weights * r$nhb), 3),
                round(r$ew_nhb, 3),
                round(r$ineq_pre$A, 4),
                round(r$ineq_post$A, 4),
                round(r$ineq_post$A - r$ineq_pre$A, 4),
                round(r$ineq_pre$ede, 2),
                round(r$ineq_post$ede, 2))
    )
    DT::datatable(df, options = list(dom = "t", pageLength = 15), rownames = FALSE)
  })

  output$model_summary_text <- renderText({
    req(rv$results)
    r <- rv$results
    pop_nhb <- sum(r$pop_weights * r$nhb)
    paste0(
      "=== DCEA Summary ===\n",
      "Threshold: INR ", format(r$threshold, big.mark = ","), "/QALY\n",
      "Epsilon: ", r$epsilon, "\n",
      "ICER: INR ", format(round(r$icer), big.mark = ","), "/QALY\n",
      "Population NHB: ", round(pop_nhb, 3), "\n",
      "EW-NHB: ", round(r$ew_nhb, 3), "\n",
      if (r$ew_nhb > pop_nhb) "=> Intervention favours disadvantaged (EW-NHB > NHB)\n"
      else "=> Intervention favours better-off (EW-NHB < NHB)\n",
      "Inequality change: ", round(r$ineq_post$A - r$ineq_pre$A, 4),
      if (r$ineq_post$A < r$ineq_pre$A) " (reduced)\n" else " (increased)\n"
    )
  })

  # ====== RESULTS PLOTS ======

  # NHB by subgroup
  output$plot_nhb <- renderPlotly({
    req(rv$results)
    r <- rv$results
    labels <- if (!is.null(rv$intervention)) rv$intervention$label else paste0("G", 1:length(r$nhb))
    df <- data.frame(Subgroup = labels, NHB = r$nhb, EqWeight = round(r$eq_weights, 3))

    plot_ly(df, x = ~Subgroup, y = ~NHB, type = "bar",
            marker = list(color = ~EqWeight, colorscale = "Viridis",
                          showscale = TRUE, colorbar = list(title = "Eq. Weight")),
            text = ~paste0("NHB: ", round(NHB, 3), "\nWeight: ", EqWeight),
            hoverinfo = "text") %>%
      layout(title = "Net Health Benefit by Subgroup",
             xaxis = list(title = "", tickangle = -30),
             yaxis = list(title = "NHB (QALYs)"))
  })

  output$table_nhb <- DT::renderDataTable({
    req(rv$results)
    r <- rv$results
    labels <- if (!is.null(rv$intervention)) rv$intervention$label else paste0("G", 1:length(r$nhb))
    df <- data.frame(
      Subgroup = labels,
      dE = round(r$delta_E, 3),
      dC = round(r$delta_C, 0),
      h_opp = round(r$opp_costs$h_opp_per_capita, 4),
      NHB = round(r$nhb, 3),
      Eq_Wt = round(r$eq_weights, 3)
    )
    DT::datatable(df, options = list(dom = "t", pageLength = 50), rownames = FALSE)
  })

  # Health distribution
  output$plot_health_dist <- renderPlotly({
    req(rv$results)
    r <- rv$results
    labels <- if (!is.null(rv$intervention)) rv$intervention$label else paste0("G", 1:length(r$health_pre))
    plot_ly() %>%
      add_trace(x = labels, y = r$health_pre, type = "bar", name = "Baseline",
                marker = list(color = "#3498db")) %>%
      add_trace(x = labels, y = r$health_post, type = "bar", name = "Post-intervention",
                marker = list(color = "#e67e22")) %>%
      layout(title = "Health Distribution: Baseline vs Post-Intervention",
             xaxis = list(title = "", tickangle = -30),
             yaxis = list(title = "QALE (years)"),
             barmode = "group")
  })

  output$table_ineq_indices <- DT::renderDataTable({
    req(rv$results)
    r <- rv$results
    df <- data.frame(
      Indicator = c("Mean Health", "Atkinson Index", "EDE", "Social Welfare"),
      Baseline = c(round(r$ineq_pre$mean, 2), round(r$ineq_pre$A, 4),
                   round(r$ineq_pre$ede, 2), round(r$sw_pre, 4)),
      Post = c(round(mean(r$health_post), 2), round(r$ineq_post$A, 4),
               round(r$ineq_post$ede, 2), round(r$sw_post, 4)),
      Change = c(round(mean(r$health_post) - r$ineq_pre$mean, 2),
                 round(r$ineq_post$A - r$ineq_pre$A, 4),
                 round(r$ineq_post$ede - r$ineq_pre$ede, 2),
                 round(r$sw_post - r$sw_pre, 4))
    )
    DT::datatable(df, options = list(dom = "t"), rownames = FALSE)
  })

  # Lorenz-like curve
  output$plot_lorenz <- renderPlotly({
    req(rv$results)
    r <- rv$results
    n <- length(r$health_pre)
    # Sort by baseline health
    ord <- order(r$health_pre)
    cum_pre <- cumsum(r$health_pre[ord]) / sum(r$health_pre)
    cum_post <- cumsum(r$health_post[ord]) / sum(r$health_post)
    cum_pop <- (1:n) / n

    plot_ly() %>%
      add_trace(x = c(0, cum_pop), y = c(0, cum_pre), type = "scatter", mode = "lines+markers",
                name = "Baseline", line = list(color = "#3498db", width = 3)) %>%
      add_trace(x = c(0, cum_pop), y = c(0, cum_post), type = "scatter", mode = "lines+markers",
                name = "Post-intervention", line = list(color = "#e67e22", width = 3)) %>%
      add_trace(x = c(0, 1), y = c(0, 1), type = "scatter", mode = "lines",
                name = "Equality", line = list(color = "gray", dash = "dash")) %>%
      layout(title = "Health Concentration Curve",
             xaxis = list(title = "Cumulative population share"),
             yaxis = list(title = "Cumulative health share"))
  })

  # HEIP
  output$plot_heip <- renderPlotly({
    req(rv$results)
    r <- rv$results
    sens <- r$sens_epsilon

    delta_health <- mean(r$health_post) - r$ineq_pre$mean

    plot_ly() %>%
      # Quadrant shading via shapes in layout
      add_trace(x = c(min(sens$delta_A) * 1.2, max(sens$delta_A) * 1.2),
                y = c(0, 0), type = "scatter", mode = "lines",
                line = list(color = "gray", dash = "dash"), showlegend = FALSE, hoverinfo = "skip") %>%
      add_trace(x = c(0, 0),
                y = c(min(delta_health) * 1.5, max(delta_health) * 1.5),
                type = "scatter", mode = "lines",
                line = list(color = "gray", dash = "dash"), showlegend = FALSE, hoverinfo = "skip") %>%
      add_trace(x = sens$delta_A, y = rep(delta_health, nrow(sens)),
                type = "scatter", mode = "markers+lines",
                marker = list(size = 12, color = sens$epsilon,
                              colorscale = "Viridis", showscale = TRUE,
                              colorbar = list(title = "\u03b5")),
                line = list(color = "rgba(100,100,100,0.4)"),
                text = paste0("\u03b5 = ", sens$epsilon,
                              "\n\u0394 Inequality: ", round(sens$delta_A, 4),
                              "\n\u0394 Health: ", round(delta_health, 3)),
                hoverinfo = "text",
                name = "HEIP trajectory") %>%
      layout(title = "Health Equity Impact Plane",
             xaxis = list(title = "Change in Inequality (Atkinson Index)", zeroline = FALSE),
             yaxis = list(title = "Change in Total Health (QALYs)", zeroline = FALSE),
             annotations = list(
               list(x = max(sens$delta_A) * 0.8, y = delta_health * 1.3,
                    text = "NE: Trade-off", showarrow = FALSE, font = list(size = 10, color = "#e67e22")),
               list(x = min(sens$delta_A) * 0.8, y = delta_health * 1.3,
                    text = "NW: Win-Win", showarrow = FALSE, font = list(size = 10, color = "#27ae60"))
             ))
  })

  # Epsilon sensitivity
  output$plot_eps_sensitivity <- renderPlotly({
    req(rv$results)
    sens <- rv$results$sens_epsilon

    plot_ly() %>%
      add_trace(x = sens$epsilon, y = sens$ew_nhb, type = "scatter", mode = "lines+markers",
                name = "EW-NHB", line = list(color = "#e74c3c", width = 3),
                marker = list(size = 8)) %>%
      add_trace(x = sens$epsilon, y = sens$A_pre, type = "scatter", mode = "lines+markers",
                name = "Atkinson (Baseline)", line = list(color = "#3498db", width = 2, dash = "dash")) %>%
      add_trace(x = sens$epsilon, y = sens$A_post, type = "scatter", mode = "lines+markers",
                name = "Atkinson (Post)", line = list(color = "#e67e22", width = 2, dash = "dash")) %>%
      layout(title = "Sensitivity to Inequality Aversion (\u03b5)",
             xaxis = list(title = "\u03b5 (Inequality Aversion)"),
             yaxis = list(title = "Value"))
  })

  output$table_eps_sensitivity <- DT::renderDataTable({
    req(rv$results)
    s <- rv$results$sens_epsilon
    s$A_pre <- round(s$A_pre, 4)
    s$A_post <- round(s$A_post, 4)
    s$delta_A <- round(s$delta_A, 4)
    s$ew_nhb <- round(s$ew_nhb, 3)
    DT::datatable(s, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })

  # PSA plots
  output$plot_psa_scatter <- renderPlotly({
    req(rv$psa_results)
    df <- rv$psa_results
    plot_ly(df, x = ~delta_A, y = ~ew_nhb, type = "scatter", mode = "markers",
            marker = list(size = 4, opacity = 0.3, color = "#3498db"),
            text = ~paste0("Sim ", sim, "\nEW-NHB: ", round(ew_nhb, 3),
                           "\n\u0394A: ", round(delta_A, 4)),
            hoverinfo = "text") %>%
      layout(title = "PSA: Equity-Efficiency Scatter",
             xaxis = list(title = "Change in Atkinson Index"),
             yaxis = list(title = "Equity-Weighted NHB"))
  })

  output$plot_psa_ceac <- renderPlotly({
    req(rv$psa_results)
    df <- rv$psa_results
    thresholds <- seq(10000, 500000, by = 10000)
    prob_ce <- sapply(thresholds, function(k) mean(df$ew_nhb > 0))
    # Simplified: probability of positive EW-NHB at chosen epsilon

    plot_ly(x = thresholds, y = prob_ce, type = "scatter", mode = "lines",
            line = list(color = "#27ae60", width = 3)) %>%
      layout(title = "Probability of Positive EW-NHB",
             xaxis = list(title = "Threshold (INR/QALY)"),
             yaxis = list(title = "Probability", range = c(0, 1)))
  })

  # ====== CASE STUDIES ======
  output$case_studies_table <- DT::renderDataTable({
    display_df <- htain_case_studies %>%
      select(study, intervention, comparator, icer_inr, conclusion, disease_area)
    names(display_df) <- c("Study", "Intervention", "Comparator", "ICER (INR/QALY)", "Conclusion", "Disease Area")
    DT::datatable(display_df, options = list(dom = "t", scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })

  output$case_studies_sources <- DT::renderDataTable({
    src_df <- htain_case_studies %>% select(study, source)
    names(src_df) <- c("Study", "Source / Citation")
    DT::datatable(src_df, options = list(dom = "t", scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })

  # ====== REPORT DOWNLOADS ======
  output$btn_download_excel <- downloadHandler(
    filename = function() paste0("DCEA_Results_", Sys.Date(), ".xlsx"),
    content = function(file) {
      req(rv$results)
      r <- rv$results
      labels <- if (!is.null(rv$intervention)) rv$intervention$label else paste0("G", 1:length(r$nhb))

      results_df <- data.frame(
        Subgroup = labels,
        Baseline_QALE = round(r$health_pre, 2),
        Post_QALE = round(r$health_post, 2),
        Delta_E = round(r$delta_E, 3),
        Delta_C = round(r$delta_C, 0),
        h_opp = round(r$opp_costs$h_opp_per_capita, 4),
        NHB = round(r$nhb, 3),
        Equity_Weight = round(r$eq_weights, 3)
      )

      summary_df <- data.frame(
        Metric = c("ICER", "Pop NHB", "EW-NHB", "Atkinson Pre", "Atkinson Post", "Delta A"),
        Value = c(round(r$icer, 0), round(sum(r$pop_weights * r$nhb), 3),
                  round(r$ew_nhb, 3), round(r$ineq_pre$A, 4),
                  round(r$ineq_post$A, 4),
                  round(r$ineq_post$A - r$ineq_pre$A, 4))
      )

      writexl::write_xlsx(list(Results = results_df, Summary = summary_df,
                               Sensitivity = r$sens_epsilon), file)
    }
  )

  output$btn_download_html <- downloadHandler(
    filename = function() paste0("DCEA_Report_", Sys.Date(), ".html"),
    content = function(file) {
      req(rv$results)
      r <- rv$results
      pop_nhb <- round(sum(r$pop_weights * r$nhb), 3)

      html <- paste0(
        "<!DOCTYPE html><html><head><meta charset='UTF-8'>",
        "<title>DCEA Report</title>",
        "<style>body{font-family:Arial;margin:40px;color:#2c3e50;line-height:1.6}",
        "h1{color:#1a5490;border-bottom:3px solid #3498db;padding-bottom:10px}",
        "h2{color:#2980b9;border-left:4px solid #3498db;padding-left:10px;margin-top:30px}",
        "table{border-collapse:collapse;width:100%;margin:20px 0}",
        "th{background:#3498db;color:white;padding:12px;text-align:left}",
        "td{padding:10px;border-bottom:1px solid #ecf0f1}",
        ".summary{background:#eaf4fe;padding:20px;border-radius:8px;margin:15px 0}",
        ".footer{margin-top:40px;padding-top:15px;border-top:2px solid #ecf0f1;color:#7f8c8d;font-size:0.9em;text-align:center}",
        "</style></head><body>",
        "<h1>DCEA Report: ", input$intervention_name, " vs ", input$comparator_name, "</h1>",
        "<p>Date: ", Sys.Date(), " | Author: ", input$report_author,
        " | Institution: ", input$report_institution, "</p>",
        "<div class='summary'>",
        "<p><strong>Threshold:</strong> INR ", format(r$threshold, big.mark = ","), "/QALY | ",
        "<strong>Epsilon:</strong> ", r$epsilon, " | ",
        "<strong>ICER:</strong> INR ", format(round(r$icer), big.mark = ","), "/QALY</p>",
        "<p><strong>Population NHB:</strong> ", pop_nhb, " QALYs | ",
        "<strong>EW-NHB:</strong> ", round(r$ew_nhb, 3), " QALYs | ",
        "<strong>Inequality Change:</strong> ", round(r$ineq_post$A - r$ineq_pre$A, 4), "</p>",
        "</div>",
        "<h2>Results by Subgroup</h2><table><tr><th>Subgroup</th><th>Baseline QALE</th>",
        "<th>Post QALE</th><th>dE</th><th>dC (INR)</th><th>NHB</th><th>Eq Weight</th></tr>"
      )

      labels <- if (!is.null(rv$intervention)) rv$intervention$label else paste0("G", 1:length(r$nhb))
      for (i in seq_along(r$nhb)) {
        html <- paste0(html, "<tr><td>", labels[i], "</td><td>", round(r$health_pre[i], 1),
                       "</td><td>", round(r$health_post[i], 1),
                       "</td><td>", round(r$delta_E[i], 3),
                       "</td><td>", format(round(r$delta_C[i]), big.mark = ","),
                       "</td><td>", round(r$nhb[i], 3),
                       "</td><td>", round(r$eq_weights[i], 3), "</td></tr>")
      }

      html <- paste0(html, "</table>",
        "<h2>Equity Indices</h2><table><tr><th></th><th>Baseline</th><th>Post</th><th>Change</th></tr>",
        "<tr><td>Mean Health</td><td>", round(r$ineq_pre$mean, 2), "</td><td>", round(mean(r$health_post), 2),
        "</td><td>", round(mean(r$health_post) - r$ineq_pre$mean, 2), "</td></tr>",
        "<tr><td>Atkinson Index</td><td>", round(r$ineq_pre$A, 4), "</td><td>", round(r$ineq_post$A, 4),
        "</td><td>", round(r$ineq_post$A - r$ineq_pre$A, 4), "</td></tr>",
        "<tr><td>EDE</td><td>", round(r$ineq_pre$ede, 2), "</td><td>", round(r$ineq_post$ede, 2),
        "</td><td>", round(r$ineq_post$ede - r$ineq_pre$ede, 2), "</td></tr></table>",
        "<div class='footer'><p>Generated by DCEA-India v2.0-prototype | RRC-HTA, AIIMS Bhopal</p></div>",
        "</body></html>"
      )

      writeLines(html, file)
    }
  )

  # ============================================================================
  # INEQUALITY EXPLORER SERVER
  # ============================================================================

  ineq_data <- reactiveVal(NULL)
  ineq_results <- reactiveVal(NULL)

  # Get data based on selected indicator and dimension
  get_inequality_data <- function(indicator, dimension) {
    if (dimension == "wealth") {
      labels <- c("Q1 (Poorest)", "Q2", "Q3", "Q4", "Q5 (Richest)")
      pop_shares <- rep(0.2, 5)

      values <- switch(indicator,
        "u5mr" = nfhs5_mortality_by_wealth$u5mr,
        "imr" = nfhs5_mortality_by_wealth$imr,
        "nmr" = nfhs5_mortality_by_wealth$nmr,
        "le" = life_expectancy_by_wealth$le_both,
        "hale" = life_expectancy_by_wealth$hale_both,
        "htn" = round((nfhs5_risk_factors_by_wealth$hypertension_male +
                        nfhs5_risk_factors_by_wealth$hypertension_female) / 2, 1),
        "diabetes" = round((nfhs5_risk_factors_by_wealth$diabetes_male +
                            nfhs5_risk_factors_by_wealth$diabetes_female) / 2, 1),
        "tobacco" = nfhs5_risk_factors_by_wealth$tobacco_men,
        "public_util" = healthcare_utilization_by_wealth$public_outpatient_pct,
        "oope" = healthcare_utilization_by_wealth$oop_annual_inr,
        rep(NA, 5)
      )
    } else if (dimension == "caste") {
      labels <- nfhs5_by_caste$group
      # Approx population shares: ST ~8.6%, SC ~16.6%, OBC ~43.8%, General ~31%
      pop_shares <- c(0.086, 0.166, 0.438, 0.310)

      values <- switch(indicator,
        "u5mr" = nfhs5_by_caste$u5mr,
        "imr" = nfhs5_by_caste$imr,
        "hale" = nfhs5_by_caste$hale_both,
        "le" = nfhs5_by_caste$le_both,
        "htn" = nfhs5_by_caste$hypertension_pct,
        "diabetes" = nfhs5_by_caste$diabetes_pct,
        rep(NA, length(labels))
      )
    } else if (dimension == "location") {
      labels <- nfhs5_by_location$location
      # Census 2011: Rural 68.8%, Urban 31.2%
      pop_shares <- c(0.688, 0.312)

      values <- switch(indicator,
        "u5mr" = nfhs5_by_location$u5mr,
        "imr" = nfhs5_by_location$imr,
        "nmr" = nfhs5_by_location$nmr,
        "hale" = nfhs5_by_location$hale_both,
        "le" = nfhs5_by_location$le_both,
        rep(NA, length(labels))
      )
    } else if (dimension == "state") {
      labels <- nfhs5_by_state$state
      # Approximate population shares (Census 2011 proportions for these 15 states)
      pop_shares <- c(0.086, 0.060, 0.166, 0.057, 0.021,
                      0.035, 0.027, 0.026, 0.075, 0.050,
                      0.093, 0.041, 0.051, 0.060, 0.028)
      pop_shares <- pop_shares / sum(pop_shares)

      values <- switch(indicator,
        "u5mr" = nfhs5_by_state$u5mr,
        "imr" = nfhs5_by_state$imr,
        "hale" = nfhs5_by_state$hale_both,
        "le" = nfhs5_by_state$le_both,
        rep(NA, length(labels))
      )
    }

    if (all(is.na(values))) return(NULL)

    list(values = values, labels = labels, pop_shares = pop_shares)
  }

  observeEvent(input$run_inequality, {
    data <- get_inequality_data(input$ineq_indicator, input$ineq_dimension)
    if (is.null(data)) {
      showNotification("This indicator is not available for the selected dimension.", type = "warning")
      return()
    }

    ineq_data(data)

    # Determine type for PAR/PAF
    mortality_indicators <- c("u5mr", "imr", "nmr", "oope", "htn", "diabetes", "tobacco")
    ind_type <- ifelse(input$ineq_indicator %in% mortality_indicators, "adverse", "favourable")

    results <- compute_all_inequality(
      health_values = data$values,
      population_shares = data$pop_shares,
      epsilon = input$ineq_epsilon,
      type = ind_type,
      labels = data$labels
    )
    ineq_results(results)
  })

  # Summary table
  output$ineq_summary_table <- DT::renderDT({
    req(ineq_results())
    DT::datatable(
      ineq_results()$summary,
      options = list(dom = 't', pageLength = 15, ordering = FALSE),
      rownames = FALSE
    ) %>% DT::formatStyle("Type",
      backgroundColor = DT::styleEqual(c("Absolute", "Relative"), c("#d4edda", "#cce5ff"))
    )
  })

  # Equiplot
  output$ineq_equiplot <- plotly::renderPlotly({
    req(ineq_data())
    d <- ineq_data()

    indicator_names <- c(u5mr="Under-5 Mortality Rate", imr="Infant Mortality Rate",
                        nmr="Neonatal Mortality Rate", le="Life Expectancy (years)",
                        hale="HALE (years)", htn="Hypertension (%)", diabetes="Diabetes (%)",
                        tobacco="Tobacco Use (%)", public_util="Public Facility Use (%)",
                        oope="OOP Expenditure (INR)")
    ylab <- indicator_names[input$ineq_indicator]

    df <- data.frame(
      subgroup = factor(d$labels, levels = d$labels),
      value = d$values,
      x = 1
    )

    p <- ggplot(df, aes(x = x, y = value)) +
      geom_line(aes(group = 1), color = "#2c3e50", linewidth = 1.5) +
      geom_point(aes(color = subgroup), size = 6) +
      coord_flip() +
      labs(y = ylab, x = "", color = "Subgroup",
           title = paste0("Equiplot: ", ylab, " by ", input$ineq_dimension)) +
      theme_minimal(base_size = 14) +
      theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
            legend.position = "bottom")

    plotly::ggplotly(p) %>% plotly::layout(legend = list(orientation = "h", y = -0.15))
  })

  # Bar chart
  output$ineq_barchart <- plotly::renderPlotly({
    req(ineq_data())
    d <- ineq_data()

    indicator_names <- c(u5mr="Under-5 Mortality Rate", imr="Infant Mortality Rate",
                        nmr="Neonatal Mortality Rate", le="Life Expectancy (years)",
                        hale="HALE (years)", htn="Hypertension (%)", diabetes="Diabetes (%)",
                        tobacco="Tobacco Use (%)", public_util="Public Facility Use (%)",
                        oope="OOP Expenditure (INR)")
    ylab <- indicator_names[input$ineq_indicator]

    df <- data.frame(
      subgroup = factor(d$labels, levels = d$labels),
      value = d$values
    )

    mean_val <- sum(d$values * d$pop_shares)

    p <- ggplot(df, aes(x = subgroup, y = value, fill = subgroup)) +
      geom_col(width = 0.7, show.legend = FALSE) +
      geom_hline(yintercept = mean_val, linetype = "dashed", color = "red", linewidth = 0.8) +
      annotate("text", x = 0.5, y = mean_val, label = paste0("Mean = ", round(mean_val, 1)),
               vjust = -0.5, hjust = 0, color = "red", size = 3.5) +
      labs(y = ylab, x = "", title = paste0(ylab, " by ", input$ineq_dimension)) +
      scale_fill_viridis_d(option = "D") +
      theme_minimal(base_size = 13) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))

    plotly::ggplotly(p)
  })

  # Concentration curve
  output$ineq_conc_curve <- plotly::renderPlotly({
    req(ineq_data())
    d <- ineq_data()

    cc_data <- concentration_curve_data(d$values, d$pop_shares)
    ci_val <- ineq_results()$ci$value

    p <- ggplot(cc_data, aes(x = cum_population, y = cum_health)) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey50") +
      geom_line(color = "#2980b9", linewidth = 1.5) +
      geom_point(color = "#2980b9", size = 3) +
      geom_ribbon(aes(ymin = cum_population, ymax = cum_health), alpha = 0.15, fill = "#2980b9") +
      labs(x = "Cumulative Population Share (poorest to richest)",
           y = "Cumulative Health Share",
           title = paste0("Concentration Curve (CI = ", round(ci_val, 4), ")")) +
      theme_minimal(base_size = 14) +
      xlim(0, 1) + ylim(0, 1)

    plotly::ggplotly(p)
  })

  # Atkinson sensitivity across epsilon
  output$ineq_atkinson_sensitivity <- plotly::renderPlotly({
    req(ineq_data())
    d <- ineq_data()

    eps_range <- seq(0, 5, by = 0.25)
    atk_values <- sapply(eps_range, function(e) {
      calculate_atkinson_ineq(d$values, d$pop_shares, e)$value
    })

    df <- data.frame(epsilon = eps_range, atkinson = atk_values)

    p <- ggplot(df, aes(x = epsilon, y = atkinson)) +
      geom_line(color = "#e74c3c", linewidth = 1.2) +
      geom_point(color = "#e74c3c", size = 2) +
      geom_vline(xintercept = input$ineq_epsilon, linetype = "dashed", color = "#2980b9") +
      annotate("text", x = input$ineq_epsilon + 0.15, y = max(atk_values, na.rm = TRUE) * 0.9,
               label = paste0("ε = ", input$ineq_epsilon), color = "#2980b9", size = 4) +
      labs(x = "Inequality Aversion (ε)", y = "Atkinson Index",
           title = "Atkinson Index Sensitivity to Inequality Aversion") +
      theme_minimal(base_size = 14) +
      ylim(0, NA)

    plotly::ggplotly(p)
  })

} # end server

shinyApp(ui, server)
