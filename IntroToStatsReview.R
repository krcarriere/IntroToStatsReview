library(shiny)
library(ggplot2)
library(bslib)

# =====================================================================
# Statistics Practice: one app with dropdown menus along the top
# Each original app lives in its own local() block below, so helpers
# with the same name in different apps (fmt_p, page_ui, quiz_card, ...)
# never collide. Each block returns its page UIs, its CSS (scoped to its
# own pages), and its server. The navbar at the bottom assembles them.
# =====================================================================

src <- function(f) source(f, local = parent.frame())
src("global_helpers.R")
src("Tabs/TTestShared.R")
src("Tabs/ANOVAShared.R")

src("Tabs/OneSampleTTest.R")
src("Tabs/IndependentTTest.R")
src("Tabs/DependentTTest.R")
src("Tabs/OneWayANOVA.R")
src("Tabs/TwoWayANOVA.R")
src("Tabs/DistributionShape.R")
src("Tabs/Variability.R")
src("Tabs/CohensD.R")
src("Tabs/TypeErrors.R")
src("Tabs/Frequency.R")
src("Tabs/CentralTendency.R")
src("Tabs/ZScores.R")
src("Tabs/APAWriteUps.R") 
src("Tabs/ANOVAEffectSize.R")
src("Tabs/ANOVAVariances.R")
src("Tabs/TestIdentification.R")
src("Tabs/BarChartCheck.R")   
src("Tabs/HandTTest.R")
src("Tabs/PValues.R")
src("Tabs/NormalDistribution.R")
src("Tabs/CentralLimitTheorem.R")
src("Tabs/Scatterplots.R")
src("Tabs/Correlations.R")
src("Tabs/JamoviANOVA.R")
src("Tabs/JamoviRegression.R")
src("Tabs/TableA1.R")
src("Tabs/TableA2.R")
src("Tabs/TableA3.R")
src("Tabs/Home.R")

# =====================================================================
# App
# =====================================================================
global_css <- '
body { background: #ffffff; }
body > .container-fluid { padding-left: 0; padding-right: 0; }
.navbar { background: linear-gradient(135deg, #3e1f5d 0%, #582C83 100%) !important;
          border: none; border-radius: 0; margin-bottom: 0; }
.navbar .navbar-brand, .navbar .nav-link, .navbar .navbar-nav > li > a { color: #ffffff !important; }
.navbar .navbar-brand { font-weight: bold; }
.navbar .nav-link:hover, .navbar .nav-link.active, .navbar .show > .nav-link {
  background: rgba(255,255,255,0.15); border-radius: 6px; }
.dropdown-menu .dropdown-item.active, .dropdown-menu .dropdown-item:active { background: #582C83; color: #fff; }
.pane { padding: 10px 30px 30px 30px; }
.app-anova .selectize-control, .app-ttest .selectize-control { min-width: 140px; }
'

# Wrap a page in its app's CSS scope
app_page <- function(title, scope, content, pad = FALSE, value = title)
  tabPanel(title, div(class = paste(scope, if (pad) "pane"), content), value = value)

ui <- navbarPage(
  title = "Statistics Practice",
  id = "main_nav",
  theme = custom_theme,
  header = tags$head(tags$style(HTML(
    paste(
      global_css, base_css, checks_css, last_css, ttest_css, anova_css,
      dist_app$css, bar_app$css, pv_app$css, nd_app$css,
      clt_app$css, za_app$css, vc_app$css,cd_app$css, 
      te_app$css, es_app$css, aovvar_app$css, 
      ti_app$css, apa_app$css, ta2_app$css, ta3_app$css,
      ht_app$css, fq_app$css, ct_app$css, zs_app$css,
      sc_app$css, cr_app$css, ja_app$css, rc_app$css, home_app$css,
      sep = "\n")))),

  app_page("Home", "app-home", home_app$ui),

  navbarMenu("Core Skills",
             app_page("Bar Chart Check", "app-skill app-checks app-bar", bar_app$ui, pad = TRUE),
             app_page("p-Values",              "app-skill app-pv",  pv_app$ui,  pad = TRUE),
             app_page("Test Identification", "app-skill app-checks app-ti", ti_app$ui, pad = TRUE),
             app_page("APA Write-Ups", "app-skill app-checks app-apa", apa_app$ui, pad = TRUE),
             app_page("Regression Coefficients (Or Core)", "app-skill app-checks app-ttest app-last", rc_app$ui("rc_core"), pad = TRUE, value = "rc_core_page")
  ),
  navbarMenu("Descriptive Statistics",
             app_page("Frequency Tables & Histograms", "app-skill app-checks app-fq", fq_app$ui, pad = TRUE),
             app_page("Central Tendency",              "app-skill app-checks app-ct", ct_app$ui, pad = TRUE),
             app_page("Distribution Shape",            "app-dist", dist_app$ui, pad = TRUE),
             app_page("Variability",             "app-skill app-checks",        vc_app$ui, pad = TRUE),
             app_page("z-Scores",                      "app-skill app-checks app-zs", zs_app$ui, pad = TRUE)
  ),
  navbarMenu("Inferential Statistics",
             app_page("Normal Distribution",   "app-skill app-nd",  nd_app$ui,  pad = TRUE),
             app_page("Central Limit Theorem", "app-skill app-clt", clt_app$ui, pad = TRUE),
             app_page("Effect Size (Cohen's d)", "app-skill app-checks app-cd", cd_app$ui, pad = TRUE),
             app_page("Type I & Type II Errors", "app-skill app-checks app-te", te_app$ui, pad = TRUE),
             app_page("Hand-Calculating t-Tests", "app-skill app-checks app-ht", ht_app$ui, pad = TRUE)
             
  ),
  navbarMenu("Advanced Inf. Statistics",
             app_page("ANOVA Variances", "app-skill app-checks app-vb", aovvar_app$ui, pad = TRUE),
             app_page("ANOVA Effect Size (Partial η²)", "app-skill app-checks app-es", es_app$ui, pad = TRUE),
             app_page("One-Way ANOVA Table", "app-anova", aov1_app$ui),
             app_page("Two-Way ANOVA Table", "app-anova", aov2_app$ui),
             app_page("Scatterplot Shapes",      "app-skill app-checks app-last app-sc",           sc_app$ui, pad = TRUE),
             app_page("Correlations",            "app-skill app-checks app-ttest app-last",        cr_app$ui, pad = TRUE)
             
  ),
  navbarMenu("Software",
             app_page("One Sample t-Test",          "app-ttest", t1_app$ui),
             app_page("Independent Samples t-Test", "app-ttest", t2_app$ui),
             app_page("Dependent Samples t-Test",   "app-ttest", t3_app$ui),
             app_page("ANOVA Output", "app-skill app-checks app-ttest app-last app-ja", ja_app$ui, pad = TRUE),
             app_page("Regression Coefficients (Or Core)", "app-skill app-checks app-ttest app-last",        rc_app$ui("rc_soft"), pad = TRUE, value = "rc_soft_page")
  ),
  navbarMenu("Reference Tables",
  app_page("Table A-1", "app-skill app-za",  za_app$ui,  pad = TRUE),
  app_page("Table A-2", "app-skill app-ta2", ta2_app$ui, pad = TRUE),
  app_page("Table A-3", "app-skill app-ta3", ta3_app$ui, pad = TRUE)
  )
  
  
)

server <- function(input, output, session) {
  home_app$server(input, output, session)
  dist_app$server(input, output, session)
  pv_app$server(input, output, session)
  nd_app$server(input, output, session)
  clt_app$server(input, output, session)
  za_app$server(input, output, session)
  vc_app$server(input, output, session)
  cd_app$server(input, output, session)
  te_app$server(input, output, session)
  es_app$server(input, output, session)
  aovvar_app$server(input, output, session)
  ti_app$server(input, output, session)
  sc_app$server(input, output, session)
  cr_app$server(input, output, session)
  ja_app$server(input, output, session)
  rc_app$server("rc_core")   # Core Skills copy
  rc_app$server("rc_soft") 
  apa_app$server(input, output, session)
  t1_app$server(input, output, session)
  t2_app$server(input, output, session)
  t3_app$server(input, output, session)
  aov1_app$server(input, output, session)
  aov2_app$server(input, output, session)
  bar_app$server(input, output, session)
  ht_app$server(input, output, session)
  fq_app$server(input, output, session)
  ct_app$server(input, output, session)
  zs_app$server(input, output, session)
  ta2_app$server(input, output, session)
  ta3_app$server(input, output, session)
}

shinyApp(ui, server)
