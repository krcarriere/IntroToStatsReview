# =====================================================================
# Home page: landing tab with clickable cards for every section
# Each link's value must match a tab's value in the navbarPage
# (tab values default to the tab title; see app_page()).
# =====================================================================
home_app <- local({

  sections <- list(
    list(name = "Core Skills",
         blurb = "Skills everyone needs to pass.",
         tabs = c("Bar Chart Check"                   = "Bar Chart Check",
                  "p-Values"                          = "p-Values",
                  "Test Identification"               = "Test Identification",
                  "APA Write-Ups"                     = "APA Write-Ups",
                  "Regression Coefficients (Or Core)" = "rc_core_page")),
    list(name = "Descriptive Statistics",
         blurb = "Summarizing and describing data.",
         tabs = c("Frequency Tables & Histograms" = "Frequency Tables & Histograms",
                  "Central Tendency"              = "Central Tendency",
                  "Distribution Shape"            = "Distribution Shape",
                  "Variability"                   = "Variability",
                  "z-Scores"                      = "z-Scores")),
    list(name = "Inferential Statistics",
         blurb = "Foundations of drawing conclusions from samples.",
         tabs = c("Normal Distribution"      = "Normal Distribution",
                  "Central Limit Theorem"    = "Central Limit Theorem",
                  "Effect Size (Cohen's d)"  = "Effect Size (Cohen's d)",
                  "Type I & Type II Errors"  = "Type I & Type II Errors",
                  "Hand-Calculating t-Tests" = "Hand-Calculating t-Tests")),
    list(name = "Advanced Inf. Statistics",
         blurb = "ANOVA and correlation.",
         tabs = c("ANOVA Variances"                = "ANOVA Variances",
                  "ANOVA Effect Size (Partial η²)" = "ANOVA Effect Size (Partial η²)",
                  "One-Way ANOVA Table"            = "One-Way ANOVA Table",
                  "Two-Way ANOVA Table"            = "Two-Way ANOVA Table",
                  "Scatterplot Shapes"             = "Scatterplot Shapes",
                  "Correlations"                   = "Correlations")),
    list(name = "Software",
         blurb = "Reading jamovi output.",
         tabs = c("One Sample t-Test"                 = "One Sample t-Test",
                  "Independent Samples t-Test"        = "Independent Samples t-Test",
                  "Dependent Samples t-Test"          = "Dependent Samples t-Test",
                  "ANOVA Output"                      = "ANOVA Output",
                  "Regression Coefficients (Or Core)" = "rc_soft_page")),
    list(name = "Reference Tables",
         blurb = "Tables for hand calculations.",
         tabs = c("Table A-1" = "Table A-1",
                  "Table A-2" = "Table A-2",
                  "Table A-3" = "Table A-3"))
  )

  # Flat lookup: link id -> tab value
  link_ids <- c()
  link_targets <- c()
  for (s in seq_along(sections)) {
    for (t in seq_along(sections[[s]]$tabs)) {
      id <- sprintf("home_go_%d_%d", s, t)
      link_ids <- c(link_ids, id)
      link_targets <- c(link_targets, unname(sections[[s]]$tabs[t]))
    }
  }

  section_card <- function(s_idx) {
    s <- sections[[s_idx]]
    div(class = "home-card",
        div(class = "home-card-head", s$name),
        div(class = "home-card-body",
            p(class = "home-blurb", s$blurb),
            tags$ul(lapply(seq_along(s$tabs), function(t)
              tags$li(actionLink(sprintf("home_go_%d_%d", s_idx, t),
                                 names(s$tabs)[t])))))
    )
  }

  # Switching to a tab inside a navbarMenu leaves that dropdown open;
  # this closes any open navbar dropdown right after the switch.
  close_js <- "
Shiny.addCustomMessageHandler('home_close_dropdowns', function(x) {
  setTimeout(function() {
    document.querySelectorAll('.navbar .dropdown-toggle').forEach(function(t) {
      if (window.bootstrap && bootstrap.Dropdown) {
        var d = bootstrap.Dropdown.getInstance(t);
        if (d) d.hide();
      }
      t.classList.remove('show');
      t.setAttribute('aria-expanded', 'false');
    });
    document.querySelectorAll('.navbar .dropdown-menu.show').forEach(function(m) {
      m.classList.remove('show');
    });
    window.scrollTo(0, 0);
  }, 50);
});
"

  ui <- div(
    tags$script(HTML(close_js)),
    div(class = "home-hero",
        h1("Statistics Practice"),
        p("Practice the skills from the course. Pick a skill below, or use the menus along the top.")),
    div(class = "home-grid", lapply(seq_along(sections), section_card))
  )

  css <- '
.app-home { padding: 24px 30px 30px 30px; max-width: 1100px; margin: 0 auto; }
.app-home .home-hero { background: linear-gradient(135deg, #3e1f5d 0%, #582C83 100%);
  color: #ffffff; border-radius: 14px; padding: 30px 28px; margin-bottom: 24px; }
.app-home .home-hero h1 { margin: 0 0 6px 0; font-size: 30px; font-weight: bold; color: #ffffff; }
.app-home .home-hero p { margin: 0; font-size: 15px; color: #e6dcf2; }
.app-home .home-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(300px, 1fr)); gap: 18px; }
.app-home .home-card { border: 1px solid #e5e7eb; border-radius: 14px; overflow: hidden; background: #ffffff; }
.app-home .home-card-head { background: #f7f5fa; border-bottom: 1px solid #e5e7eb;
  padding: 12px 18px; color: #3e1f5d; font-size: 17px; font-weight: 600; }
.app-home .home-card-body { padding: 12px 18px 14px 18px; }
.app-home .home-blurb { margin: 0 0 8px 0; color: #6b7280; font-size: 13.5px; }
.app-home ul { margin: 0; padding-left: 18px; }
.app-home li { margin: 3px 0; font-size: 14.5px; }
.app-home li a { color: #582C83; text-decoration: none; }
.app-home li a:hover { text-decoration: underline; }
'

  server <- function(input, output, session) {
    lapply(seq_along(link_ids), function(i) {
      observeEvent(input[[link_ids[i]]], {
        updateNavbarPage(session, "main_nav", selected = link_targets[i])
        session$sendCustomMessage("home_close_dropdowns", list())
      }, ignoreInit = TRUE)
    })
  }

  list(ui = ui, css = css, server = server)
})
