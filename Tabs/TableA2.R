# =====================================================================
# Table A-2 (t-table): one-tailed cutoffs on the left, two-tailed on the right
# =====================================================================
ta2_app <- local({
  t_df   <- c(1:30, seq(35, 100, 5))
  alphas <- c(.10, .05, .01)
  # Last row (infinite df) is the normal curve, reported as printed in the handout
  inf_row <- c(1.282, 1.645, 2.327, 1.645, 1.960, 2.576)

  # Small white curve icon for the purple header: shade the right tail ("one")
  # or both tails ("two"), with a line at each cutoff
  mini_t <- function(tails = c("one", "two")) {
    tails <- match.arg(tails)
    w <- 96; h <- 34; base <- 27; top <- 4; cut <- 1.65
    px <- function(x) (x + 3.4) / 6.8 * w
    py <- function(x) base - dnorm(x) / dnorm(0) * (base - top)
    xs <- seq(-3.4, 3.4, length.out = 70)
    curve <- paste(sprintf("%.1f,%.1f", px(xs), py(xs)), collapse = " ")
    shade <- function(a, b) {
      fx <- seq(a, b, length.out = 20)
      sprintf('<polygon points="%s" fill="rgba(255,255,255,.6)"/>',
              paste(c(sprintf("%.1f,%.1f", px(a), base), sprintf("%.1f,%.1f", px(fx), py(fx)),
                      sprintf("%.1f,%.1f", px(b), base)), collapse = " "))
    }
    cuts <- if (tails == "one") cut else c(-cut, cut)
    paste0(
      sprintf('<svg width="%d" height="%d" viewBox="0 0 %d %d" style="display:block;margin:2px auto 4px;">', w, h, w, h),
      shade(cut, 3.4), if (tails == "two") shade(-3.4, -cut) else "",
      sprintf('<polyline points="%s" fill="none" stroke="#fff" stroke-width="1.3"/>', curve),
      sprintf('<line x1="0" y1="%d" x2="%d" y2="%d" stroke="#fff" stroke-width="1"/>', base, w, base),
      paste(sprintf('<line x1="%.1f" y1="%d" x2="%.1f" y2="%.1f" stroke="#fff" stroke-width="1"/>',
                    px(cuts), base, px(cuts), py(cuts)), collapse = ""),
      "</svg>")
  }

  a_lab <- function(a) sub("^0", "", sprintf("%.2f", a))
  vals  <- function(df) c(qt(1 - alphas, df), qt(1 - alphas / 2, df))

  rows <- c(
    lapply(t_df, function(df) tags$tr(tags$td(class = "lbl", df),
                                      lapply(vals(df), function(v) tags$td(sprintf("%.3f", v))))),
    list(tags$tr(class = "inf-row", tags$td(class = "lbl", HTML("&infin;")),
                 lapply(inf_row, function(v) tags$td(sprintf("%.3f", v))))))

  ui <- tagList(
    br(),
    p(strong("Table A-2."), "Cutoff scores for the t distribution. One-tailed tests are on the left and",
      "two-tailed tests are on the right. If your df is not in the table, use the next lower df."),
    div(class = "tab-wrap",
        tags$table(class = "stat-tab",
                   tags$thead(
                     tags$tr(tags$th(rowspan = 2, class = "df-h", "df"),
                             tags$th(colspan = 3, class = "grp-h", HTML(mini_t("one")), "One-Tailed Tests"),
                             tags$th(colspan = 3, class = "grp-h", HTML(mini_t("two")), "Two-Tailed Tests")),
                     tags$tr(lapply(rep(alphas, 2), function(a) tags$th(class = "a-h", a_lab(a))))),
                   tags$tbody(rows)))
  )

  css <- scope_css("
    .tab-wrap { max-height: 75vh; overflow-y: auto; display: inline-block; border: 1px solid #e3dccf; border-radius: 8px; }
    .stat-tab { border-collapse: separate; border-spacing: 0; font-size: 0.95em; background: #fff; }
    .stat-tab th { background: #582C83; color: #fff; text-align: center; padding: 4px 16px; font-weight: 600; }
    .stat-tab thead { position: sticky; top: 0; z-index: 2; }
    .stat-tab thead tr:nth-child(2) th { border-top: 1px solid rgba(255,255,255,.35); }
    .stat-tab .grp-h { border-left: 2px solid #fff; padding-bottom: 6px; }
    .stat-tab .df-h { vertical-align: bottom; }
    .stat-tab td { text-align: center; padding: 3px 16px; border-bottom: 1px solid #eee5d8; }
    .stat-tab tbody tr:nth-child(even) td { background: #f7f3fa; }
    .stat-tab td.lbl { font-weight: bold; }
    .stat-tab td:nth-child(5), .stat-tab th.a-h:nth-child(4) { border-left: 2px solid #582C83; }
    .stat-tab .inf-row td { border-top: 2px solid #582C83; }
  ", ".app-ta2")

  server <- function(input, output, session) {}

  list(ui = ui, css = css, server = server)
})
