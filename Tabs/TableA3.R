# =====================================================================
# Table A-3 (F-table): each denominator df has three rows (.01, .05, .10),
# numerator df 1-6 across the top
# =====================================================================
ta3_app <- local({
  den_df <- c(1:30, seq(35, 100, 5), Inf)
  num_df <- 1:6
  alphas <- c(.01, .05, .10)

  # F cutoff; infinite denominator df is the chi-square limit
  f_cut <- function(a, n, d) if (is.infinite(d)) qchisq(1 - a, n) / n else qf(1 - a, n, d)

  # Small white F-curve icon (right-skewed, right tail shaded) for the header
  mini_f <- function() {
    w <- 110; h <- 40; base <- 33; top <- 4; xmax <- 5; cut <- 2.6
    dens <- function(x) df(x, 4, 20)
    px <- function(x) 4 + x / xmax * (w - 8)
    pk <- max(dens(seq(.01, xmax, length.out = 400)))
    py <- function(x) base - dens(x) / pk * (base - top)
    xs <- seq(0, xmax, length.out = 80)
    fx <- seq(cut, xmax, length.out = 25)
    paste0(
      sprintf('<svg width="%d" height="%d" viewBox="0 0 %d %d" style="display:block;margin:2px auto 0;">', w, h, w, h),
      sprintf('<polygon points="%s" fill="rgba(255,255,255,.6)"/>',
              paste(c(sprintf("%.1f,%.1f", px(cut), base), sprintf("%.1f,%.1f", px(fx), py(fx)),
                      sprintf("%.1f,%.1f", px(xmax), base)), collapse = " ")),
      sprintf('<polyline points="%s" fill="none" stroke="#fff" stroke-width="1.3"/>',
              paste(sprintf("%.1f,%.1f", px(xs), py(xs)), collapse = " ")),
      sprintf('<line x1="0" y1="%d" x2="%d" y2="%d" stroke="#fff" stroke-width="1"/>', base, w, base),
      sprintf('<line x1="%.1f" y1="%d" x2="%.1f" y2="%.1f" stroke="#fff" stroke-width="1"/>', px(cut), base, px(cut), py(cut)),
      "</svg>")
  }

  a_lab <- function(a) sub("^0", "", sprintf("%.2f", a))

  rows <- unlist(lapply(seq_along(den_df), function(k) {
    d <- den_df[k]
    lapply(seq_along(alphas), function(j) {
      tags$tr(class = paste(if (j == 1) "blk-start", if (k %% 2 == 0) "blk-alt"),
              tags$td(class = "lbl", if (j == 1) HTML(if (is.infinite(d)) "&infin;" else d) else ""),
              tags$td(class = "sig", a_lab(alphas[j])),
              lapply(num_df, function(n) tags$td(sprintf("%.2f", f_cut(alphas[j], n, d)))))
    })
  }), recursive = FALSE)

  ui <- tagList(
    br(),
    p(strong("Table A-3."), "Cutoff scores for the F distribution. Find the denominator df",
      "(error/within-groups df) down the left side and the numerator df (between-groups) across the top.",
      "If your denominator df is not in the table, use the next lower df."),
    div(class = "tab-wrap",
        tags$table(class = "stat-tab",
                   tags$thead(
                     tags$tr(tags$th(colspan = 2, class = "curve-h", HTML(mini_f())),
                             tags$th(colspan = length(num_df), class = "grp-h", "Numerator df")),
                     tags$tr(tags$th("Denominator df"), tags$th("Significance Level"),
                             lapply(num_df, function(n) tags$th(class = "n-h", n)))),
                   tags$tbody(rows)))
  )

  css <- scope_css("
    .tab-wrap { max-height: 75vh; overflow-y: auto; display: inline-block; border: 1px solid #e3dccf; border-radius: 8px; }
    .stat-tab { border-collapse: separate; border-spacing: 0; font-size: 0.95em; background: #fff; }
    .stat-tab th { background: #582C83; color: #fff; text-align: center; padding: 4px 14px; font-weight: 600; }
    .stat-tab thead { position: sticky; top: 0; z-index: 2; }
    .stat-tab thead tr:nth-child(2) th { border-top: 1px solid rgba(255,255,255,.35); }
    .stat-tab .grp-h { vertical-align: bottom; border-left: 2px solid #fff; }
    .stat-tab .curve-h { padding: 2px 8px; }
    .stat-tab td { text-align: center; padding: 3px 14px; }
    .stat-tab td.lbl { font-weight: bold; }
    .stat-tab td.sig { color: #555; border-right: 2px solid #582C83; }
    .stat-tab tr.blk-start td { border-top: 1px solid #d8cfe3; }
    .stat-tab tr.blk-alt td { background: #f7f3fa; }
  ", ".app-ta3")

  server <- function(input, output, session) {}

  list(ui = ui, css = css, server = server)
})
