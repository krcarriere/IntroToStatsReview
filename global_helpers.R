
# Same theme as the in-class activity app
custom_theme <- bs_theme(
  bootswatch = "flatly",
  bg = "#F5F5F5",
  fg = "#333333",
  primary = "#582C83",    # purple
  secondary = "#85714D",  # gold
  success = "#83BD54",
  info = "#9DD1CB",
  warning = "#5F380F"
)

# Prefix every selector in a CSS string with a scope class so one app's
# styles (e.g., .quiz, .cell, .fb) never leak into another app's pages

scope_css <- function(css, scope){
  css   <- gsub("/\\*.*?\\*/", "", css, perl = TRUE)
  rules <- regmatches(css, gregexpr("[^{}]+\\{[^{}]*\\}", css))[[1]]
  vapply(rules, function(r) {
    brace <- regexpr("{", r, fixed = TRUE)
    sels  <- trimws(strsplit(substr(r, 1, brace - 1), ",")[[1]])
    sels  <- ifelse(grepl("^body\\b", sels, perl = TRUE), sub("^body", scope, sels), paste(scope, sels))
    paste(paste(sels, collapse = ", "), substr(r, brace, nchar(r)))
  }, character(1), USE.NAMES = FALSE) |> paste(collapse = "\n")
}

verdict <- function(ok, detail = NULL) {
  div(class = "verdict", style = paste0("color:", if (ok) ok_col else bad_col),
      if (ok) "✔ Correct!" else "✘ Not quite",
      if (!is.null(detail)) div(class = "detail", HTML(detail)))
}
mark     <- function(ok) span(class = "mk", style = paste0("color:", if (ok) ok_col else bad_col), if (ok) "✔" else "✘")
key_mark <- function(label, ok, key) tags$span(class = "clt-mark", style = paste0("color:", if (ok) ok_col else bad_col),
                                               paste0(if (ok) "✔ " else "✘ ", label, if (!ok) paste0(" (correct: ", key, ")") else ""))
num_ok   <- function(x, key, tol) !is.null(x) && !is.na(x) && abs(x - key) <= tol
fmt      <- function(x, d = 2) formatC(x, format = "f", digits = d)
fmt_d    <- function(x) sub("^(-?)0\\.", "\\1.", fmt(x))          # APA style: -.55
shuffle  <- function(correct, wrong) { opts <- c(correct, wrong); o <- sample(length(opts)); list(text = opts[o], correct = which(o == 1)) }
mc_radio <- function(id, mc) radioButtons(id, NULL, selected = character(0), width = "100%",
                                          choiceNames = lapply(mc$text, HTML), choiceValues = as.character(seq_along(mc$text)))
eq_box   <- function(...) tags$details(class = "eq-box", tags$summary("Equations"), div(class = "eq-body", ...))
eq_line  <- function(x) div(class = "eq", HTML(x))
eq_note  <- function(x) div(class = "eq-note", HTML(x))

ok_col <- "#4E8A2B"
bad_col <- "#C0392B"
purple <- "#582C83"


pill_radio <- function(id, choices, stacked = FALSE)
  div(class = paste("pill-group",
                    if (stacked) "stacked"),
      radioButtons(id, NULL, choices = choices, selected = character(0),
                   inline = !stacked, width = "100%"))

clamp    <- function(x) pmin(pmax(x, 0), 20)
fmt_p    <- function(p) if (p < .001) "< .001" else sub("^0", "", formatC(p, format = "f", digits = 3))
fmt_a    <- function(a) sub("^0", "", formatC(a, format = "f", digits = 2))
alphas <- c(.01, .05, .10)
new_seed <- function() { set.seed(NULL); sample.int(99999, 1) }


# ---- Shared normal-curve helpers (used by p-Values and Normal Distribution) ----
# Table A-1 rounding: push |z| out to the next hundredth (e.g., .674 -> .68)
round_out <- function(z) sign(z) * ceiling(round(abs(z) * 100, 8)) / 100

curve_df <- function() {
  d <- data.frame(x = seq(-4, 4, length.out = 801))
  d$y <- dnorm(d$x)
  d
}

curve_theme <- function(g, ymax = 0.47) {
  g +
    scale_x_continuous(breaks = -4:4, limits = c(-4, 4)) +
    scale_y_continuous(limits = c(0, ymax), expand = c(0, 0)) +
    labs(x = "z-score", y = NULL) +
    theme_minimal(base_size = 14) +
    theme(axis.text.y = element_blank(), panel.grid.minor = element_blank())
}

lab_x <- function(x) min(max(x, -3.2), 3.2)

# ---- Shared look for every practice tab (any page with class "app-skill") ----
# Buttons, stem box, question cards, verdicts, and pill-style radio buttons.
# Needs scope_css(), so source this file after scope_css is defined.
base_css <- scope_css("
  .btn-primary { background-color: #582C83 !important; border-color: #85714D !important; }
  .round-btn { border-radius: 10px; padding: 10px 22px; }
  .stem { font-size: 1.2em; background: #f7f3fa; border-left: 5px solid #582C83;
          border-radius: 10px; padding: 14px 18px; margin-bottom: 20px; }
  .qcard { border: 1px solid #e3dccf; border-radius: 10px; padding: 16px 18px; margin-bottom: 18px; }
  .qcard h5 { color: #582C83; font-weight: bold; margin-bottom: 12px; }
  .verdict { font-size: 1.15em; font-weight: bold; margin-top: 10px; }
  .verdict .detail { font-size: 0.85em; font-weight: normal; color: #333; margin-top: 4px; }
  .clt-marks { margin-top: 6px; display: flex; flex-wrap: wrap; gap: 6px 22px; font-weight: bold; }
  .clt-note { color: #333; font-size: 0.92em; margin-top: 6px; }
  .pill-group .shiny-options-group { display: flex; gap: 8px; width: 100%; }
  .pill-group.stacked .shiny-options-group { flex-direction: column; }
  .pill-group .radio, .pill-group .radio-inline,
  .pill-group .form-check, .pill-group .form-check-inline {
    flex: 1; margin: 0 !important; padding: 0 !important;
  }
  .pill-group input[type=radio] { position: absolute; opacity: 0; pointer-events: none; }
  .pill-group .shiny-options-group label {
    display: block; width: 100%; margin: 0 !important; padding: 10px 14px !important;
    text-align: center; cursor: pointer; font-weight: 500;
    border: 2px solid #582C83; border-radius: 10px;
    background: #fff; color: #582C83;
    transition: background .15s, color .15s, box-shadow .15s;
  }
  .pill-group.mc .shiny-options-group label { text-align: left; font-weight: normal; color: #333; }
  .pill-group .shiny-options-group label:hover { background: #f1ebf6; }
  .pill-group .shiny-options-group label:has(input:checked) {
    background: #582C83; color: #fff; box-shadow: 0 2px 6px rgba(88,44,131,.35);
  }
  .pill-group .shiny-input-container { width: 100%; }
  .pill-group .control-label { display: block; margin-bottom: 8px; font-weight: bold; color: #582C83; }
", ".app-skill")


# ---- Shared look for equation boxes, tables, and check marks ----------------
# (any page with class "app-checks": Variability, Cohen's d, ANOVA, Frequency,
#  Bar Chart, and others). Needs scope_css(), like base_css.
checks_css <- scope_css("
  .eq-box { border: 1px solid #e3dccf; border-radius: 10px; margin-bottom: 18px; background: #fff; }
  .eq-box > summary { cursor: pointer; padding: 10px 18px; font-weight: bold; color: #582C83; }
  .eq-body { padding: 2px 18px 12px 18px; }
  .eq { font-family: 'Cambria Math', 'Times New Roman', serif; font-size: 17px; padding: 6px 0 2px 0; }
  .eq-note { font-size: 0.92em; color: #555; padding-left: 14px; }
  .vc-table { border-collapse: collapse; margin-bottom: 6px; }
  .vc-table th, .vc-table td { border: 1px solid #e3dccf; padding: 6px 10px; text-align: center; vertical-align: middle; }
  .vc-table th { background: #582C83; color: #fff; }
  .vc-table td.lbl { font-weight: bold; text-align: left; white-space: nowrap; }
  .vc-table .form-group { margin: 0; display: inline-block; }
  .vc-table .shiny-input-container { width: auto !important; }
  .vc-table input { width: 90px !important; text-align: center; }
  .mk { font-weight: bold; margin-left: 4px; }
  .stat-row { display: flex; gap: 24px; flex-wrap: wrap; }
", ".app-checks")


# ---- Shared helpers for the jamovi-style output tabs ------------------------
# (Correlations, jamovi ANOVA Output, Regression Coefficients)
f3   <- function(x) gsub("-", "\u2212", formatC(x, format = "f", digits = 3))   # jamovi-style numbers (true minus sign)
fp3  <- function(p) if (p < .001) "< .001" else formatC(p, format = "f", digits = 3)
ptxt <- function(p) if (p < .001) "&lt; .001" else paste("=", sub("^0", "", formatC(p, format = "f", digits = 3)))
jtbl <- function(title, head, rows, note = NULL, ncol = length(head)) tags$div(
  tags$div(class = "jmv-table-title", title),
  tags$table(class = "jmv", tags$thead(tags$tr(lapply(head, function(h) tags$th(HTML(h))))),
             tags$tbody(rows),
             if (!is.null(note)) tags$tfoot(tags$tr(tags$td(colspan = ncol, HTML(note)))))
)
td <- function(x, lbl = FALSE) tags$td(class = if (lbl) "lbl", HTML(as.character(x)))

# ---- Shared look for those tabs (any page with class "app-last") ----------
last_css <- scope_css("
  .jmv-wrap { overflow-x: auto; font-family: 'Segoe UI', -apple-system, 'Helvetica Neue', Arial, sans-serif; color: #333; }
  .jmv-wrap table.jmv { margin-bottom: 26px; }
  .jmv-sec { color: #3e6da9; font-size: 22px; font-weight: 700; margin: 6px 0 14px 0; }
  .hint { color: #555; font-size: 0.95em; margin: 0 0 14px 0; }
  .sub-q { font-weight: bold; color: #582C83; margin: 12px 0 6px 0; }
", ".app-last")
