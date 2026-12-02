# =====================================================================
# Shared machinery for the three jamovi t-test tabs
#   (OneSampleTTest.R, IndependentTTest.R, DependentTTest.R)
# Source this file BEFORE those three. It defines:
#   ttest_env : quiz card, grading, jamovi tables, page_ui/page_server, ...
#               (kept in their own environment so names like quiz_card,
#               page_ui, and fb never clash with ANOVATables.R)
#   ttest_css : styles for any page with class "app-ttest" (also used by
#               Correlations, ANOVA Output, and Regression Coefficients)
# =====================================================================
ttest_env <- local({
  tails      <- c("two.sided", "greater", "less")
  tail_probs <- c(.50, .25, .25)          # share of draws for each alternative
  test_values <- 6:14                     # one-sample test values (never 0)
  stat_choices <- c("Choose..." = "", "N", "Mean", "Median", "SD", "SE",
                    "Statistic", "df", "p", "Effect Size")
  
  # =====================================================================
  # Shared helpers
  # =====================================================================
  pick_tail <- function() sample(tails, 1, prob = tail_probs)
  ha_sym    <- c(two.sided = "&ne;", greater = "&gt;", less = "&lt;")
  
  # Direction of the simulated effect: one-tailed draws that should be
  # significant go the hypothesized way; everything else is random
  effect_sign <- function(tail, want_sig) {
    if (want_sig && tail == "greater") return(1)
    if (want_sig && tail == "less") return(-1)
    sample(c(-1, 1), 1)
  }
  
  fmt2  <- function(x) formatC(x, format = "f", digits = 2)
  
  describe <- function(x) c(n = length(x), mean = mean(x), median = median(x),
                            sd = sd(x), se = sd(x) / sqrt(length(x)))
  
  # ---- Multiple-choice logic (exactly one correct option) ----
  # Two-tailed: significant -> "different" OR correct direction (one offered)
  # One-tailed: only the hypothesized direction may be concluded
  mc_spec <- function(tail, sig, up) {
    right <- if (up) "higher than" else "lower than"
    wrong <- if (up) "lower than"  else "higher than"
    if (tail == "two.sided") {
      if (sig) {
        list(correct = list(TRUE, sample(c("different from", right), 1)),
             wrong   = list(list(FALSE, "different from"), list(TRUE, wrong), list(FALSE, right)))
      } else {
        dirs <- sample(c("higher than", "lower than"))
        list(correct = list(FALSE, "different from"),
             wrong   = list(list(TRUE, "different from"), list(TRUE, dirs[1]), list(TRUE, dirs[2])))
      }
    } else {
      hyp <- if (tail == "greater") "higher than" else "lower than"
      opp <- if (tail == "greater") "lower than"  else "higher than"
      if (sig) {
        list(correct = list(TRUE, hyp),
             wrong   = list(list(FALSE, hyp), list(TRUE, opp), list(FALSE, "different from")))
      } else {
        list(correct = list(FALSE, hyp),
             wrong   = list(list(TRUE, hyp), list(TRUE, opp), list(TRUE, "different from")))
      }
    }
  }
  
  build_mc <- function(spec, render) {
    correct <- render(spec$correct[[1]], spec$correct[[2]])
    wrong   <- vapply(spec$wrong, function(w) render(w[[1]], w[[2]]), character(1))
    shuffle_mc(correct, wrong)
  }
  
  shuffle_mc <- function(correct, wrong) {
    opts <- c(correct, wrong); ord <- sample(length(opts))
    list(options = opts[ord], correct = which(ord == 1))
  }
  
  sig_word <- function(is_sig) if (is_sig) "significantly" else "not significantly"
  
  # ---- Grading ----
  close_to <- function(x, target) !is.null(x) && !is.na(x) && abs(x - round(target, 2)) <= 0.011
  
  # Row 1 must be Mean; row 2 must be SD or SE (same choice across columns)
  grade_desc <- function(d, input, k = 2) {
    stat_val <- function(stat, i) switch(stat, SD = d$sd[i], SE = d$se[i], NA)
    sd_se <- function(x) isTRUE(x %in% c("SD", "SE"))
    if (k == 1) return(list(
      m1 = identical(input$s1a, "Mean") && close_to(input$v1a, d$mean[1]),
      v1 = sd_se(input$s1b) && close_to(input$v1b, stat_val(input$s1b, 1)),
      mismatch = FALSE
    ))
    same <- identical(input$s1b, input$s2b) && sd_se(input$s1b)
    list(
      m1 = identical(input$s1a, "Mean") && close_to(input$v1a, d$mean[1]),
      m2 = identical(input$s2a, "Mean") && close_to(input$v2a, d$mean[2]),
      v1 = same && close_to(input$v1b, stat_val(input$s1b, 1)),
      v2 = same && close_to(input$v2b, stat_val(input$s2b, 2)),
      mismatch = sd_se(input$s1b) && sd_se(input$s2b) && !same
    )
  }
  
  grade_common <- function(ds, input) list(
    sig = identical(input$sig, if (ds$res$p < ds$alpha) "Yes" else "No"),
    mc  = !is.null(input$mc) && as.integer(input$mc) == ds$mc$correct
  )
  
  fb <- function(ok) {
    if (is.null(ok)) return(NULL)
    if (ok) span(class = "fb ok", "Correct") else span(class = "fb bad", "Incorrect")
  }
  
  # ---- jamovi table pieces ----
  jmv_table <- function(title, hdr, body, foot = NULL) tags$div(
    tags$div(class = "jmv-table-title", title),
    tags$table(class = "jmv",
               tags$thead(tags$tr(lapply(hdr, tags$th))),
               tags$tbody(body),
               if (!is.null(foot)) tags$tfoot(foot)
    )
  )
  note_row <- function(html, span) tags$tr(tags$td(colspan = span, HTML(html)))
  
  desc_rows <- function(d, labels) lapply(seq_len(nrow(d)), function(i) tags$tr(
    tags$td(class = "lbl", labels[i]),
    tags$td(d$n[i]), tags$td(fmt2(d$mean[i])), tags$td(fmt2(d$median[i])),
    tags$td(fmt2(d$sd[i])), tags$td(fmt2(d$se[i]))
  ))
  
  # ---- Quiz pieces ----
  num_in  <- function(ns, id) numericInput(ns(id), NULL, value = NA, step = 0.01, width = "110px")
  sel_in  <- function(ns, id) selectInput(ns(id), NULL, choices = stat_choices, width = "140px")
  fb_out  <- function(ns, key) uiOutput(ns(paste0("fb_", key)), inline = TRUE)
  q_block <- function(title, body) div(class = "q", div(class = "q-title", title), div(class = "q-body", body))
  
  # pre = list of list(title, body) for the page-specific opening questions
  quiz_card <- function(ns, pre, heads, desc_title, alpha, mc) {
    k <- length(pre)
    cells <- if (length(heads) == 2) {
      div(class = "q-grid",
          div(class = "q-col-head", heads[1]), div(class = "q-col-head", heads[2]),
          div(class = "cell", sel_in(ns, "s1a"), num_in(ns, "v1a"), fb_out(ns, "m1")),
          div(class = "cell", sel_in(ns, "s2a"), num_in(ns, "v2a"), fb_out(ns, "m2")),
          div(class = "cell", sel_in(ns, "s1b"), num_in(ns, "v1b"), fb_out(ns, "v1")),
          div(class = "cell", sel_in(ns, "s2b"), num_in(ns, "v2b"), fb_out(ns, "v2"))
      )
    } else {
      div(class = "q-grid one",
          div(class = "q-col-head", heads[1]),
          div(class = "cell", sel_in(ns, "s1a"), num_in(ns, "v1a"), fb_out(ns, "m1")),
          div(class = "cell", sel_in(ns, "s1b"), num_in(ns, "v1b"), fb_out(ns, "v1"))
      )
    }
    div(class = "quiz",
        div(class = "quiz-head", "Questions"),
        lapply(seq_len(k), function(i) q_block(paste0(i, ". ", pre[[i]]$title), pre[[i]]$body)),
        q_block(paste0(k + 1, ". ", desc_title), tagList(cells, uiOutput(ns("fb_mismatch")))),
        q_block(HTML(sprintf("%d. Based on the provided output, was there a significant finding (use &alpha; = %s)?",
                             k + 2, fmt_a(alpha))),
                div(class = "cell",
                    selectInput(ns("sig"), NULL, choices = c("Choose..." = "", "Yes", "No"), width = "140px"),
                    fb_out(ns, "sig"))),
        q_block(paste0(k + 3, ". What conclusion can you draw?"), tagList(
          radioButtons(ns("mc"), NULL, selected = character(0), width = "100%",
                       choiceNames = lapply(mc$options, HTML),
                       choiceValues = as.character(seq_along(mc$options))),
          fb_out(ns, "mc"))),
        div(class = "quiz-foot", actionButton(ns("check"), "Check answers"), uiOutput(ns("score"), inline = TRUE))
    )
  }
  
  register_feedback <- function(output, results, keys) {
    for (k in keys) local({
      kk <- k
      output[[paste0("fb_", kk)]] <- renderUI({ res <- results(); if (!is.null(res)) fb(res[[kk]]) })
    })
    output$fb_mismatch <- renderUI({
      if (isTRUE(results()$mismatch))
        div(class = "warn", span(class = "fb bad", "Use the same statistic (SD or SE) for both groups."))
    })
    output$score <- renderUI({
      res <- results(); if (is.null(res)) return(NULL)
      items <- unlist(res[keys])
      span(class = "score", sprintf("%d of %d correct", sum(items), length(items)))
    })
  }
  
  page_ui <- function(id) {
    ns <- NS(id)
    tagList(
      div(class = "ctrl-bar", actionButton(ns("new"), "New dataset")),
      tags$details(class = "out-toggle", open = NA,
                   tags$summary(span(class = "chev"), "Output"),
                   div(class = "jmv-results", uiOutput(ns("results")))
      ),
      uiOutput(ns("quiz"))
    )
  }
  
  # Generic page server: make() builds a dataset, output_fn() renders jamovi
  # output, quiz_fn() builds the quiz, grade_fn() grades page-specific items
  page_server <- function(id, make, output_fn, quiz_fn, grade_fn, keys) moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ds <- reactiveVal(make(new_seed()))
    results <- reactiveVal(NULL)
    observeEvent(input$new, { ds(make(new_seed())); results(NULL) })
    output$results <- renderUI(output_fn(ds()))
    output$quiz    <- renderUI(quiz_fn(ns, ds()))
    observeEvent(input$check, results(grade_fn(ds(), input)))
    register_feedback(output, results, keys)
  })
  
  environment()
})

ttest_css <- local({
  # =====================================================================
  # Styling
  # =====================================================================
  css <- '

  .ctrl-bar { display: flex; align-items: center; gap: 10px; padding: 10px 30px;
              background: #f2f2f2; border-bottom: 1px solid #d9d9d9; font-size: 13px; }

  .out-toggle { margin: 16px 30px 24px 30px; border: 1px solid #d9e2ec; border-radius: 8px; overflow: hidden; }
  .out-toggle > summary { list-style: none; cursor: pointer; user-select: none; background: #f7f9fb;
                          padding: 10px 20px; font-weight: bold; color: #0b3d5c;
                          font-family: "Helvetica Neue", Helvetica, Arial, sans-serif; }
  .out-toggle > summary::-webkit-details-marker { display: none; }
  .out-toggle > summary:hover { background: #eef3f7; }
  .out-toggle[open] > summary { border-bottom: 1px solid #d9e2ec; }
  .out-toggle .chev { display: inline-block; width: 0; height: 0; margin-right: 10px; vertical-align: middle;
                      border-top: 5px solid transparent; border-bottom: 5px solid transparent;
                      border-left: 7px solid #0b3d5c; transition: transform 0.15s; }
  .out-toggle[open] .chev { transform: rotate(90deg); }
  .out-toggle:not([open]) > summary::after { content: " (click to show)"; font-weight: normal; color: #52606d; }
  .out-toggle[open] > summary::after { content: " (click to hide)"; font-weight: normal; color: #52606d; }
  .jmv-results { font-family: "Segoe UI", -apple-system, BlinkMacSystemFont, "Helvetica Neue", Helvetica, Arial, sans-serif;
                 color: #333333; background: #ffffff; padding: 24px 30px; }
  .jmv-h1 { color: #3e6da9; font-size: 30px; font-weight: 700; margin: 0 0 40px 0; }
  .jmv-table-title { font-size: 16px; color: #333333; margin-bottom: 8px; }

  table.jmv { border-collapse: collapse; font-size: 15px; margin-bottom: 50px; }
  table.jmv thead th { font-weight: 400; text-align: center; white-space: nowrap; padding: 8px 18px;
                       border-top: 1px solid #333333; border-bottom: 1px solid #333333; }
  table.jmv tbody td { text-align: right; white-space: nowrap; padding: 7px 18px; }
  table.jmv tbody tr:first-child td { padding-top: 14px; }
  table.jmv tbody tr:last-child td { padding-bottom: 14px; border-bottom: 2px solid #333333; }
  table.jmv td.lbl { text-align: left; }
  table.jmv tfoot td { text-align: left; font-size: 14px; padding: 6px 18px 0 18px; }
  table.jmv sup { font-size: 0.7em; vertical-align: super; line-height: 0; }
  table.jmv sub { font-size: 0.75em; }

  .quiz { max-width: 900px; margin: 0 30px 40px 30px; border: 1px solid #d9e2ec; border-radius: 8px;
          overflow: hidden; font-family: "Helvetica Neue", Helvetica, Arial, sans-serif; color: #1f2933; }
  .quiz-head { background: linear-gradient(135deg, #0b3d5c 0%, #124a73 100%); color: #fff;
               padding: 14px 20px; font-size: 18px; font-weight: bold; }
  .q { border-top: 1px solid #d9e2ec; }
  .q-title { background: #f7f9fb; border-bottom: 1px solid #d9e2ec; padding: 10px 20px; font-weight: bold; color: #0b3d5c; }
  .q-body { padding: 14px 20px; }
  .q-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 10px 30px; }
  .q-grid.one { grid-template-columns: 1fr; }
  .q-col-head { font-weight: bold; color: #52606d; font-size: 13px; text-transform: uppercase; letter-spacing: 1px; }
  .cell { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; }
  .cell .form-group { margin: 0; }
  .cell .shiny-input-container { width: auto !important; }
  .cell .lbl-n { min-width: 120px; }
  .q-body .radio label { line-height: 1.45; padding: 6px 0; }
  .fb { font-size: 13px; font-weight: bold; padding: 2px 8px; border-radius: 4px; }
  .fb.ok  { background: #e6f4ea; color: #1e7b34; }
  .fb.bad { background: #fdecea; color: #922b21; }
  .warn { margin-top: 8px; }
  .quiz-foot { padding: 14px 20px; background: #f7f9fb; border-top: 1px solid #d9e2ec;
               display: flex; align-items: center; gap: 14px; }
  .score { font-weight: bold; color: #0b3d5c; }
  '
  
  css <- scope_css(css, ".app-ttest")
  css
})
