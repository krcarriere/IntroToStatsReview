# =====================================================================
# Dependent (paired) samples t-test (jamovi output check)
# Needs TTestShared.R sourced first: this block runs inside ttest_env,
# so the shared helpers (quiz_card, page_ui, page_server, ...) are visible.
# =====================================================================
t3_app <- local({
  # Dependent: vars = jamovi variable names (Measure 1, Measure 2),
  # conds = phrases completing "Participants' mean <label> ..."
  paired_scenarios <- list(
    list(vars = c("AnxietyPre", "AnxietyPost"),      label = "anxiety score",            conds = c("before the training", "after the training")),
    list(vars = c("ErrorsMorning", "ErrorsEvening"), label = "number of errors",         conds = c("in the morning", "in the evening")),
    list(vars = c("MoodWeekday", "MoodWeekend"),     label = "mood rating",              conds = c("on weekdays", "on weekends")),
    list(vars = c("RecallQuiet", "RecallNoise"),     label = "number of words recalled", conds = c("in the quiet condition", "in the noisy condition")),
    list(vars = c("CravingPre", "CravingPost"),      label = "craving rating",           conds = c("before the meal", "after the meal")),
    list(vars = c("FocusPhone", "FocusNoPhone"),     label = "focus score",              conds = c("with their phone present", "with their phone removed"))
  )
  
  # =====================================================================
  # Dependent (paired) samples
  # =====================================================================
  make_paired <- function(seed) {
    set.seed(seed)
    sc <- paired_scenarios[[sample(length(paired_scenarios), 1)]]
    alpha <- sample(alphas, 1); tail <- pick_tail()
    want_sig <- runif(1) < 0.5
    repeat {
      n     <- sample(12:40, 1)
      s     <- runif(1, 2, 4.5)       # between-person spread
      sdiff <- runif(1, 1.5, 4)       # spread of change scores
      m1    <- runif(1, 4, 16)
      eff   <- if (want_sig) runif(1, 0.5, 1.2) else runif(1, 0, 0.2)
      delta <- -effect_sign(tail, want_sig) * eff * sdiff   # Measure 2 minus Measure 1
      if (m1 + delta < 2 || m1 + delta > 18) next
      x1 <- clamp(round(rnorm(n, m1, s)))
      x2 <- clamp(round(x1 + rnorm(n, delta, sdiff)))
      if (sd(x1 - x2) == 0) next
      p <- t.test(x1, x2, paired = TRUE, alternative = tail)$p.value
      if ((p < alpha) == want_sig) break
    }
    ds <- list(sc = sc, alpha = alpha, tail = tail, x1 = x1, x2 = x2)
    ds$res <- run_paired(ds)
    ds$mc  <- mc_paired(ds)
    ds
  }
  
  run_paired <- function(ds) {
    x1 <- ds$x1; x2 <- ds$x2; dif <- x1 - x2
    tt <- t.test(x1, x2, paired = TRUE, alternative = ds$tail)
    desc <- as.data.frame(rbind(describe(x1), describe(x2)))
    list(t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value,
         md = mean(dif), se = tt$stderr, d = mean(dif) / sd(dif), desc = desc)
  }
  
  # Correct option reports Mdiff/SEdiff only; one distractor states the
  # correct conclusion but reports per-condition M/SD
  mc_paired <- function(ds) {
    r <- ds$res; d <- r$desc; sc <- ds$sc
    diff_rep <- sprintf("(<em>M</em><sub>diff</sub> = %s, <em>SE</em><sub>diff</sub> = %s)", fmt2(r$md), fmt2(r$se))
    render_diff <- function(is_sig, cmp) sprintf(
      "Participants' mean %s %s was %s %s their mean %s %s %s.",
      sc$label, sc$conds[1], sig_word(is_sig), cmp, sc$label, sc$conds[2], diff_rep)
    render_desc <- function(is_sig, cmp) sprintf(
      "Participants' mean %s %s (<em>M</em> = %s, <em>SD</em> = %s) was %s %s their mean %s %s (<em>M</em> = %s, <em>SD</em> = %s).",
      sc$label, sc$conds[1], fmt2(d$mean[1]), fmt2(d$sd[1]), sig_word(is_sig), cmp,
      sc$label, sc$conds[2], fmt2(d$mean[2]), fmt2(d$sd[2]))
    spec <- mc_spec(ds$tail, r$p < ds$alpha, r$md > 0)
    correct <- render_diff(spec$correct[[1]], spec$correct[[2]])
    wrong <- c(render_desc(spec$correct[[1]], spec$correct[[2]]),
               vapply(spec$wrong[1:2], function(w) render_diff(w[[1]], w[[2]]), character(1)))
    shuffle_mc(correct, wrong)
  }
  
  paired_output <- function(ds) {
    r <- ds$res; v <- ds$sc$vars
    tagList(
      div(class = "jmv-h1", "Paired Samples T-Test"),
      jmv_table("Paired Samples T-Test",
                c("", "", "", "Statistic", "df", "p", "Mean difference", "SE difference", "", "Effect Size"),
                tags$tr(
                  tags$td(class = "lbl", v[1]), tags$td(class = "lbl", v[2]), tags$td(class = "lbl", "Student's t"),
                  tags$td(fmt2(r$t)), tags$td(fmt2(r$df)), tags$td(fmt_p(r$p)),
                  tags$td(fmt2(r$md)), tags$td(fmt2(r$se)),
                  tags$td(class = "lbl", "Cohen's d"), tags$td(fmt2(r$d))
                ),
                note_row(sprintf("<em>Note</em>. H<sub>a</sub> &mu;<sub>Measure 1 - Measure 2</sub> %s 0", ha_sym[[ds$tail]]), 10)
      ),
      jmv_table("Descriptives", c("", "N", "Mean", "Median", "SD", "SE"), desc_rows(r$desc, v))
    )
  }
  
  paired_quiz <- function(ns, d) quiz_card(ns,
                                           list(list(title = "How many participants were in this study?",
                                                     body = div(class = "cell", span(class = "lbl-n", "Participants:"), num_in(ns, "np"), fb_out(ns, "np")))),
                                           d$sc$vars, "What are the descriptive statistics for the two groups of people?", d$alpha, d$mc)
  
  paired_grade <- function(d, input) c(
    list(np = isTRUE(input$np == d$res$desc$n[1])),
    grade_desc(d$res$desc, input), grade_common(d, input))
  
  list(ui = page_ui("t_dep"), css = "",
       server = function(input, output, session)
         page_server("t_dep", make_paired, paired_output, paired_quiz, paired_grade,
                     c("np", "m1", "m2", "v1", "v2", "sig", "mc")))
}, new.env(parent = ttest_env))
