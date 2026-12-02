# =====================================================================
# Independent samples t-test (jamovi output check)
# Needs TTestShared.R sourced first: this block runs inside ttest_env,
# so the shared helpers (quiz_card, page_ui, page_server, ...) are visible.
# =====================================================================
t2_app <- local({
  # Independent: dv = jamovi variable name, label = phrase for sentences,
  # levels = group labels (Group 1, Group 2)
  indep_scenarios <- list(
    list(dv = "AnxietyScore",  label = "anxiety score",            levels = c("Control", "Mindfulness")),
    list(dv = "RecallErrors",  label = "number of recall errors",  levels = c("Decaf", "Caffeinated")),
    list(dv = "HelpingActs",   label = "number of helping acts",   levels = c("Solo", "Crowd")),
    list(dv = "PuzzlesSolved", label = "number of puzzles solved", levels = c("No Praise", "Praise")),
    list(dv = "Conformity",    label = "conformity score",         levels = c("Private", "Public")),
    list(dv = "SleepHours",    label = "hours of sleep",           levels = c("Athlete", "Non-athlete")),
    list(dv = "WordsRecalled", label = "number of words recalled", levels = c("Shallow", "Deep"))
  )
  
  # =====================================================================
  # Independent samples
  # =====================================================================
  make_indep <- function(seed) {
    set.seed(seed)
    sc <- indep_scenarios[[sample(length(indep_scenarios), 1)]]
    alpha <- sample(alphas, 1); tail <- pick_tail()
    want_sig <- runif(1) < 0.5
    repeat {
      n   <- sample(15:60, 2, replace = TRUE)
      s   <- runif(2, 1.5, 4.5)
      m1  <- runif(1, 4, 16)
      eff <- if (want_sig) runif(1, 0.6, 1.4) else runif(1, 0, 0.25)
      m2  <- m1 - effect_sign(tail, want_sig) * eff * mean(s)   # Group 1 minus Group 2
      if (m2 < 2 || m2 > 18) next
      y <- clamp(round(c(rnorm(n[1], m1, s[1]), rnorm(n[2], m2, s[2]))))
      g <- factor(rep(sc$levels, n), levels = sc$levels)
      p <- t.test(y[g == sc$levels[1]], y[g == sc$levels[2]], var.equal = TRUE, alternative = tail)$p.value
      if ((p < alpha) == want_sig) break
    }
    ds <- list(sc = sc, alpha = alpha, tail = tail, y = y, g = g)
    ds$res <- run_indep(ds)
    ds$mc  <- mc_indep(ds)
    ds
  }
  
  run_indep <- function(ds) {
    y <- ds$y; g <- ds$g; lv <- levels(g)
    y1 <- y[g == lv[1]]; y2 <- y[g == lv[2]]
    n1 <- length(y1); n2 <- length(y2)
    tt <- t.test(y1, y2, var.equal = TRUE, alternative = ds$tail)
    sp <- sqrt(((n1 - 1) * var(y1) + (n2 - 1) * var(y2)) / (n1 + n2 - 2))
    z  <- abs(y - ave(y, g))
    lev_p <- anova(lm(z ~ g))[["Pr(>F)"]][1]
    desc <- as.data.frame(rbind(describe(y1), describe(y2)))
    list(t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value,
         md = mean(y1) - mean(y2), se = tt$stderr, d = (mean(y1) - mean(y2)) / sp,
         lev_p = lev_p, desc = desc)
  }
  
  mc_indep <- function(ds) {
    r <- ds$res; d <- r$desc; sc <- ds$sc; lv <- sc$levels
    render <- function(is_sig, cmp) sprintf(
      "The %s group's mean %s (<em>M</em> = %s, <em>SD</em> = %s) was %s %s that of the %s group (<em>M</em> = %s, <em>SD</em> = %s).",
      lv[1], sc$label, fmt2(d$mean[1]), fmt2(d$sd[1]), sig_word(is_sig), cmp,
      lv[2], fmt2(d$mean[2]), fmt2(d$sd[2]))
    build_mc(mc_spec(ds$tail, r$p < ds$alpha, r$md > 0), render)
  }
  
  indep_output <- function(ds) {
    r <- ds$res; d <- r$desc; dv <- ds$sc$dv; lv <- ds$sc$levels
    flag <- r$lev_p < .05
    tagList(
      div(class = "jmv-h1", "Independent Samples T-Test"),
      jmv_table("Independent Samples T-Test",
                c("", "", "Statistic", "df", "p", "Mean difference", "SE difference", "", "Effect Size"),
                tags$tr(
                  tags$td(class = "lbl", dv), tags$td(class = "lbl", "Student's t"),
                  tags$td(fmt2(r$t), if (flag) tags$sup("a")),
                  tags$td(fmt2(r$df)), tags$td(fmt_p(r$p)), tags$td(fmt2(r$md)), tags$td(fmt2(r$se)),
                  tags$td(class = "lbl", "Cohen's d"), tags$td(fmt2(r$d))
                ),
                tagList(
                  note_row(sprintf("<em>Note</em>. H<sub>a</sub> &mu;<sub>%s</sub> %s &mu;<sub>%s</sub>",
                                   lv[1], ha_sym[[ds$tail]], lv[2]), 9),
                  if (flag) note_row("<sup>a</sup> Levene's test is significant (p &lt; .05), suggesting a violation of the assumption of equal variances", 9)
                )
      ),
      jmv_table("Group Descriptives",
                c("", "Group", "N", "Mean", "Median", "SD", "SE"),
                lapply(1:2, function(i) tags$tr(
                  tags$td(class = "lbl", if (i == 1) dv else ""), tags$td(class = "lbl", lv[i]),
                  tags$td(d$n[i]), tags$td(fmt2(d$mean[i])), tags$td(fmt2(d$median[i])),
                  tags$td(fmt2(d$sd[i])), tags$td(fmt2(d$se[i]))
                ))
      )
    )
  }
  
  indep_quiz <- function(ns, d) {
    lv <- d$sc$levels
    quiz_card(ns,
              list(list(title = "What is the sample size for the two groups of people?",
                        body = div(class = "q-grid",
                                   div(class = "cell", span(class = "lbl-n", paste0("N (", lv[1], "):")), num_in(ns, "n1"), fb_out(ns, "n1")),
                                   div(class = "cell", span(class = "lbl-n", paste0("N (", lv[2], "):")), num_in(ns, "n2"), fb_out(ns, "n2"))))),
              lv, "What are the descriptive statistics for the two groups of people?", d$alpha, d$mc)
  }
  
  indep_grade <- function(d, input) {
    n <- d$res$desc$n
    c(list(n1 = isTRUE(input$n1 == n[1]), n2 = isTRUE(input$n2 == n[2])),
      grade_desc(d$res$desc, input), grade_common(d, input))
  }
  
  list(ui = page_ui("t_ind"), css = "",
       server = function(input, output, session)
         page_server("t_ind", make_indep, indep_output, indep_quiz, indep_grade,
                     c("n1", "n2", "m1", "m2", "v1", "v2", "sig", "mc")))
}, new.env(parent = ttest_env))
