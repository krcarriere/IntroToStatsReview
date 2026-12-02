# =====================================================================
# One sample t-test (jamovi output check)
# Needs TTestShared.R sourced first: this block runs inside ttest_env,
# so the shared helpers (quiz_card, page_ui, page_server, ...) are visible.
# =====================================================================
t1_app <- local({
  # One sample: dv = jamovi variable name, label = phrase for sentences,
  # ref = what the test value represents
  onesample_scenarios <- list(
    list(dv = "AnxietyScore",   label = "anxiety score",                 ref = "the clinical cutoff"),
    list(dv = "StudyHours",     label = "weekly study hours",            ref = "the college's recommended amount"),
    list(dv = "WellBeing",      label = "well-being score",              ref = "the national norm"),
    list(dv = "ReadingScore",   label = "reading score",                 ref = "the state benchmark"),
    list(dv = "Conformity",     label = "conformity score",              ref = "the scale midpoint"),
    list(dv = "BooksRead",      label = "number of books read this year", ref = "the national average")
  )
  
  # =====================================================================
  # One sample
  # =====================================================================
  make_onesample <- function(seed) {
    set.seed(seed)
    sc <- onesample_scenarios[[sample(length(onesample_scenarios), 1)]]
    alpha <- sample(alphas, 1); tail <- pick_tail()
    mu0 <- sample(test_values, 1)
    want_sig <- runif(1) < 0.5
    repeat {
      n   <- sample(12:50, 1)
      s   <- runif(1, 2, 4.5)
      eff <- if (want_sig) runif(1, 0.5, 1.2) else runif(1, 0, 0.2)
      m   <- mu0 + effect_sign(tail, want_sig) * eff * s
      if (m < 2 || m > 18) next
      x <- clamp(round(rnorm(n, m, s)))
      p <- t.test(x, mu = mu0, alternative = tail)$p.value
      if ((p < alpha) == want_sig) break
    }
    ds <- list(sc = sc, alpha = alpha, tail = tail, mu0 = mu0, x = x)
    ds$res <- run_onesample(ds)
    ds$mc  <- mc_onesample(ds)
    ds
  }
  
  run_onesample <- function(ds) {
    x <- ds$x
    tt <- t.test(x, mu = ds$mu0, alternative = ds$tail)
    md <- mean(x) - ds$mu0
    list(t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value,
         md = md, d = md / sd(x), desc = as.data.frame(t(describe(x))))
  }
  
  mc_onesample <- function(ds) {
    r <- ds$res; d <- r$desc; sc <- ds$sc
    render <- function(is_sig, cmp) sprintf(
      "Participants' mean %s (<em>M</em> = %s, <em>SD</em> = %s) was %s %s %s of %s.",
      sc$label, fmt2(d$mean[1]), fmt2(d$sd[1]), sig_word(is_sig), cmp, sc$ref, ds$mu0)
    build_mc(mc_spec(ds$tail, r$p < ds$alpha, r$md > 0), render)
  }
  
  onesample_output <- function(ds) {
    r <- ds$res; dv <- ds$sc$dv
    tagList(
      div(class = "jmv-h1", "One Sample T-Test"),
      jmv_table("One Sample T-Test",
                c("", "", "Statistic", "df", "p", "Mean difference", "", "Effect Size"),
                tags$tr(
                  tags$td(class = "lbl", dv), tags$td(class = "lbl", "Student's t"),
                  tags$td(fmt2(r$t)), tags$td(fmt2(r$df)), tags$td(fmt_p(r$p)), tags$td(fmt2(r$md)),
                  tags$td(class = "lbl", "Cohen's d"), tags$td(fmt2(r$d))
                ),
                note_row(sprintf("<em>Note</em>. H<sub>a</sub> &mu; %s %s", ha_sym[[ds$tail]], ds$mu0), 8)
      ),
      jmv_table("Descriptives", c("", "N", "Mean", "Median", "SD", "SE"), desc_rows(r$desc, dv))
    )
  }
  
  onesample_quiz <- function(ns, d) quiz_card(ns,
                                              list(
                                                list(title = "How many participants were in this study?",
                                                     body = div(class = "cell", span(class = "lbl-n", "Participants:"), num_in(ns, "n"), fb_out(ns, "n"))),
                                                list(title = "What is the test value?",
                                                     body = div(class = "cell", span(class = "lbl-n", "Test value:"), num_in(ns, "tv"), fb_out(ns, "tv")))
                                              ),
                                              d$sc$dv, "What are the descriptive statistics for the sample?", d$alpha, d$mc)
  
  onesample_grade <- function(d, input) c(
    list(n = isTRUE(input$n == d$res$desc$n[1]), tv = isTRUE(input$tv == d$mu0)),
    grade_desc(d$res$desc, input, k = 1), grade_common(d, input))
  
  list(ui = page_ui("t_one"), css = "",
       server = function(input, output, session)
         page_server("t_one", make_onesample, onesample_output, onesample_quiz, onesample_grade,
                     c("n", "tv", "m1", "v1", "sig", "mc")))
}, new.env(parent = ttest_env))
