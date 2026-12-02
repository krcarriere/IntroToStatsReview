# =====================================================================
# One-way ANOVA tables (between or within subjects)
# Needs ANOVAShared.R sourced first: this block runs inside anova_env,
# so the shared helpers (cell, propagate, page_ui, page_server, ...) are visible.
# =====================================================================
aov1_app <- local({
  # =====================================================================
  # Scenario registry: add one line to add a scenario
  # dv = jamovi variable name, label = phrase for sentences, levels = groups
  # =====================================================================
  oneway_scenarios <- list(
    list(dv = "WordsRecalled", label = "number of words recalled", levels = c("Shallow", "Intermediate", "Deep")),
    list(dv = "AnxietyScore",  label = "anxiety score",            levels = c("Control", "Mindfulness", "Exercise")),
    list(dv = "HelpingActs",   label = "number of helping acts",   levels = c("Alone", "Small Group", "Crowd")),
    list(dv = "SleepHours",    label = "hours of sleep",           levels = c("First-years", "Sophomores", "Juniors", "Seniors")),
    list(dv = "Conformity",    label = "conformity score",         levels = c("Private", "Semi-public", "Public")),
    list(dv = "MoodRating",    label = "mood rating",              levels = c("No Music", "Classical", "Pop", "Rock")),
    list(dv = "PuzzlesSolved", label = "number of puzzles solved", levels = c("No Feedback", "Criticism", "Praise")),
    list(dv = "StudyHours",    label = "weekly study hours",       levels = c("Psychology", "Biology", "Business", "English"))
  )
  
  # One-way within: every participant is measured in every condition
  oneway_within_scenarios <- list(
    list(dv = "AnxietyScore", label = "anxiety score",  name = "Time",    desc = "time point",     levels = c("Pre", "Post", "Follow-up")),
    list(dv = "MoodRating",   label = "mood rating",    name = "TimeOfDay", desc = "time of day",  levels = c("Morning", "Afternoon", "Evening")),
    list(dv = "Errors",       label = "number of errors", name = "Session", desc = "session",      levels = c("Session 1", "Session 2", "Session 3", "Session 4")),
    list(dv = "Craving",      label = "craving rating", name = "Meal",    desc = "meal timing",    levels = c("Before", "During", "After")),
    list(dv = "FocusScore",   label = "focus score",    name = "Phone",   desc = "phone placement", levels = c("On Desk", "Silenced in Bag", "Other Room")),
    list(dv = "WordsRecalled", label = "number of words recalled", name = "Noise", desc = "noise level", levels = c("Quiet", "Low Noise", "Medium Noise", "High Noise"))
  )
  
  # =====================================================================
  # One-way ANOVA
  # =====================================================================
  make_oneway <- function(seed, diff = "Hard", eta = TRUE) {
    set.seed(seed)
    sc <- oneway_scenarios[[sample(length(oneway_scenarios), 1)]]
    k  <- length(sc$levels)
    alpha <- sample(alphas, 1)
    want_sig <- runif(1) < 0.5
    repeat {
      n      <- sample(8:20, k, replace = TRUE)
      s      <- runif(1, 2, 4)
      spread <- if (want_sig) runif(1, 0.4, 0.9) else runif(1, 0, 0.15)
      mu     <- runif(1, 6, 14) + spread * s * sample(seq(-1, 1, length.out = k))
      y <- clamp(round(rnorm(sum(n), rep(mu, n), s)))
      g <- factor(rep(sc$levels, n), levels = sc$levels)
      a <- anova(lm(y ~ g))
      if ((a[["Pr(>F)"]][1] < alpha) == want_sig && a[1, "F value"] >= 0.1) break
    }
    ssb <- a[1, "Sum Sq"]; ssw <- a[2, "Sum Sq"]
    dfb <- a[1, "Df"];     dfw <- a[2, "Df"]
    p   <- a[1, "Pr(>F)"]
    
    cells <- list(
      ssb = cell("SS<sub>Between</sub>", ssb, 2),
      ssw = cell("SS<sub>Within/Error</sub>",  ssw, 2),
      sst = cell("SS<sub>Total</sub>",   ssb + ssw, 2),
      dfb = cell("df<sub>Between</sub>", dfb, 0),
      dfw = cell("df<sub>Within/Error</sub>",  dfw, 0),
      dft = cell("df<sub>Total</sub>",   dfb + dfw, 0),
      msb = cell("MS<sub>Between</sub>", ssb / dfb, 2),
      msw = cell("MS<sub>Within/Error</sub>",  ssw / dfw, 2),
      f   = cell("<em>F</em>",           (ssb / dfb) / (ssw / dfw), 2),
      k   = cell("<em>k</em>",           k, 0),
      N   = cell("<em>N</em>",           sum(n), 0)
    )
    rels <- list(
      rel_sum("k", "dfb", 1),
      rel_sum("N", "dft", 1),
      rel_sum("sst", c("ssb", "ssw")),
      rel_sum("dft", c("dfb", "dfw")),
      rel_ratio("msb", "ssb", "dfb"),
      rel_ratio("msw", "ssw", "dfw"),
      rel_ratio("f", "msb", "msw")
    )
    if (eta) {
      cells$eta <- cell("&eta;<sup>2</sup><sub>p</sub>", ssb / (ssb + ssw), 3)
      rels <- c(rels, list(rel_peta("eta", "ssb", "ssw"), rel_ratio("eta", "ssb", "sst")))
    }
    
    pool   <- setdiff(names(cells), c("k", "N"))
    forced <- if (diff == "Hard") c("k", "N") else character(0)
    hs <- pick_hidden(cells, rels, pool, sample(blank_counts$oneway[[diff]], 1), forced)
    
    stem <- if (diff == "Hard") {
      sprintf("A researcher compared participants' %s across several groups. Fill in the blank cells of the ANOVA source table, then work out how many groups and participants were in the study.",
              sc$label)
    } else {
      sprintf("A researcher compared participants' %s across %d groups (%s). A total of <em>N</em> = %d people participated. Fill in the blank cells of the ANOVA source table.",
              sc$label, k, paste(sc$levels, collapse = ", "), sum(n))
    }
    
    list(
      cells = cells, hidden = hs$hidden, steps = hs$steps,
      p = p, alpha = alpha, stem = stem,
      title = sprintf("One-Way ANOVA &ndash; %s", sc$dv),
      hdr = c("", "Sum of Squares", "df", "Mean Square", "F", "p", if (eta) "&eta;&sup2;<sub>p</sub>"),
      rows = list(
        c("Between Groups", "ssb", "dfb", "msb", "f", fmt_p(p), if (eta) "eta"),
        c("Within Groups/Error",  "ssw", "dfw", "msw", "", "", if (eta) ""),
        c("Total",          "sst", "dft", "", "", "", if (eta) "")
      ),
      extra_q = c(k = "How many groups were in this study?",
                  N = "How many people participated in total?"),
      sig = list(list(q = "Was there a significant difference among the group means?", p = p, name = "The group effect"))
    )
  }
  
  # =====================================================================
  # One-way within-subjects (repeated measures) ANOVA
  # =====================================================================
  make_oneway_within <- function(seed, diff = "Hard", eta = TRUE) {
    set.seed(seed)
    sc <- oneway_within_scenarios[[sample(length(oneway_within_scenarios), 1)]]
    k <- length(sc$levels)
    alpha <- sample(alphas, 1)
    want_sig <- runif(1) < 0.5
    n <- sample(8:20, 1)
    df <- c(c = k - 1, e = (k - 1) * (n - 1), s = n - 1, t = n * k - 1)
    repeat {
      s    <- runif(1, 1.5, 3)
      subj <- rnorm(n, 0, runif(1, 1.5, 3))
      spread <- if (want_sig) runif(1, 0.3, 0.8) else runif(1, 0, 0.12)
      mu   <- runif(1, 6, 14) + main_eff(k) * spread * s
      Y <- sapply(mu, function(m) clamp(round(m + subj + rnorm(n, 0, s))))   # n x k
      gm <- mean(Y)
      ss <- c(c = n * sum((colMeans(Y) - gm)^2), s = k * sum((rowMeans(Y) - gm)^2), t = sum((Y - gm)^2))
      ss["e"] <- ss[["t"]] - ss[["c"]] - ss[["s"]]
      fv <- (ss[["c"]] / df[["c"]]) / (ss[["e"]] / df[["e"]])
      p  <- pf(fv, df[["c"]], df[["e"]], lower.tail = FALSE)
      if (ss[["e"]] > 1 && fv >= 0.1 && (p < alpha) == want_sig) break
    }
    
    cells <- list(
      ssc = ss_cell("Condition", ss[["c"]]), sse = ss_cell("Error", ss[["e"]]),
      sss = ss_cell("Subjects", ss[["s"]]),  sst = ss_cell("Total", ss[["t"]]),
      dfc = df_cell("Condition", df[["c"]]), dfe = df_cell("Error", df[["e"]]),
      dfs = df_cell("Subjects", df[["s"]]),  dft = df_cell("Total", df[["t"]]),
      msc = ms_cell("Condition", ss[["c"]] / df[["c"]]), mse = ms_cell("Error", ss[["e"]] / df[["e"]]),
      f   = cell("<em>F</em>", fv, 2),
      k   = cell("<em>k</em>", k, 0), n = cell("<em>n</em>", n, 0)
    )
    rels <- list(
      rel_sum("k", "dfc", 1), rel_sum("n", "dfs", 1),
      rel_ratio("dfc", "dfe", "dfs"),               # df_Error = df_Condition x df_Subjects
      rel_sum("sst", c("ssc", "sse", "sss")),
      rel_sum("dft", c("dfc", "dfe", "dfs")),
      rel_ratio("msc", "ssc", "dfc"), rel_ratio("mse", "sse", "dfe"),
      rel_ratio("f", "msc", "mse")
    )
    if (eta) {
      cells$eta <- cell("&eta;<sup>2</sup><sub>p</sub>", ss[["c"]] / (ss[["c"]] + ss[["e"]]), 3)
      rels <- c(rels, list(rel_peta("eta", "ssc", "sse")))
    }
    
    design <- c("k", "n")
    forced <- if (diff == "Hard") design else character(0)
    hs <- pick_hidden(cells, rels, setdiff(names(cells), design),
                      sample(blank_counts$ow_within[[diff]], 1), forced)
    
    stem <- if (diff == "Hard") {
      sprintf("A researcher measured each participant's %s at every level of %s (a within-subjects design). Fill in the blank cells of the ANOVA source table, then work out how many conditions there were and how many people participated.",
              sc$label, sc$desc)
    } else {
      sprintf("A researcher measured each participant's %s at every level of %s (%s), a within-subjects design. <em>n</em> = %d people participated. Fill in the blank cells of the ANOVA source table.",
              sc$label, sc$desc, paste(sc$levels, collapse = ", "), n)
    }
    
    list(
      cells = cells, hidden = hs$hidden, steps = hs$steps, alpha = alpha, stem = stem,
      title = sprintf("Repeated Measures ANOVA &ndash; %s", sc$dv),
      hdr = twoway_hdr(eta),
      rows = list(
        c(sc$name, "ssc", "dfc", "msc", "f", fmt_p(p), if (eta) "eta"),
        c("Error", "sse", "dfe", "mse", "", "", if (eta) ""),
        c("Subjects", "sss", "dfs", "", "", "", if (eta) ""),
        c("Total", "sst", "dft", "", "", "", if (eta) "")
      ),
      extra_q = c(k = sprintf("How many levels of %s were there?", sc$desc),
                  n = "How many people participated?"),
      sig = list(list(q = sprintf("Was the effect of %s significant?", sc$desc), p = p,
                      name = sprintf("The effect of %s", sc$desc)))
    )
  }
  
  # =====================================================================
  # Equations accordion (from course review notes)
  # =====================================================================
  equations <- list(
    oneway = tagList(
      eq_general("In a one-way between design, every effect uses MS<sub>Within</sub> as its error term."),
      eq_sec("Degrees of freedom",
             eq_note("<em>k</em> = number of groups; <em>N</em> = total participants"),
             eq(S("df", "Between"), "<em>k</em> &minus; 1"),
             eq(S("df", "Within (Error)"), "<em>N</em> &minus; <em>k</em>"),
             eq(S("df", "Total"), "<em>N</em> &minus; 1")),
      eq_sec("Partial eta squared",
             eq(ETA_P("Between"), peta("Between", "Within")),
             eq_note("With only one factor, SS<sub>Between</sub> + SS<sub>Within</sub> = SS<sub>Total</sub>, so this is also:"),
             eq(ETA_P("Between"), sprintf("%s / %s", S("SS", "Between"), S("SS", "Total")))),
      eq_bench),
    ow_within = tagList(
      eq_general("Use MS<sub>Error</sub>, never MS<sub>Subjects</sub>. The subject piece of the error is ignored for everything; its use is to help us get Totals."),
      eq_sec("Sums of squares",
             eq(S("SS", "Total"), sprintf("%s + %s + %s", S("SS", "Condition"), S("SS", "Subjects"), S("SS", "Error")))),
      eq_sec("Degrees of freedom",
             eq_note("<em>k</em> = number of conditions; <em>n</em> = number of participants. Because this is within-subjects, the number of observations is <em>n</em> &times; <em>k</em>: Dr. C at Time 1, Time 2, and Time 3 is 3 Dr. C&rsquo;s."),
             eq(S("df", "Condition"), "<em>k</em> &minus; 1"),
             eq(S("df", "Error"), "(<em>n</em> &minus; 1)(<em>k</em> &minus; 1)"),
             eq(S("df", "Subjects"), "<em>n</em> &minus; 1"),
             eq(S("df", "Total"), "(<em>n</em> &times; <em>k</em>) &minus; 1")),
      eq_sec("Partial eta squared",
             eq(ETA_P("Condition"), peta("Condition", "Error"))),
      eq_bench)
  )
  
  types <- c("Between" = "between", "Within" = "within", "Either" = "either")
  list(ui = page_ui("a_one", types, "either"), css = "",
       server = function(input, output, session)
         page_server("a_one", list(between = make_oneway, within = make_oneway_within),
                     list(between = equations$oneway, within = equations$ow_within), "either"))
}, new.env(parent = anova_env))
