# =====================================================================
# Two-way ANOVA tables (between, mixed, or repeated measures)
# Needs ANOVAShared.R sourced first: this block runs inside anova_env,
# so the shared helpers (cell, propagate, page_ui, page_server, ...) are visible.
# =====================================================================
aov2_app <- local({
  # Two-way designs: A and B each have name (row label), desc (phrase for
  # sentences), and levels
  twoway_between_scenarios <- list(
    list(dv = "WordsRecalled", label = "number of words recalled",
         A = list(name = "Processing", desc = "processing depth", levels = c("Shallow", "Deep")),
         B = list(name = "Delay", desc = "recall delay", levels = c("Immediate", "1 Day", "1 Week"))),
    list(dv = "AnxietyScore", label = "anxiety score",
         A = list(name = "Therapy", desc = "therapy type", levels = c("CBT", "Mindfulness", "Waitlist")),
         B = list(name = "Format", desc = "session format", levels = c("Individual", "Group"))),
    list(dv = "HelpingActs", label = "number of helping acts",
         A = list(name = "Bystanders", desc = "bystander presence", levels = c("Alone", "Crowd")),
         B = list(name = "Mood", desc = "induced mood", levels = c("Neutral", "Positive"))),
    list(dv = "Conformity", label = "conformity score",
         A = list(name = "Response", desc = "response type", levels = c("Private", "Public")),
         B = list(name = "GroupSize", desc = "group size", levels = c("3 People", "6 People", "9 People"))),
    list(dv = "TestScore", label = "test score",
         A = list(name = "Method", desc = "study method", levels = c("Rereading", "Practice Testing", "Elaboration")),
         B = list(name = "Sleep", desc = "sleep condition", levels = c("Rested", "Deprived"))),
    list(dv = "PuzzlesSolved", label = "number of puzzles solved",
         A = list(name = "Feedback", desc = "feedback type", levels = c("None", "Criticism", "Praise")),
         B = list(name = "Reward", desc = "reward", levels = c("No Reward", "Reward")))
  )
  
  twoway_within_scenarios <- list(
    list(dv = "Errors", label = "number of errors",
         A = list(name = "Task", desc = "task difficulty", levels = c("Easy", "Hard")),
         B = list(name = "Noise", desc = "background noise", levels = c("Quiet", "Noisy"))),
    list(dv = "MoodRating", label = "mood rating",
         A = list(name = "TimeOfDay", desc = "time of day", levels = c("Morning", "Evening")),
         B = list(name = "Day", desc = "day type", levels = c("Weekday", "Weekend"))),
    list(dv = "WordsRecalled", label = "number of words recalled",
         A = list(name = "WordType", desc = "word type", levels = c("Concrete", "Abstract")),
         B = list(name = "Presentation", desc = "presentation mode", levels = c("Visual", "Auditory", "Both"))),
    list(dv = "Craving", label = "craving rating",
         A = list(name = "Meal", desc = "meal timing", levels = c("Before Meal", "After Meal")),
         B = list(name = "Cue", desc = "food cue", levels = c("None", "Picture", "Smell"))),
    list(dv = "FocusScore", label = "focus score",
         A = list(name = "Phone", desc = "phone placement", levels = c("Present", "Absent")),
         B = list(name = "Session", desc = "session", levels = c("Session 1", "Session 2", "Session 3"))),
    list(dv = "Accuracy", label = "accuracy score",
         A = list(name = "Load", desc = "memory load", levels = c("Low", "Medium", "High")),
         B = list(name = "Caffeine", desc = "caffeine", levels = c("Decaf", "Caffeinated")))
  )
  
  # Mixed: A is between subjects (groups), B is within subjects (repeated)
  twoway_mixed_scenarios <- list(
    list(dv = "AnxietyScore", label = "anxiety score",
         A = list(name = "Therapy", desc = "therapy group", levels = c("CBT", "Waitlist")),
         B = list(name = "Time", desc = "time point", levels = c("Pre", "Post", "Follow-up"))),
    list(dv = "Errors", label = "number of errors",
         A = list(name = "Caffeine", desc = "caffeine group", levels = c("Decaf", "Caffeinated")),
         B = list(name = "TimeOfDay", desc = "time of day", levels = c("Morning", "Afternoon", "Evening"))),
    list(dv = "WellBeing", label = "well-being score",
         A = list(name = "Training", desc = "training group", levels = c("Control", "Mindfulness")),
         B = list(name = "Week", desc = "week", levels = c("Week 1", "Week 4"))),
    list(dv = "PuzzlesSolved", label = "number of puzzles solved",
         A = list(name = "Feedback", desc = "feedback group", levels = c("None", "Praise", "Criticism")),
         B = list(name = "Block", desc = "trial block", levels = c("Block 1", "Block 2"))),
    list(dv = "SleepHours", label = "hours of sleep",
         A = list(name = "Group", desc = "athlete status", levels = c("Athletes", "Non-athletes")),
         B = list(name = "Day", desc = "day type", levels = c("Weekday", "Weekend"))),
    list(dv = "Conformity", label = "conformity score",
         A = list(name = "Culture", desc = "cultural group", levels = c("Group A", "Group B", "Group C")),
         B = list(name = "Response", desc = "response type", levels = c("Private", "Public")))
  )
  
  # =====================================================================
  # Two-way between-subjects ANOVA
  # =====================================================================
  make_twoway_between <- function(seed, diff = "Hard", eta = TRUE) {
    set.seed(seed)
    sc <- twoway_between_scenarios[[sample(length(twoway_between_scenarios), 1)]]
    a <- length(sc$A$levels); b <- length(sc$B$levels)
    alpha <- sample(alphas, 1)
    n <- sample(5:12, 1)
    grid <- expand.grid(i = seq_len(a), j = seq_len(b))
    idx  <- rep(seq_len(nrow(grid)), each = n)
    fA <- factor(sc$A$levels[grid$i[idx]], levels = sc$A$levels)
    fB <- factor(sc$B$levels[grid$j[idx]], levels = sc$B$levels)
    repeat {
      s  <- runif(1, 2, 4)
      mu <- runif(1, 6, 14) + outer(main_eff(a) * eff_size() * s, main_eff(b) * eff_size() * s, "+") +
        int_eff(a, b) * eff_size() * s
      y  <- clamp(round(rnorm(length(idx), mu[cbind(grid$i[idx], grid$j[idx])], s)))
      an <- anova(lm(y ~ fA * fB))
      if (all(an[1:3, "F value"] >= 0.1)) break
    }
    ss <- an[["Sum Sq"]]; df <- an[["Df"]]; p <- an[["Pr(>F)"]][1:3]
    N <- length(y)
    
    cells <- list(
      ssa = ss_cell("A", ss[1]), ssb = ss_cell("B", ss[2]), ssab = ss_cell("A&times;B", ss[3]),
      ssw = ss_cell("Within", ss[4]), sst = ss_cell("Total", sum(ss)),
      dfa = df_cell("A", df[1]), dfb = df_cell("B", df[2]), dfab = df_cell("A&times;B", df[3]),
      dfw = df_cell("Within", df[4]), dft = df_cell("Total", sum(df)),
      msw = ms_cell("Within", ss[4] / df[4]),
      la = cell("<em>a</em>", a, 0), lb = cell("<em>b</em>", b, 0), N = cell("<em>N</em>", N, 0)
    )
    rels <- list(
      rel_sum("la", "dfa", 1), rel_sum("lb", "dfb", 1), rel_sum("N", "dft", 1),
      rel_ratio("dfa", "dfab", "dfb"),                       # df_AxB = df_A x df_B
      rel_sum("sst", c("ssa", "ssb", "ssab", "ssw")),
      rel_sum("dft", c("dfa", "dfb", "dfab", "dfw")),
      rel_ratio("msa", "ssa", "dfa"), rel_ratio("msb", "ssb", "dfb"),
      rel_ratio("msab", "ssab", "dfab"), rel_ratio("msw", "ssw", "dfw")
    )
    te <- twoway_effects(cells, rels, list(
      a  = list(sub = "A", ss = ss[1], df = df[1], err = "w"),
      b  = list(sub = "B", ss = ss[2], df = df[2], err = "w"),
      ab = list(sub = "A&times;B", ss = ss[3], df = df[3], err = "w")), eta)
    cells <- te$cells; rels <- te$rels
    
    design <- c("la", "lb", "N")
    forced <- if (diff == "Hard") design else character(0)
    hs <- pick_hidden(cells, rels, setdiff(names(cells), design),
                      sample(blank_counts$between[[diff]], 1), forced)
    
    stem <- if (diff == "Hard") {
      sprintf("A researcher randomly assigned participants to groups formed by crossing %s (Factor A) with %s (Factor B), with the same number of people in every group, and measured their %s. Fill in the blank cells of the ANOVA source table, then work out how many levels each factor had and how many people participated.",
              sc$A$desc, sc$B$desc, sc$label)
    } else {
      sprintf("A researcher randomly assigned participants to one combination of %s (Factor A) and %s (Factor B), with <em>n</em> = %d per group (<em>N</em> = %d), and measured their %s. Fill in the blank cells of the ANOVA source table.",
              lv_txt(sc$A), lv_txt(sc$B), n, N, sc$label)
    }
    
    list(
      cells = cells, hidden = hs$hidden, steps = hs$steps, alpha = alpha, stem = stem,
      title = sprintf("Two-Way ANOVA &ndash; %s", sc$dv),
      hdr = twoway_hdr(eta),
      rows = list(
        effect_row(sprintf("%s (A)", sc$A$name), "a", p[1], eta),
        effect_row(sprintf("%s (B)", sc$B$name), "b", p[2], eta),
        effect_row("A &times; B", "ab", p[3], eta),
        error_row("Within Groups", "w", eta),
        error_row("Total", "t", eta, ms = FALSE)
      ),
      extra_q = c(la = sprintf("How many levels of %s (Factor A) were there?", sc$A$desc),
                  lb = sprintf("How many levels of %s (Factor B) were there?", sc$B$desc),
                  N  = "How many people participated in total?"),
      sig = twoway_sig(sc, p)
    )
  }
  
  # =====================================================================
  # Two-way mixed ANOVA: A between subjects, B within subjects
  # n participants per A group, each measured at every level of B
  # =====================================================================
  mixed_ss <- function(Y, grp) {           # Y: (a*n) x b, grp: A level of each row
    N <- nrow(Y); b <- ncol(Y); a <- length(unique(grp)); n <- N / a; gm <- mean(Y)
    mS  <- rowMeans(Y)
    mA  <- tapply(mS, grp, mean)
    mB  <- colMeans(Y)
    mAB <- apply(Y, 2, function(col) tapply(col, grp, mean))   # a x b
    ss <- c(
      a  = b * n * sum((mA - gm)^2),
      sa = b * sum((mS - mA[grp])^2),
      b  = a * n * sum((mB - gm)^2),
      ab = n * sum((mAB - outer(mA, mB, "+") + gm)^2),
      t  = sum((Y - gm)^2)
    )
    ss["bsa"] <- ss[["t"]] - sum(ss[c("a", "sa", "b", "ab")])
    ss
  }
  
  make_twoway_mixed <- function(seed, diff = "Hard", eta = TRUE) {
    set.seed(seed)
    sc <- twoway_mixed_scenarios[[sample(length(twoway_mixed_scenarios), 1)]]
    a <- length(sc$A$levels); b <- length(sc$B$levels)
    alpha <- sample(alphas, 1)
    n <- sample(6:12, 1); N <- a * n
    grp <- rep(seq_len(a), each = n)
    df <- c(a = a - 1, sa = a * (n - 1), b = b - 1, ab = (a - 1) * (b - 1), bsa = a * (n - 1) * (b - 1))
    df["t"] <- N * b - 1
    repeat {
      s    <- runif(1, 1.5, 3)
      subj <- rnorm(N, 0, runif(1, 1.5, 3))
      mu   <- runif(1, 6, 14) + outer(main_eff(a) * eff_size() * s, main_eff(b) * eff_size() * s, "+") +
        int_eff(a, b) * eff_size() * s
      Y <- sapply(seq_len(b), function(j) clamp(round(mu[grp, j] + subj + rnorm(N, 0, s))))
      ss <- mixed_ss(Y, grp)
      fv <- c((ss[["a"]] / df[["a"]]) / (ss[["sa"]] / df[["sa"]]),
              (ss[["b"]] / df[["b"]]) / (ss[["bsa"]] / df[["bsa"]]),
              (ss[["ab"]] / df[["ab"]]) / (ss[["bsa"]] / df[["bsa"]]))
      if (all(ss[c("sa", "bsa")] > 1) && all(fv >= 0.1)) break
    }
    p <- unname(pf(fv, df[c("a", "b", "ab")], df[c("sa", "bsa", "bsa")], lower.tail = FALSE))
    
    subs <- c(a = "A", sa = "S/A", b = "B", ab = "A&times;B", bsa = "B&times;S/A", t = "Total")
    cells <- list()
    for (e in names(subs)) cells[[paste0("ss", e)]] <- ss_cell(subs[[e]], ss[[e]])
    for (e in names(subs)) cells[[paste0("df", e)]] <- df_cell(subs[[e]], df[[e]])
    for (e in c("sa", "bsa")) cells[[paste0("ms", e)]] <- ms_cell(subs[[e]], ss[[e]] / df[[e]])
    cells$la <- cell("<em>a</em>", a, 0); cells$lb <- cell("<em>b</em>", b, 0); cells$N <- cell("<em>N</em>", N, 0)
    
    rels <- list(
      rel_sum("la", "dfa", 1), rel_sum("lb", "dfb", 1),
      rel_sum("N", c("dfsa", "la")),        # N = a(n - 1) + a
      rel_ratio("dfa", "dfab", "dfb"),      # df_AxB    = df_A x df_B
      rel_ratio("dfsa", "dfbsa", "dfb"),    # df_BxS/A  = df_S/A x df_B
      rel_sum("sst", paste0("ss", c("a", "sa", "b", "ab", "bsa"))),
      rel_sum("dft", paste0("df", c("a", "sa", "b", "ab", "bsa"))),
      rel_ratio("msa", "ssa", "dfa"), rel_ratio("mssa", "sssa", "dfsa"),
      rel_ratio("msb", "ssb", "dfb"), rel_ratio("msab", "ssab", "dfab"),
      rel_ratio("msbsa", "ssbsa", "dfbsa")
    )
    te <- twoway_effects(cells, rels, list(
      a  = list(sub = "A", ss = ss[["a"]], df = df[["a"]], err = "sa"),
      b  = list(sub = "B", ss = ss[["b"]], df = df[["b"]], err = "bsa"),
      ab = list(sub = "A&times;B", ss = ss[["ab"]], df = df[["ab"]], err = "bsa")), eta)
    cells <- te$cells; rels <- te$rels
    
    design <- c("la", "lb", "N")
    forced <- if (diff == "Hard") design else character(0)
    hs <- pick_hidden(cells, rels, setdiff(names(cells), design),
                      sample(blank_counts$mixed[[diff]], 1), forced)
    
    stem <- if (diff == "Hard") {
      sprintf("A researcher randomly assigned participants to a %s (Factor A, between subjects) with the same number of people in each group, then measured each person's %s at every level of %s (Factor B, within subjects). Fill in the blank cells of the ANOVA source table, then work out how many levels each factor had and how many people participated.",
              sc$A$desc, sc$label, sc$B$desc)
    } else {
      sprintf("A researcher randomly assigned participants to a %s (Factor A, between subjects), with <em>n</em> = %d per group (<em>N</em> = %d), then measured each person's %s at every level of %s (Factor B, within subjects). Fill in the blank cells of the ANOVA source table.",
              lv_txt(sc$A), n, N, sc$label, lv_txt(sc$B))
    }
    
    list(
      cells = cells, hidden = hs$hidden, steps = hs$steps, alpha = alpha, stem = stem,
      title = sprintf("Mixed ANOVA &ndash; %s", sc$dv),
      hdr = twoway_hdr(eta),
      rows = list(
        effect_row(sprintf("%s (A)", sc$A$name), "a", p[1], eta),
        error_row("Error Between (S/A)", "sa", eta),
        effect_row(sprintf("%s (B)", sc$B$name), "b", p[2], eta),
        effect_row("A &times; B", "ab", p[3], eta),
        error_row("Error Within (B &times; S/A)", "bsa", eta),
        error_row("Total", "t", eta, ms = FALSE)
      ),
      extra_q = c(la = sprintf("How many levels of %s (Factor A) were there?", sc$A$desc),
                  lb = sprintf("How many levels of %s (Factor B) were there?", sc$B$desc),
                  N  = "How many people participated in total?"),
      sig = twoway_sig(sc, p)
    )
  }
  
  # =====================================================================
  # Two-way within-subjects (repeated measures) ANOVA
  # Every participant is measured in every A x B cell; each effect is
  # tested against its own error term (effect x Subjects)
  # =====================================================================
  rm_ss <- function(Y) {
    n <- dim(Y)[1]; a <- dim(Y)[2]; b <- dim(Y)[3]; gm <- mean(Y)
    mS <- apply(Y, 1, mean); mA <- apply(Y, 2, mean); mB <- apply(Y, 3, mean)
    mAB <- apply(Y, c(2, 3), mean); mAS <- apply(Y, c(1, 2), mean); mBS <- apply(Y, c(1, 3), mean)
    ss <- c(
      s  = a * b * sum((mS - gm)^2),
      a  = n * b * sum((mA - gm)^2),
      b  = n * a * sum((mB - gm)^2),
      ab = n * sum((mAB - outer(mA, mB, "+") + gm)^2),
      as = b * sum((mAS - outer(mS, mA, "+") + gm)^2),
      bs = a * sum((mBS - outer(mS, mB, "+") + gm)^2)
    )
    ss["t"]   <- sum((Y - gm)^2)
    ss["abs"] <- ss["t"] - sum(ss[c("s", "a", "b", "ab", "as", "bs")])
    ss
  }
  
  make_twoway_within <- function(seed, diff = "Hard", eta = TRUE) {
    set.seed(seed)
    sc <- twoway_within_scenarios[[sample(length(twoway_within_scenarios), 1)]]
    a <- length(sc$A$levels); b <- length(sc$B$levels)
    alpha <- sample(alphas, 1)
    n <- sample(8:20, 1)
    df <- c(s = n - 1, a = a - 1, b = b - 1, ab = (a - 1) * (b - 1),
            as = (a - 1) * (n - 1), bs = (b - 1) * (n - 1), abs = (a - 1) * (b - 1) * (n - 1))
    df["t"] <- a * b * n - 1
    repeat {
      s    <- runif(1, 1.5, 3)        # within-person noise
      subj <- rnorm(n, 0, runif(1, 1.5, 3))
      mu   <- runif(1, 6, 14) + outer(main_eff(a) * eff_size() * s, main_eff(b) * eff_size() * s, "+") +
        int_eff(a, b) * eff_size() * s
      Y <- array(NA, c(n, a, b))
      for (i in 1:a) for (j in 1:b) Y[, i, j] <- clamp(round(mu[i, j] + subj + rnorm(n, 0, s)))
      ss <- rm_ss(Y)
      fv <- c((ss["a"] / df["a"]) / (ss["as"] / df["as"]),
              (ss["b"] / df["b"]) / (ss["bs"] / df["bs"]),
              (ss["ab"] / df["ab"]) / (ss["abs"] / df["abs"]))
      if (all(ss[c("as", "bs", "abs")] > 1) && all(fv >= 0.1)) break
    }
    p <- unname(pf(fv, df[c("a", "b", "ab")], df[c("as", "bs", "abs")], lower.tail = FALSE))
    
    subs <- c(a = "A", b = "B", ab = "A&times;B", as = "A&times;S", bs = "B&times;S",
              abs = "A&times;B&times;S", s = "Subjects", t = "Total")
    cells <- list()
    for (e in names(subs)) cells[[paste0("ss", e)]] <- ss_cell(subs[[e]], ss[[e]])
    for (e in names(subs)) cells[[paste0("df", e)]] <- df_cell(subs[[e]], df[[e]])
    for (e in c("as", "bs", "abs")) cells[[paste0("ms", e)]] <- ms_cell(subs[[e]], ss[[e]] / df[[e]])
    cells$la <- cell("<em>a</em>", a, 0); cells$lb <- cell("<em>b</em>", b, 0); cells$n <- cell("<em>n</em>", n, 0)
    
    rels <- list(
      rel_sum("la", "dfa", 1), rel_sum("lb", "dfb", 1), rel_sum("n", "dfs", 1),
      rel_ratio("dfa", "dfab", "dfb"),      # df_AxB   = df_A x df_B
      rel_ratio("dfa", "dfas", "dfs"),      # df_AxS   = df_A x df_S
      rel_ratio("dfb", "dfbs", "dfs"),      # df_BxS   = df_B x df_S
      rel_ratio("dfab", "dfabs", "dfs"),    # df_AxBxS = df_AxB x df_S
      rel_sum("sst", paste0("ss", c("a", "as", "b", "bs", "ab", "abs", "s"))),
      rel_sum("dft", paste0("df", c("a", "as", "b", "bs", "ab", "abs", "s"))),
      rel_ratio("msa", "ssa", "dfa"), rel_ratio("msas", "ssas", "dfas"),
      rel_ratio("msb", "ssb", "dfb"), rel_ratio("msbs", "ssbs", "dfbs"),
      rel_ratio("msab", "ssab", "dfab"), rel_ratio("msabs", "ssabs", "dfabs")
    )
    te <- twoway_effects(cells, rels, list(
      a  = list(sub = "A", ss = ss[["a"]], df = df[["a"]], err = "as"),
      b  = list(sub = "B", ss = ss[["b"]], df = df[["b"]], err = "bs"),
      ab = list(sub = "A&times;B", ss = ss[["ab"]], df = df[["ab"]], err = "abs")), eta)
    cells <- te$cells; rels <- te$rels
    
    design <- c("la", "lb", "n")
    forced <- if (diff == "Hard") design else character(0)
    hs <- pick_hidden(cells, rels, setdiff(names(cells), design),
                      sample(blank_counts$within[[diff]], 1), forced)
    
    stem <- if (diff == "Hard") {
      sprintf("A researcher measured each participant's %s under every combination of %s (Factor A) and %s (Factor B), a fully within-subjects design. Fill in the blank cells of the ANOVA source table, then work out how many levels each factor had and how many people participated.",
              sc$label, sc$A$desc, sc$B$desc)
    } else {
      sprintf("A researcher measured each participant's %s under every combination of %s (Factor A) and %s (Factor B), a fully within-subjects design. <em>n</em> = %d people participated. Fill in the blank cells of the ANOVA source table.",
              sc$label, lv_txt(sc$A), lv_txt(sc$B), n)
    }
    
    list(
      cells = cells, hidden = hs$hidden, steps = hs$steps, alpha = alpha, stem = stem,
      title = sprintf("Repeated Measures ANOVA &ndash; %s", sc$dv),
      hdr = twoway_hdr(eta),
      rows = list(
        effect_row(sprintf("%s (A)", sc$A$name), "a", p[1], eta),
        error_row("Error (A &times; S)", "as", eta),
        effect_row(sprintf("%s (B)", sc$B$name), "b", p[2], eta),
        error_row("Error (B &times; S)", "bs", eta),
        effect_row("A &times; B", "ab", p[3], eta),
        error_row("Error (A &times; B &times; S)", "abs", eta),
        error_row("Subjects (S)", "s", eta, ms = FALSE),
        error_row("Total", "t", eta, ms = FALSE)
      ),
      extra_q = c(la = sprintf("How many levels of %s (Factor A) were there?", sc$A$desc),
                  lb = sprintf("How many levels of %s (Factor B) were there?", sc$B$desc),
                  n  = "How many people participated?"),
      sig = twoway_sig(sc, p)
    )
  }
  
  # =====================================================================
  # Equations accordion (from course review notes)
  # =====================================================================
  equations <- list(
    between = tagList(
      eq_general("In an all-between design, every effect uses MS<sub>Within</sub> as its error term."),
      eq_sec("Degrees of freedom",
             eq_note("<em>a</em>, <em>b</em> = number of levels of Factors A and B; <em>N</em> = total participants"),
             eq(S("df", "A"), "<em>a</em> &minus; 1"),
             eq(S("df", "B"), "<em>b</em> &minus; 1"),
             eq(S("df", "A&times;B"), "(<em>a</em> &minus; 1)(<em>b</em> &minus; 1)"),
             eq(S("df", "Within (Error)"), "<em>N</em> &minus; (<em>a</em> &times; <em>b</em>)"),
             eq(S("df", "Total"), "<em>N</em> &minus; 1")),
      eq_sec("Partial eta squared",
             eq(ETA_P("Factor"), peta("Factor", "Within")),
             eq_note("Use the same SS<sub>Within</sub> for A, B, and A &times; B.")),
      eq_bench),
    mixed = tagList(
      eq_general("A mixed design has two error terms: the between-subjects error (S/A) tests Factor A, and the within-subjects error (B &times; S/A) tests Factor B and the A &times; B interaction."),
      eq_sec("Degrees of freedom",
             eq_note("<em>a</em> = levels of Factor A (between); <em>b</em> = levels of Factor B (within); <em>n</em> = participants per group; <em>N</em> = <em>a</em> &times; <em>n</em> total participants"),
             eq(S("df", "A"), "<em>a</em> &minus; 1"),
             eq(S("df", "Error Between (S/A)"), "<em>a</em>(<em>n</em> &minus; 1)"),
             eq(S("df", "B"), "<em>b</em> &minus; 1"),
             eq(S("df", "A&times;B"), "(<em>a</em> &minus; 1)(<em>b</em> &minus; 1)"),
             eq(S("df", "Error Within (B&times;S/A)"), "<em>a</em>(<em>n</em> &minus; 1)(<em>b</em> &minus; 1)"),
             eq(S("df", "Total"), "(<em>N</em> &times; <em>b</em>) &minus; 1")),
      eq_sec("Partial eta squared",
             eq(ETA_P("A"), peta("A", "S/A")),
             eq(ETA_P("B or A&times;B"), peta("Factor", "B&times;S/A"))),
      eq_bench),
    within = tagList(
      eq_general("Each effect has its own error term (that effect &times; Subjects). Never use MS<sub>Subjects</sub>; the subject piece is only there to help us get Totals."),
      eq_sec("Degrees of freedom",
             eq_note("<em>a</em>, <em>b</em> = number of levels of Factors A and B; <em>n</em> = number of participants. Remember that in within-subjects, we have an additional df of subjects."),
             eq(S("df", "A"), "<em>a</em> &minus; 1"),
             eq(S("df", "B"), "<em>b</em> &minus; 1"),
             eq(S("df", "A&times;B"), "(<em>a</em> &minus; 1)(<em>b</em> &minus; 1)"),
             eq(S("df", "Error of a factor"), "(df of that factor)(<em>n</em> &minus; 1); e.g., df<sub>A&times;S</sub> = (<em>a</em> &minus; 1)(<em>n</em> &minus; 1)"),
             eq(S("df", "Subjects"), "<em>n</em> &minus; 1"),
             eq(S("df", "Total"), "(<em>n</em> &times; <em>a</em> &times; <em>b</em>) &minus; 1")),
      eq_sec("Partial eta squared",
             eq(ETA_P("Factor"), peta("Factor", "Error of Factor")),
             eq_note("This does not use SS<sub>Subjects</sub> or the error terms for other factors.")),
      eq_bench)
  )
  
  types <- c("Between" = "between", "Mixed" = "mixed", "Repeated Measures" = "within", "Random" = "random")
  list(ui = page_ui("a_two", types, "random"), css = "",
       server = function(input, output, session)
         page_server("a_two", list(between = make_twoway_between, mixed = make_twoway_mixed, within = make_twoway_within),
                     list(between = equations$between, mixed = equations$mixed, within = equations$within), "random"))
}, new.env(parent = anova_env))
