# =====================================================================
# Hand-calculating an independent-samples t-test
#   33% of problems assume equal variances (pooled), 67% unequal (unpooled / Welch)
#   Answers: observed t, df, cutoff (alpha = .05, two-tailed), reject or not
# =====================================================================
ht_app <- local({
  P_EQUAL <- 1 / 3     # chance a problem says "Assume equal variances"
  ALPHA   <- .05       # two-tailed

  # ---- Scenario registry: add one entry to add a scenario ----------------
  # Stem: "<q> Twelve participants <a1> (M, SD) <after>, while another fourteen participants <a2> (M, SD)."
  ht_contexts <- list(
    list(q = "A cognitive psychologist wants to know whether caffeine affects problem-solving ability.",
         a1 = "drink coffee", a2 = "drink decaf", after = "before completing a logic test", mu = 16, sd = 4),
    list(q = "A sleep researcher wants to know whether losing a night of sleep affects memory.",
         a1 = "get a full night of sleep", a2 = "stay awake all night", after = "before taking a memory test", mu = 22, sd = 5),
    list(q = "An educational psychologist wants to know whether background music affects reading comprehension.",
         a1 = "read a passage in silence", a2 = "read the same passage with music playing", after = "and then answer comprehension questions", mu = 14, sd = 3),
    list(q = "A health psychologist wants to know whether a short walk affects mood.",
         a1 = "take a 15-minute walk", a2 = "sit quietly for 15 minutes", after = "before rating their mood", mu = 30, sd = 6),
    list(q = "An educational psychologist wants to know whether note-taking method affects learning.",
         a1 = "take notes by hand", a2 = "take notes on a laptop", after = "during a lecture and then complete a quiz", mu = 18, sd = 4),
    list(q = "A clinical psychologist wants to know whether a brief mindfulness exercise affects test anxiety.",
         a1 = "complete a mindfulness exercise", a2 = "read a magazine", after = "before rating their test anxiety", mu = 25, sd = 5)
  )

  num_words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten",
                 "eleven", "twelve", "thirteen", "fourteen", "fifteen", "sixteen", "seventeen", "eighteen", "nineteen", "twenty",
                 paste0("twenty-", c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")), "thirty")
  cap <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

  # ---- Table A-2 rows (students round df down to a row) ----
  t_rows   <- c(1:30, seq(35, 100, 5))
  table_df <- function(df) max(t_rows[t_rows <= floor(df + 1e-9)])
  crit     <- function(df) qt(1 - ALPHA / 2, df)

  # ---- Calculations ---------------------------------------------------------
  ht_stats <- function(M, S, n, equal) {
    v <- S^2 / n                                            # s^2 / n for each group
    if (equal) {
      sp2 <- ((n[1] - 1) * S[1]^2 + (n[2] - 1) * S[2]^2) / (sum(n) - 2)
      se  <- sqrt(sp2 * (1 / n[1] + 1 / n[2])); df <- sum(n) - 2
    } else {
      sp2 <- NA
      se  <- sqrt(sum(v)); df <- sum(v)^2 / (v[1]^2 / (n[1] - 1) + v[2]^2 / (n[2] - 1))
    }
    t <- (M[1] - M[2]) / se
    list(v = v, sp2 = sp2, se = se, df = df, t = t,
         cut_lo = crit(df), cut_hi = crit(table_df(df)))      # exact df vs. table row
  }

  ht_new_problem <- function() {
    ctx   <- sample(ht_contexts, 1)[[1]]
    equal <- runif(1) < P_EQUAL
    want_sig <- runif(1) < .5
    repeat {
      n <- sample(8:30, 2)
      s <- ctx$sd * runif(1, .8, 1.2)
      S <- if (equal) s * c(1, runif(1, .85, 1.15)) else sample(c(s, s * runif(1, 1.4, 2.2)))
      d <- if (want_sig) runif(1, .9, 1.6) else runif(1, 0, .35)
      diff <- sample(c(-1, 1), 1) * d * sqrt(mean(S^2))
      M <- round(ctx$mu + c(diff / 2, -diff / 2), 2); S <- round(S, 2)
      st <- ht_stats(M, S, n, equal)
      # keep clear of the cutoff, so table rounding never flips the decision
      if ((abs(st$t) > st$cut_hi) == want_sig &&
          (abs(st$t) > st$cut_hi + .05 || abs(st$t) < st$cut_lo - .05)) break
    }
    list(ctx = ctx, equal = equal, M = M, S = S, n = n, st = st, reject = abs(st$t) > st$cut_hi,
         stem = sprintf("%s %s participants %s (<em>M</em> = %.2f, <em>SD</em> = %.2f) %s, while another %s participants %s (<em>M</em> = %.2f, <em>SD</em> = %.2f). <strong>%s</strong>",
                        ctx$q, cap(num_words[n[1]]), ctx$a1, M[1], S[1], ctx$after,
                        num_words[n[2]], ctx$a2, M[2], S[2],
                        if (equal) "Assume equal variances." else "Assume unequal variances."))
  }

  # ---- Grading --------------------------------------------------------------
  ok_t   <- function(x, st) !is.null(x) && !is.na(x) && abs(abs(x) - abs(st$t)) <= max(.02, .01 * abs(st$t))   # either sign
  ok_df  <- function(x, st, equal) !is.null(x) && !is.na(x) &&
    (if (equal) abs(x - st$df) < 1e-6 else abs(x - st$df) <= .1 || abs(x - floor(st$df)) < 1e-6)
  ok_cut <- function(x, st) !is.null(x) && !is.na(x) && abs(x) >= st$cut_lo - .01 && abs(x) <= st$cut_hi + .01

  # ---- Formula display (stacked fractions and square roots in plain HTML) ----
  fr <- function(n, d) sprintf('<span class="fr"><span class="fr-n">%s</span><span class="fr-d">%s</span></span>', n, d)
  sq <- function(x) sprintf('<span class="sq"><svg class="sq-r" viewBox="0 0 10 20" preserveAspectRatio="none"><path d="M0 13 L2.5 11.5 L5.5 19.5 L10 0.5" fill="none" stroke="#333" stroke-width="1.2" vector-effect="non-scaling-stroke"/></svg><span class="sq-in">%s</span></span>', x)
  v_ <- function(x, i) sprintf("<em>%s</em><sub>%s</sub>", x, i)
  s2 <- function(i) sprintf("<em>s</em><sub>%s</sub><sup>2</sup>", i)
  sp2_ <- "<em>s</em><sub>p</sub><sup>2</sup>"

  ht_eqs <- eq_box(
    eq_line(sprintf("<em>t</em> = %s", fr(sprintf("%s &minus; %s", v_("M", 1), v_("M", 2)), "<em>SE</em>"))),
    eq_note("<strong>Equal variances assumed (pooled):</strong>"),
    eq_line(sprintf("%s = %s", sp2_, fr(sprintf("(%s &minus; 1)%s + (%s &minus; 1)%s", v_("n", 1), s2(1), v_("n", 2), s2(2)),
                                        sprintf("%s + %s &minus; 2", v_("n", 1), v_("n", 2))))),
    eq_line(sprintf("<em>SE</em><sub>Pooled</sub> = %s", sq(sprintf("%s(%s + %s)", sp2_, fr(1, v_("n", 1)), fr(1, v_("n", 2)))))),
    eq_line(sprintf("<em>df</em><sub>Pooled</sub> = %s + %s &minus; 2", v_("n", 1), v_("n", 2))),
    eq_note("<strong>Unequal variances assumed (unpooled):</strong>"),
    eq_line(sprintf("<em>SE</em><sub>Unpooled</sub> = %s", sq(sprintf("%s + %s", fr(s2(1), v_("n", 1)), fr(s2(2), v_("n", 2)))))),
    eq_line(sprintf("<em>df</em><sub>Unpooled</sub> = %s",
                    fr(sprintf("(%s + %s)<sup>2</sup>", fr(s2(1), v_("n", 1)), fr(s2(2), v_("n", 2))),
                       sprintf("%s + %s", fr(sprintf("(%s)<sup>2</sup>", fr(s2(1), v_("n", 1))), sprintf("%s &minus; 1", v_("n", 1))),
                               fr(sprintf("(%s)<sup>2</sup>", fr(s2(2), v_("n", 2))), sprintf("%s &minus; 1", v_("n", 2))))))),
    eq_note("<strong>Effect size:</strong>"),
    eq_line(sprintf("<em>d</em> = %s", fr(sprintf("%s &minus; %s", v_("M", 1), v_("M", 2)), sq(sp2_))))
  )

  ht_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("ht_stem")),
    ht_eqs,
    div(class = "qcard",
        h5("1. Calculate the observed t-value by hand."),
        numericInput("ht_t", "Observed t", value = NA, step = 0.01, width = "190px"),
        uiOutput("ht_v1")),
    div(class = "qcard",
        h5("2. What are the degrees of freedom?"),
        numericInput("ht_df", "df", value = NA, step = 0.01, width = "190px"),
        uiOutput("ht_v2")),
    div(class = "qcard",
        h5(HTML("3. Using &alpha; = .05 (two-tailed), what is the cutoff t-value?")),
        p(class = "hint", "Use Table A-2. If your df is not a whole number or is not in the table, use the next lower df."),
        numericInput("ht_cut", "Cutoff t", value = NA, step = 0.001, width = "190px"),
        uiOutput("ht_v3")),
    div(class = "qcard",
        h5("4. Would you reject or fail to reject the null hypothesis?"),
        pill_radio("ht_rej", c("Reject the null hypothesis" = "reject", "Fail to reject the null hypothesis" = "fail")),
        uiOutput("ht_v4")),
    uiOutput("ht_work"),
    actionButton("ht_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("ht_new", "New problem", class = "btn-primary round-btn")
  )

  css <- scope_css("
    .fr { display: inline-flex; flex-direction: column; vertical-align: middle; text-align: center; margin: 0 3px; }
    .fr-n { border-bottom: 1px solid #333; padding: 0 4px 1px 4px; }
    .fr-d { padding: 1px 4px 0 4px; }
    .sq { display: inline-flex; align-items: stretch; vertical-align: middle; }
    .sq-r { width: 11px; height: auto; align-self: stretch; flex: 0 0 11px; }
    .sq-in { border-top: 1.2px solid #333; padding: 3px 3px 0 2px; line-height: 1.6; }
    .eq { line-height: 1.6; padding: 8px 0 4px 0; }
    .hint { color: #555; font-size: 0.95em; margin: -4px 0 10px 0; }
    .work-step { font-family: 'Cambria Math', 'Times New Roman', serif; font-size: 16px; margin: 10px 0; line-height: 1.6; }
  ", ".app-ht")

  server <- function(input, output, session) {
    ht <- reactiveValues(prob = ht_new_problem(), checked = FALSE)
    observeEvent(input$ht_new, {
      ht$prob <- ht_new_problem(); ht$checked <- FALSE
      for (id in c("ht_t", "ht_df", "ht_cut")) updateNumericInput(session, id, value = NA)
      updateRadioButtons(session, "ht_rej", selected = character(0))
    })
    observeEvent(input$ht_check, ht$checked <- TRUE)

    output$ht_stem <- renderUI(HTML(ht$prob$stem))

    output$ht_v1 <- renderUI({
      req(ht$checked); p <- ht$prob; st <- p$st
      verdict(ok_t(input$ht_t, st), sprintf("<em>t</em> = %.2f, using the %s formula because the problem says to assume %s variances. (The sign only depends on which group you call Group 1.)",
                                             st$t, if (p$equal) "pooled" else "unpooled", if (p$equal) "equal" else "unequal"))
    })
    output$ht_v2 <- renderUI({
      req(ht$checked); p <- ht$prob; st <- p$st
      verdict(ok_df(input$ht_df, st, p$equal),
              if (p$equal) sprintf("<em>df</em> = %d + %d &minus; 2 = %d.", p$n[1], p$n[2], st$df)
              else sprintf("<em>df</em> = %.2f using the unpooled formula (%d is also accepted, rounding down for the table).", st$df, floor(st$df)))
    })
    output$ht_v3 <- renderUI({
      req(ht$checked); p <- ht$prob; st <- p$st; row <- table_df(st$df)
      df_txt <- if (p$equal) as.character(st$df) else sprintf("%.2f", st$df)
      verdict(ok_cut(input$ht_cut, st),
              sprintf("Cutoff = &plusmn;%.3f (t-table row <em>df</em> = %d, two-tailed &alpha; = .05).%s", st$cut_hi, row,
                      if (abs(st$cut_hi - st$cut_lo) > .001) sprintf(" Using the exact <em>df</em> of %s gives &plusmn;%.3f; anything in between is accepted.", df_txt, st$cut_lo) else ""))
    })
    output$ht_v4 <- renderUI({
      req(ht$checked); p <- ht$prob; st <- p$st
      verdict(identical(input$ht_rej, if (p$reject) "reject" else "fail"),
              sprintf("|<em>t</em>| = %.2f is %s than the cutoff of %.3f, so we %s the null hypothesis.",
                      abs(st$t), if (p$reject) "greater" else "less", st$cut_hi, if (p$reject) "reject" else "fail to reject"))
    })

    output$ht_work <- renderUI({
      req(ht$checked)
      p <- ht$prob; st <- p$st; M <- p$M; S <- p$S; n <- p$n; v <- st$v
      f2 <- function(x) sprintf("%.2f", x); f3 <- function(x) sprintf("%.3f", x)
      step <- function(...) div(class = "work-step", HTML(paste0(...)))
      t_line <- step("<em>t</em> = ", fr(sprintf("%s &minus; %s", v_("M", 1), v_("M", 2)), "<em>SE</em>"), " = ",
                     fr(sprintf("%s &minus; %s", f2(M[1]), f2(M[2])), f3(st$se)), " = <strong>", f2(st$t), "</strong>")
      steps <- if (p$equal) tagList(
        step(sp2_, " = ", fr(sprintf("(%d &minus; 1)(%s)<sup>2</sup> + (%d &minus; 1)(%s)<sup>2</sup>", n[1], f2(S[1]), n[2], f2(S[2])),
                             sprintf("%d + %d &minus; 2", n[1], n[2])), " = ", f3(st$sp2)),
        step("<em>SE</em><sub>Pooled</sub> = ", sq(sprintf("%s(%s + %s)", f3(st$sp2), fr(1, n[1]), fr(1, n[2]))), " = ", f3(st$se)),
        t_line,
        step("<em>df</em><sub>Pooled</sub> = ", n[1], " + ", n[2], " &minus; 2 = <strong>", st$df, "</strong>"))
      else tagList(
        step("<em>SE</em><sub>Unpooled</sub> = ", sq(sprintf("%s + %s", fr(sprintf("(%s)<sup>2</sup>", f2(S[1])), n[1]), fr(sprintf("(%s)<sup>2</sup>", f2(S[2])), n[2]))),
             " = ", sq(sprintf("%s + %s", f3(v[1]), f3(v[2]))), " = ", f3(st$se)),
        t_line,
        step("<em>df</em><sub>Unpooled</sub> = ", fr(sprintf("(%s + %s)<sup>2</sup>", f3(v[1]), f3(v[2])),
                                                   sprintf("%s + %s", fr(sprintf("(%s)<sup>2</sup>", f3(v[1])), n[1] - 1), fr(sprintf("(%s)<sup>2</sup>", f3(v[2])), n[2] - 1))),
             " = <strong>", f2(st$df), "</strong>"))
      div(class = "qcard",
          h5(sprintf("Worked solution (%s)", if (p$equal) "pooled: equal variances assumed" else "unpooled: unequal variances assumed")),
          steps,
          step("Cutoff (<em>df</em> = ", table_df(st$df), ", two-tailed &alpha; = .05) = &plusmn;", f3(st$cut_hi),
               " &rarr; |<em>t</em>| = ", f2(abs(st$t)), if (p$reject) " &gt; " else " &lt; ", f3(st$cut_hi),
               " &rarr; <strong>", if (p$reject) "reject" else "fail to reject", " the null hypothesis</strong>"))
    })
  }

  list(ui = ht_ui, css = css, server = server)
})
