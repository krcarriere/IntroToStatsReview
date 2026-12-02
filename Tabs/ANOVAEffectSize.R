# =====================================================================
# ANOVA effect size (partial eta squared)
# =====================================================================
es_app <- local({
  # ---- ANOVA effect size ("&eta;<sup>2</sup><sub>p</sub>") -------------------------------------------
  es_contexts <- list(
    list(who = "A doctor", aim = "compare the effects of different over-the-counter medications on different types of pain",
         groups = "no medication, placebo (sugar pill), Tylenol, Advil",
         people = c("people who report having migraines", "people who report having back pain"),
         dv = c("migraine pain", "back pain"), short = c("Migraines", "Back pain"), cond = "condition (migraines or back pain)",
         verb = "the medications"),
    list(who = "A professor", aim = "compare different study strategies in two different courses",
         groups = "rereading, highlighting, flashcards, practice testing",
         people = c("students in a statistics course", "students in a history course"),
         dv = c("statistics exam scores", "history exam scores"), short = c("Statistics", "History"), cond = "course (statistics or history)",
         verb = "the study strategies"),
    list(who = "A clinical psychologist", aim = "compare different treatments for two types of symptoms",
         groups = "waitlist, cognitive-behavioral therapy, mindfulness, medication",
         people = c("people who report anxiety", "people who report depression"),
         dv = c("anxiety symptoms", "depression symptoms"), short = c("Anxiety", "Depression"), cond = "type of symptom (anxiety or depression)",
         verb = "the treatments")
  )
  
  es_new_problem <- function() {
    ctx <- sample(es_contexts, 1)[[1]]
    repeat {
      r <- runif(2, .12, .42)
      if (abs(r[1] - r[2]) < .07) next
      win <- which.max(r)
      Ns  <- sort(sample(seq(30, 90, 10), 2))
      # Usually give the bigger sample to the smaller effect, so a bigger F is a trap
      N <- if (runif(1) < .7) replace(c(0, 0), c(win, 3 - win), Ns) else sample(Ns)
      sst <- sample(300:1000, 2)
      ssb <- round(r * sst); ssw <- sst - ssb; dfw <- N - 4
      Fv  <- (ssb / 3) / (ssw / dfw)
      if (all(Fv > qf(.95, 3, dfw))) break
    }
    R2 <- ssb / sst; win <- which.max(R2); s <- ctx$short
    list(ctx = ctx, N = N, ssb = ssb, ssw = ssw, sst = sst, dfw = dfw, F = Fv, R2 = R2, win = win,
         q3 = shuffle(
           sprintf("%s, because group explained a larger percentage of the variability (larger &eta;<sup>2</sup><sub>p</sub>).", s[win]),
           c(sprintf("%s, because group explained a larger percentage of the variability (larger &eta;<sup>2</sup><sub>p</sub>).", s[3 - win]),
             sprintf("%s, because its <em>F</em> is larger.", s[which.max(Fv)]),
             sprintf("%s, because its <em>SS</em><sub>Between</sub> is larger.", s[which.max(ssb)]))))
  }
  
  anova_tbl <- function(ssb, ssw, dfw) {
    msb <- ssb / 3; msw <- ssw / dfw
    tags$table(class = "vc-table es-table",
               tags$thead(tags$tr(tags$th("Source"), tags$th("SS"), tags$th("df"), tags$th(HTML("MS")), tags$th("F"))),
               tags$tbody(
                 tags$tr(tags$td(class = "lbl", "Between"), tags$td(ssb), tags$td(3), tags$td(fmt(msb)), tags$td(fmt(msb / msw))),
                 tags$tr(tags$td(class = "lbl", "Error"), tags$td(ssw), tags$td(dfw), tags$td(fmt(msw)), tags$td("")),
                 tags$tr(tags$td(class = "lbl", "Total"), tags$td(ssb + ssw), tags$td(dfw + 3), tags$td(""), tags$td(""))))
  }
  
  es_ui <- tagList(
    br(),
    uiOutput("es_stem"),
    eq_box(
      eq_line("&eta;<sup>2</sup><sub>p</sub> = <em>SS</em><sub>Between</sub> / <em>SS</em><sub>Total</sub>"),
      eq_note("The proportion of the total variability in scores that is explained by group. Multiply by 100 for a percentage. (Also called &eta;&sup2;.)"),
      eq_line("Small: &eta;<sup>2</sup><sub>p</sub> = .01 &nbsp;&nbsp; Medium: &eta;<sup>2</sup><sub>p</sub> = .06 &nbsp;&nbsp; Large: &eta;<sup>2</sup><sub>p</sub> = .14")
    ),
    uiOutput("es_questions"),
    actionButton("es_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("es_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .es-table { margin: 8px 0 14px 0; }
    .es-table td { min-width: 70px; }
  ", ".app-es")
  
  server <- function(input, output, session) {
    # ---- ANOVA effect size ----
    es <- reactiveValues(prob = es_new_problem(), checked = FALSE)
    observeEvent(input$es_new, { es$prob <- es_new_problem(); es$checked <- FALSE })
    observeEvent(input$es_check, es$checked <- TRUE)
    
    output$es_stem <- renderUI({
      p <- es$prob; c <- p$ctx
      div(class = "stem",
          HTML(sprintf("%s wants to %s. They recruit %s %s and assign them to one of 4 groups (%s). They record the participants' level of %s. They find the following data:",
                       c$who, c$aim, p$N[1], c$people[1], c$groups, c$dv[1])),
          anova_tbl(p$ssb[1], p$ssw[1], p$dfw[1]),
          HTML(sprintf("They find a significant effect of group on %s.<br><br>They also recruit %s %s, assign them to the same 4 groups, and record the participants' level of %s. They find the following data:",
                       c$dv[1], p$N[2], c$people[2], c$dv[2])),
          anova_tbl(p$ssb[2], p$ssw[2], p$dfw[2]),
          HTML(sprintf("They also find a significant effect of group on %s.", c$dv[2])))
    })
    
    output$es_questions <- renderUI({
      p <- es$prob; c <- p$ctx
      card <- function(i) div(class = "qcard",
                              h5(sprintf("%d. Calculate the effect size for %s. What percentage of variability in %s was explained by the group participants were assigned to?", i, c$dv[i], c$dv[i])),
                              div(class = "stat-row",
                                  numericInput(paste0("es_r", i), HTML("Effect size (&eta;<sup>2</sup><sub>p</sub>)"), value = NA, step = 0.01, width = "190px"),
                                  numericInput(paste0("es_pct", i), "Percent explained (%)", value = NA, step = 0.1, width = "190px")),
                              uiOutput(paste0("es_v", i)))
      tagList(card(1), card(2),
              div(class = "qcard",
                  h5(sprintf("3. Which %s did %s have a greater effect on?", c$cond, c$verb)),
                  div(class = "pill-group stacked mc", mc_radio("es_q3", p$q3)),
                  uiOutput("es_v3")))
    })
    
    for (i in 1:2) local({
      ii <- i
      output[[paste0("es_v", ii)]] <- renderUI({
        req(es$checked)
        p <- es$prob
        tagList(
          div(class = "clt-marks",
              key_mark("Partial η²", num_ok(input[[paste0("es_r", ii)]], p$R2[ii], 0.011), fmt_d(p$R2[ii])),
              key_mark("Percent", num_ok(input[[paste0("es_pct", ii)]], 100 * p$R2[ii], 1.1), paste0(fmt(100 * p$R2[ii], 1), "%"))),
          div(class = "clt-note", HTML(sprintf(
            "&eta;<sup>2</sup><sub>p</sub> = <em>SS</em><sub>Between</sub> / <em>SS</em><sub>Total</sub> = %s / %s = %s, so group explained %s%% of the variability in %s.",
            p$ssb[ii], p$sst[ii], fmt_d(p$R2[ii]), fmt(100 * p$R2[ii], 1), p$ctx$dv[ii]))))
      })
    })
    
    output$es_v3 <- renderUI({
      req(es$checked)
      p <- es$prob; s <- p$ctx$short
      ok <- identical(input$es_q3, as.character(p$q3$correct))
      verdict(ok, sprintf("&eta;<sup>2</sup><sub>p</sub> = %s for %s vs. &eta;<sup>2</sup><sub>p</sub> = %s for %s. Compare effect sizes, not <em>F</em> or <em>SS</em>: <em>F</em> grows with sample size, and <em>SS</em> depends on how spread out the scores are overall.",
                          fmt_d(p$R2[1]), s[1], fmt_d(p$R2[2]), s[2]))
    })
  }
  
  list(ui = es_ui, css = css, server = server)
})
