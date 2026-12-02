# =====================================================================
# APA-style write-ups
# =====================================================================
apa_app <- local({
  # ---- APA-style write-ups ----------------------------------------------
  # Group 1 is always the group predicted to score higher
  apa_contexts <- list(
    list(desc = "A group of students are asked to learn facts for a course. Some of the facts were presented in videos and other facts were presented in the textbook. Half of the participants then took practice tests about the course information and the other half restudied the information a second time in the same format. Participants were shown specific facts they learned and answered whether they learned that fact from the video or the textbook. The researchers measured the proportion of items that participants answered correctly. The researcher predicted that taking the practice test would lead to better memory for the source of the facts (i.e., video or textbook).",
         g = c("Practice Tests", "Restudying"),
         hyp = "taking practice tests would lead to better memory for the source of the facts than restudying",
         who = c("participants who took practice tests", "participants who restudied"),
         yes = "correctly identified the source of a significantly higher proportion of facts than",
         no  = "did not correctly identify the source of a significantly higher proportion of facts than"),
    list(desc = "A researcher studies whether listening to music with lyrics hurts reading comprehension. Half of the participants read a passage in silence and the other half read the same passage while listening to music with lyrics. Participants then answered comprehension questions about the passage. The researchers measured the proportion of questions that participants answered correctly. The researcher predicted that reading in silence would lead to better comprehension than reading with music.",
         g = c("Silence", "Music with Lyrics"),
         hyp = "reading in silence would lead to better comprehension than reading while listening to music with lyrics",
         who = c("participants who read in silence", "participants who read with music"),
         yes = "answered a significantly higher proportion of comprehension questions correctly than",
         no  = "did not answer a significantly higher proportion of comprehension questions correctly than"),
    list(desc = "A researcher studies how note-taking method affects learning. Half of the participants took notes on a lecture by hand and the other half took notes on a laptop. A week later, participants answered conceptual questions about the lecture. The researchers measured the proportion of questions that participants answered correctly. The researcher predicted that taking notes by hand would lead to better conceptual understanding than taking notes on a laptop.",
         g = c("Handwritten Notes", "Laptop Notes"),
         hyp = "taking notes by hand would lead to better conceptual understanding than taking notes on a laptop",
         who = c("participants who took notes by hand", "participants who took notes on a laptop"),
         yes = "answered a significantly higher proportion of conceptual questions correctly than",
         no  = "did not answer a significantly higher proportion of conceptual questions correctly than")
  )
  
  apa_new_problem <- function() {
    ctx <- sample(apa_contexts, 1)[[1]]
    want_sig <- runif(1) < .5
    repeat {
      n  <- sample(7:30, 1)                      # per group
      SD  <- round(runif(2, .18, .30), 2)
      M2 <- round(runif(1, .40, .60), 2)
      M1 <- round(M2 + runif(1, .03, .20), 2)
      sp <- sqrt((SD[1]^2 + SD[2]^2) / 2)
      t  <- (M1 - M2) / (sp * sqrt(2 / n)); df <- 2 * n - 2
      p  <- pt(t, df, lower.tail = FALSE)        # one-tailed, matching the directional prediction
      if ((p < .05) == want_sig && p > .0005) break
    }
    d <- (M1 - M2) / sp; sig <- p < .05
    st <- list(M = sprintf("%.2f", c(M1, M2)), SD = sprintf("%.2f", SD), t = sprintf("%.2f", t), df = df,
               p = sub("^0", "", sprintf("%.3f", p)), d = sprintf("%.2f", d))
    
    desc <- function(i) sprintf("%s (<em>M</em> = %s, <em>SD</em> = %s)", ctx$who[i], st$M[i], st$SD[i])
    stats_ok   <- sprintf("<em>t</em>(%d) = %s, <em>p</em> = %s, <em>d</em> = %s", df, st$t, st$p, st$d)
    stats_tdf  <- sprintf("<em>t</em> = %s, <em>df</em> = %d, <em>p</em> = %s, <em>d</em> = %s", st$t, df, st$p, st$d)
    stats_p0   <- sprintf("<em>t</em>(%d) = %s, <em>p</em> = 0%s, <em>d</em> = %s", df, st$t, st$p, st$d)
    stats_dfN  <- sprintf("<em>t</em>(%d) = %s, <em>p</em> = %s, <em>d</em> = %s", 2 * n, st$t, st$p, st$d)
    write <- function(verb = if (sig) ctx$yes else ctx$no, order = 1:2, stats = stats_ok, generic = FALSE) {
      body <- if (generic) sprintf("there was %s significant difference between the groups", if (grepl("did not", verb)) "not a" else "a")
      else sprintf("%s %s %s", desc(order[1]), verb, desc(order[2]))
      sprintf("The researcher predicted that %s. An independent-samples <em>t</em>-test showed that %s, %s.", ctx$hyp, body, stats)
    }
    correct <- write()
    wrong_pool <- list(
      sig     = write(verb = if (sig) ctx$no else ctx$yes),
      dir     = write(verb = ctx$yes, order = 2:1),
      fmt     = write(stats = sample(list(stats_tdf, stats_p0, stats_dfN), 1)[[1]]),
      generic = write(generic = TRUE))
    # Spot-the-error item: one error of a known type
    err_types <- c(fmt_t = "The <em>t</em>-statistic is not in APA format; it should be written as <em>t</em>(<em>df</em>) = value.",
                   fmt_p = "The <em>p</em>-value is not in APA format; it should not have a leading zero.",
                   sig   = "The conclusion about significance does not match the <em>p</em>-value.",
                   dir   = "The direction of the difference does not match the means.",
                   miss  = "It does not report the means and standard deviations for each group.")
    # A direction error only reads as a single, clear error when the result is significant
    err <- sample(setdiff(names(err_types), if (!sig) "dir"), 1)
    spot_text <- switch(err, fmt_t = write(stats = stats_tdf), fmt_p = write(stats = stats_p0),
                        sig = wrong_pool$sig, dir = wrong_pool$dir, miss = write(generic = TRUE))
    list(ctx = ctx, st = st, sig = sig, p = p, correct = correct,
         q3 = shuffle(correct, unname(unlist(sample(wrong_pool, 3)))),
         spot = spot_text, q4 = list(text = unname(err_types), correct = which(names(err_types) == err)))
  }
  
  apa_ui <- tagList(
    br(),
    uiOutput("apa_stem"),
    uiOutput("apa_questions"),
    actionButton("apa_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("apa_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .es-table { margin: 8px 0 14px 0; }
    .es-table td { min-width: 70px; }
    .sub-q { font-weight: bold; color: #582C83; margin: 14px 0 8px 0; }
    .write-up { background: #f7f3fa; border-left: 4px solid #85714D; border-radius: 8px; padding: 10px 14px; margin: 6px 0 12px 0; }
    .apa-own textarea { width: 100%; }
  ", ".app-apa")
  
  server <- function(input, output, session) {
    # ---- APA write-ups ----
    apa <- reactiveValues(prob = apa_new_problem(), checked = FALSE)
    observeEvent(input$apa_new, { apa$prob <- apa_new_problem(); apa$checked <- FALSE })
    observeEvent(input$apa_check, apa$checked <- TRUE)
    
    output$apa_stem <- renderUI({
      p <- apa$prob; s <- p$st; g <- p$ctx$g
      div(class = "stem",
          p$ctx$desc,
          tags$table(class = "vc-table es-table",
                     tags$thead(tags$tr(tags$th(g[1]), tags$th(g[2]))),
                     tags$tbody(
                       tags$tr(tags$td(HTML(sprintf("<em>M</em> = %s", s$M[1]))), tags$td(HTML(sprintf("<em>M</em> = %s", s$M[2])))),
                       tags$tr(tags$td(HTML(sprintf("<em>SD</em> = %s", s$SD[1]))), tags$td(HTML(sprintf("<em>SD</em> = %s", s$SD[2])))))),
          tags$table(class = "vc-table es-table",
                     tags$thead(tags$tr(tags$th("Observed t-statistic"), tags$th("df"), tags$th("p"), tags$th("Cohen's d"))),
                     tags$tbody(tags$tr(tags$td(s$t), tags$td(s$df), tags$td(s$p), tags$td(s$d)))),
          tags$small("The p-value is one-tailed, matching the researcher's directional prediction."))
    })
    
    output$apa_questions <- renderUI({
      p <- apa$prob
      tagList(
        div(class = "qcard apa-own",
            h5("1. Write a 1-2 sentence APA-style write-up (not graded; compare yours to the model answer after checking)."),
            textAreaInput("apa_own", NULL, rows = 4, width = "100%",
                          placeholder = "State the hypothesis, the test, whether the result was significant, what happened in the study, and the statistics."),
            uiOutput("apa_v1")),
        div(class = "qcard",
            h5(HTML("2. Using &alpha; = .05, was the result statistically significant?")),
            pill_radio("apa_sig", c("Yes", "No")),
            uiOutput("apa_v2")),
        div(class = "qcard",
            h5("3. Which of these is a correct APA-style write-up of this study?"),
            div(class = "pill-group stacked mc", mc_radio("apa_q3", p$q3)),
            uiOutput("apa_v3")),
        div(class = "qcard",
            h5("4. What is wrong with this write-up?"),
            div(class = "write-up", HTML(p$spot)),
            div(class = "pill-group stacked mc", mc_radio("apa_q4", p$q4)),
            uiOutput("apa_v4"))
      )
    })
    
    output$apa_v1 <- renderUI({
      req(apa$checked)
      tagList(div(class = "sub-q", "Model answer:"), div(class = "write-up", HTML(apa$prob$correct)))
    })
    output$apa_v2 <- renderUI({
      req(apa$checked); p <- apa$prob
      ok <- identical(input$apa_sig, if (p$sig) "Yes" else "No")
      verdict(ok, sprintf("<em>p</em> = %s is %s than &alpha; = .05, so the result %s statistically significant.",
                          p$st$p, if (p$sig) "less" else "greater", if (p$sig) "is" else "is not"))
    })
    output$apa_v3 <- renderUI({
      req(apa$checked); p <- apa$prob
      ok <- identical(input$apa_q3, as.character(p$q3$correct))
      verdict(ok, if (!ok) paste("Correct answer:", p$q3$text[p$q3$correct]) else
        "It states the hypothesis, names the test, describes the result in terms of the study, and reports the statistics in APA format.")
    })
    output$apa_v4 <- renderUI({
      req(apa$checked); p <- apa$prob
      ok <- identical(input$apa_q4, as.character(p$q4$correct))
      verdict(ok, paste0(if (!ok) paste0("Correct answer: ", p$q4$text[p$q4$correct], "<br>") else "",
                         "Corrected version: ", p$correct))
    })
  }
  
  list(ui = apa_ui, css = css, server = server)
})
