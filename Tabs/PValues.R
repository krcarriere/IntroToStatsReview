# =====================================================================
# p-value skill check
# =====================================================================
pv_app <- local({
  # ==== p-Value Skill Check =====================================================
  # Each context has a predicted increase (positive z) and decrease (negative z).
  
  contexts <- list(
    list(
      up   = list(study = "whether daily mindfulness meditation increases working memory capacity",
                  after = "After a week of 10-minute sessions", dv = "working memory score"),
      down = list(study = "whether daily mindfulness meditation reduces perceived stress",
                  after = "After a week of 10-minute sessions", dv = "perceived stress score")
    ),
    list(
      up   = list(study = "whether a morning cup of coffee improves sustained attention",
                  after = "After drinking coffee before a 20-minute vigilance task", dv = "attention score"),
      down = list(study = "whether a morning cup of coffee shortens reaction time",
                  after = "After drinking coffee before a computerized reaction task", dv = "reaction time")
    ),
    list(
      up   = list(study = "whether a brisk 15-minute walk boosts positive mood",
                  after = "After walking around campus before class", dv = "positive mood score"),
      down = list(study = "whether a brisk 15-minute walk lowers test anxiety",
                  after = "After walking around campus right before an exam", dv = "test anxiety score")
    ),
    list(
      up   = list(study = "whether taking a two-week break from social media increases life satisfaction",
                  after = "After two weeks without social media", dv = "life satisfaction score"),
      down = list(study = "whether taking a two-week break from social media reduces loneliness",
                  after = "After two weeks without social media", dv = "loneliness score")
    ),
    list(
      up   = list(study = "whether nightly gratitude journaling increases optimism",
                  after = "After a month of writing three things they were grateful for each night", dv = "optimism score"),
      down = list(study = "whether nightly gratitude journaling decreases rumination",
                  after = "After a month of writing three things they were grateful for each night", dv = "rumination score")
    )
  )
  
  fmt_p   <- function(p) sub("^0", "", sprintf("%.3f", p))
  fmt_z   <- function(z) sprintf("%+.2f", z)
  fmt_pct <- function(p) paste0(sprintf("%.1f", p * 100), "%")
  fmt_a   <- function(a) sub("^0", "", if (a == 0.025) "0.025" else sprintf("%.2f", a))
  
  interp_sentence <- function(sel, dv, z, p) {
    slots <- list(
      prob = c("The probability", "The percent"),
      avg  = c("an average", "a median"),
      hyp  = c("null", "alternative"),
      tf   = c("true", "false"),
      pval = c(fmt_p(p), sub("^\\+", "", fmt_z(z)), fmt_pct(p))
    )
    sprintf(
      "%s of observing %s %s as extreme, or more extreme, as the observed z-score of %s, given that the %s hypothesis is %s, is %s.",
      slots$prob[sel["prob"]], slots$avg[sel["avg"]], dv, fmt_z(z),
      slots$hyp[sel["hyp"]], slots$tf[sel["tf"]], slots$pval[sel["pval"]]
    )
  }
  
  make_interp_options <- function(dv, z, p) {
    correct <- c(prob = 1, avg = 1, hyp = 1, tf = 1, pval = 1)
    opts <- list(correct)
    while (length(opts) < 4) {
      s <- correct
      for (k in sample(names(s), sample(1:2, 1))) {
        s[k] <- if (k == "pval") sample(2:3, 1) else 2
      }
      if (!any(vapply(opts, identical, logical(1), s))) opts[[length(opts) + 1]] <- s
    }
    txt   <- vapply(opts, interp_sentence, character(1), dv = dv, z = z, p = p)
    order <- sample(4)
    list(text = txt[order], correct = which(order == 1))
  }
  
  pv_new_problem <- function() {
    ctx   <- sample(contexts, 1)[[1]]
    dir   <- sample(c("up", "down"), 1)
    v     <- ctx[[dir]]
    z     <- round(runif(1, 1, 2.9), 2) * if (dir == "up") 1 else -1
    p     <- pnorm(-abs(z))
    alpha <- sample(c(.05, .01, .10, .025), 1)
    list(
      z = z, p = p, alpha = alpha, dv = v$dv,
      stem = sprintf(
        "A researcher examines %s. %s, the sample's %s corresponds to a z-score of %s compared to the population.",
        v$study, v$after, v$dv, fmt_z(z)
      ),
      interp = make_interp_options(v$dv, z, p),
      reject_correct = if (p < alpha) "1" else "4"
    )
  }
  
  pv_plot_curve <- function(prob) {
    d    <- curve_df()
    z    <- prob$z
    crit <- round_out(qnorm(1 - prob$alpha)) * sign(z)
    tail <- if (z > 0) d[d$x >= z, ] else d[d$x <= z, ]
    
    g <- ggplot(d, aes(x, y)) +
      geom_area(data = tail, fill = "#582C83", alpha = 0.25) +
      geom_line(linewidth = 0.8) +
      geom_vline(xintercept = z, colour = "#582C83", linewidth = 1) +
      geom_vline(xintercept = crit, colour = "#85714D", linetype = "dashed", linewidth = 1) +
      annotate("label", x = lab_x(z), y = 0.43,
               label = sprintf("Observed z = %s\np = %s", fmt_z(z), fmt_p(prob$p)),
               colour = "#582C83", size = 4) +
      annotate("label", x = lab_x(crit), y = 0.30,
               label = sprintf("Cutoff for α = %s\nz = %s", fmt_a(prob$alpha), fmt_z(crit)),
               colour = "#85714D", size = 4)
    curve_theme(g)
  }
  
  ui <- tagList(
      br(),
      div(class = "stem", textOutput("pv_stem")),
      
      div(class = "qcard",
          h5("1. What is the one-tailed p-value for this observed z-score?"),
          fluidRow(
            column(4, numericInput("pv_ans", NULL, value = NA, step = 0.001))
          ),
          uiOutput("pv_v1")
      ),
      
      div(class = "qcard",
          h5("2. Interpret what this p-value means."),
          div(class = "pill-group stacked mc", uiOutput("pv_interp_ui")),
          uiOutput("pv_v2")
      ),
      
      div(class = "qcard",
          uiOutput("pv_alpha_q"),
          div(class = "pill-group stacked mc", uiOutput("pv_reject_ui")),
          uiOutput("pv_v3")
      ),
      
      actionButton("pv_check", "Check answers", class = "btn-secondary round-btn"),
      actionButton("pv_new", "New problem", class = "btn-primary round-btn"),

      div(class = "pv-plot", plotOutput("pv_plot", height = "360px"))
  )
  
  css <- scope_css("
    .pv-plot { margin-top: 18px; }
  ", ".app-pv")
  
  server <- function(input, output, session) {
    # ---- p-Value ----
    pv <- reactiveValues(prob = pv_new_problem(), checked = FALSE)
    
    observeEvent(input$pv_new, {
      pv$prob    <- pv_new_problem()
      pv$checked <- FALSE
      updateNumericInput(session, "pv_ans", value = NA)
    })
    
    observeEvent(input$pv_check, pv$checked <- TRUE)
    
    output$pv_stem    <- renderText(pv$prob$stem)
    output$pv_alpha_q <- renderUI(h5(HTML(sprintf(
      "3. Using &alpha; = %s, can the researchers reject the null hypothesis? How do you know?",
      fmt_a(pv$prob$alpha)))))
    
    output$pv_interp_ui <- renderUI({
      radioButtons("pv_interp", NULL, selected = character(0), width = "100%",
                   choiceNames = pv$prob$interp$text,
                   choiceValues = as.character(1:4))
    })
    
    output$pv_reject_ui <- renderUI({
      radioButtons("pv_reject", NULL, selected = character(0), width = "100%",
                   choiceNames = c("Yes, because p < α", "Yes, because p > α",
                                   "No, because p < α",  "No, because p > α"),
                   choiceValues = as.character(1:4))
    })
    
    output$pv_v1 <- renderUI({
      req(pv$checked)
      p  <- pv$prob$p
      ok <- !is.na(input$pv_ans) && abs(input$pv_ans - p) <= 0.0006
      verdict(ok, sprintf("p = %s (Table A-1: %% in tail for z = %s is %.2f%%)",
                          fmt_p(p), sub("^0", "", sprintf("%.2f", abs(pv$prob$z))), p * 100))
    })
    
    output$pv_v2 <- renderUI({
      req(pv$checked)
      key <- pv$prob$interp
      ok  <- identical(input$pv_interp, as.character(key$correct))
      verdict(ok, if (!ok) paste("Correct answer:", key$text[key$correct]))
    })
    
    output$pv_v3 <- renderUI({
      req(pv$checked)
      pr <- pv$prob
      ok <- identical(input$pv_reject, pr$reject_correct)
      detail <- if (pr$p < pr$alpha) {
        sprintf("Yes: p = %s is less than α = %s, so we reject the null hypothesis.",
                fmt_p(pr$p), fmt_a(pr$alpha))
      } else {
        sprintf("No: p = %s is greater than α = %s, so we fail to reject the null hypothesis.",
                fmt_p(pr$p), fmt_a(pr$alpha))
      }
      verdict(ok, detail)
    })
    
    output$pv_plot <- renderPlot({
      req(pv$checked)
      pv_plot_curve(pv$prob)
    })
  }
  
  list(ui = ui, css = css, server = server)
})
