# =====================================================================
# Type I and Type II errors
# =====================================================================
te_app <- local({
  # ---- Type I and Type II errors ----------------------------------------
  # yes = the researcher's claim; aux = verb for "in reality they do / do not"
  te_contexts <- list(
    list(stem = "people who play video games have better hand-eye coordination than people who do not play video games",
         sample = "people who play video games", measure = "their hand-eye coordination",
         yes = "people who play video games have better hand-eye coordination than people who do not", aux = c("do", "do not")),
    list(stem = "people who play soccer are more athletic than people who do not play soccer",
         sample = "people who play soccer", measure = "their athletic ability",
         yes = "people who play soccer are more athletic than people who do not", aux = c("are", "are not")),
    list(stem = "people who work at computers all day have worse eyesight than people who do not work at computers all day",
         sample = "people who work at computers all day", measure = "their eyesight",
         yes = "people who work at computers all day have worse eyesight than people who do not", aux = c("do", "do not")),
    list(stem = "people who eat junk food have worse health than people who do not eat junk food",
         sample = "people who eat junk food", measure = "their overall health",
         yes = "people who eat junk food have worse health than people who do not", aux = c("do", "do not")),
    list(stem = "people who perform on stage are more outgoing than people who do not perform on stage",
         sample = "people who perform on stage", measure = "how outgoing they are",
         yes = "people who perform on stage are more outgoing than people who do not", aux = c("are", "are not")),
    list(stem = "people who meditate daily are less stressed than people who do not meditate",
         sample = "people who meditate daily", measure = "their stress levels",
         yes = "people who meditate daily are less stressed than people who do not", aux = c("are", "are not")),
    list(stem = "students who sit in the front row earn higher exam scores than students who sit in the back",
         sample = "students who sit in the front row", measure = "their exam scores",
         yes = "students who sit in the front row earn higher exam scores than students who sit in the back", aux = c("do", "do not"))
  )
  
  te_new_problem <- function() {
    ctx   <- sample(te_contexts, 1)[[1]]
    alpha <- sample(c(.01, .05, .10), 1)
    n     <- sample(c(10, 12, 15, 20), 1)
    a_txt <- sub("^0", "", formatC(alpha, format = "f", digits = 2))
    cells <- c(
      type1  = sprintf("The researcher concludes that %s, but in reality they %s.", ctx$yes, ctx$aux[2]),
      type2  = sprintf("The researcher does not find evidence that %s, but in reality they %s.", ctx$yes, ctx$aux[1]),
      hit    = sprintf("The researcher concludes that %s, and in reality they %s.", ctx$yes, ctx$aux[1]),
      retain = sprintf("The researcher does not find evidence that %s, and in reality they %s.", ctx$yes, ctx$aux[2]))
    q_cells <- function(right) shuffle(cells[[right]], unname(cells[names(cells) != right]))
    
    # Ways to reduce Type II error (one correct, three that increase it or do nothing)
    bigger_n  <- sample(c(30, 40, 50, 100), 1)
    fixes <- c(sprintf("Increase the sample size from %d to %d people.", n, bigger_n),
               "Use a more precise measure, so there is less variability in scores.",
               if (alpha < .10) sprintf("Use a less strict significance level (e.g., &alpha; = %s instead of %s).",
                                        if (alpha == .01) ".05" else ".10", a_txt))
    traps <- c(sprintf("Decrease the sample size from %d to %d people.", n, as.integer(max(4, n %/% 2))),
               sprintf("Use a stricter significance level (e.g., &alpha; = %s instead of %s).", if (alpha == .01) ".001" else ".01", a_txt),
               "Use a noisier measure, so there is more variability in scores.",
               "Nothing; the chance of a Type II error is fixed by &alpha; and cannot be changed.")
    
    list(ctx = ctx, alpha = alpha, a_txt = a_txt, n = n, cells = cells,
         stem = sprintf("A researcher wants to know if %s. They select a sample of %d %s and measure %s. They conduct a hypothesis test using &alpha; = %s.",
                        ctx$stem, n, ctx$sample, ctx$measure, a_txt),
         q1 = q_cells("type1"), q2 = q_cells("type2"),
         q3 = shuffle(
           sprintf("%s, because the probability of a Type I error equals the significance level (&alpha;) the researcher chose.", a_txt),
           c(sprintf("%s, because that is the probability that the researcher makes the correct decision.", sub("^0", "", formatC(1 - alpha, format = "f", digits = 2))),
             sprintf("It depends on the sample size of %d people, so it cannot be determined from this information.", n),
             "It equals the p-value, so it cannot be known until the test is run.")),
         q4 = shuffle(sample(fixes, 1), sample(traps, 3)))
  }
  
  te_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("te_stem")),
    uiOutput("te_questions"),
    actionButton("te_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("te_new", "New problem", class = "btn-primary round-btn"),
    br(), br(),
    uiOutput("te_matrix")
  )
  
  css <- scope_css("
    .te-table { width: 100%; }
    .te-table td.lbl { white-space: normal; max-width: 300px; }
    .te-table .te-h { font-weight: normal; font-size: 0.85em; opacity: 0.85; }
    .te-table td.te-ok  { background: #eef6e8; }
    .te-table td.te-bad { background: #fbecea; }
    .te-lab { font-weight: bold; }
    .te-sub { font-size: 0.9em; color: #555; }
  ", ".app-te")
  
  server <- function(input, output, session) {
    # ---- Type I and Type II errors ----
    te <- reactiveValues(prob = te_new_problem(), checked = FALSE)
    observeEvent(input$te_new, { te$prob <- te_new_problem(); te$checked <- FALSE })
    observeEvent(input$te_check, te$checked <- TRUE)
    
    output$te_stem <- renderUI(HTML(te$prob$stem))
    
    output$te_questions <- renderUI({
      p <- te$prob
      card <- function(i, title, mc) div(class = "qcard", h5(HTML(title)),
                                         div(class = "pill-group stacked mc", mc_radio(paste0("te_q", i), mc)), uiOutput(paste0("te_v", i)))
      tagList(
        card(1, "1. Which of these would be a Type I error in this study?", p$q1),
        card(2, "2. Which of these would be a Type II error in this study?", p$q2),
        card(3, "3. What is the probability of a Type I error in this case? How do you know?", p$q3),
        card(4, "4. Which of these would reduce the likelihood of a Type II error?", p$q4)
      )
    })
    
    te_explain <- c(
      "A Type I error is rejecting the null hypothesis when it is actually true: concluding there is an effect when there really is not one.",
      "A Type II error is failing to reject the null hypothesis when it is actually false: missing an effect that really exists.",
      "The researcher sets the chance of a Type I error when choosing &alpha;. The sample size does not change it.",
      "Type II error goes down when the test has more power: a larger sample, less variability, or a less strict &alpha; (which trades off against a higher chance of a Type I error).")
    
    for (i in 1:4) local({
      ii <- i
      output[[paste0("te_v", ii)]] <- renderUI({
        req(te$checked)
        key <- te$prob[[paste0("q", ii)]]
        ok  <- identical(input[[paste0("te_q", ii)]], as.character(key$correct))
        verdict(ok, paste(if (!ok) paste0("Correct answer: ", key$text[key$correct], "<br>") else "", te_explain[ii]))
      })
    })
    
    output$te_matrix <- renderUI({
      req(te$checked)
      p <- te$prob; y <- p$ctx$yes
      cell <- function(lab, sub, cls) tags$td(class = cls, div(class = "te-lab", lab), div(class = "te-sub", HTML(sub)))
      div(class = "qcard",
          h5("Decision table for this study"),
          tags$table(class = "vc-table te-table",
                     tags$thead(tags$tr(tags$th(""),
                                        tags$th(HTML(sprintf("In reality, they %s<br><span class='te-h'>(null hypothesis is false)</span>", p$ctx$aux[1]))),
                                        tags$th(HTML(sprintf("In reality, they %s<br><span class='te-h'>(null hypothesis is true)</span>", p$ctx$aux[2]))))),
                     tags$tbody(
                       tags$tr(tags$td(class = "lbl", HTML(sprintf("Researcher concludes that %s<br><span class='te-h'>(reject the null)</span>", y))),
                               cell("Correct decision", "Power = 1 &minus; &beta;", "te-ok"),
                               cell("Type I error", sprintf("Probability = &alpha; = %s", p$a_txt), "te-bad")),
                       tags$tr(tags$td(class = "lbl", HTML("Researcher does not find evidence<br><span class='te-h'>(fail to reject the null)</span>")),
                               cell("Type II error", "Probability = &beta;", "te-bad"),
                               cell("Correct decision", sprintf("Probability = 1 &minus; &alpha; = %s", sub("^0", "", formatC(1 - p$alpha, format = "f", digits = 2))), "te-ok"))
                     )))
    })
  }
  
  list(ui = te_ui, css = css, server = server)
})
