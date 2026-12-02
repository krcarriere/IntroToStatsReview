# =====================================================================
# Variability (SS, variance, SD)
# =====================================================================
vc_app <- local({
  # ---- Variability ----------------------------------------------------
  # Variance denominator: "N" (SD² = SS / N) or "N - 1" (SD² = SS / (N - 1))
  VAR_DENOM <- "N"
  vc_n <- 5
  
  vc_contexts <- list(
    list(task = "timed how long it took them to solve a difficult puzzle", unit = "minutes", means = seq(60, 180, 5), k = 5),
    list(task = "counted how many words they could recall from a list of 40", unit = "words", means = 12:28, k = 4),
    list(task = "recorded how many hours they slept the night before an exam", unit = "hours", means = 5:8, k = 2),
    list(task = "timed how long it took them to read a short article", unit = "minutes", means = 10:20, k = 4)
  )
  
  vc_new_problem <- function() {
    ctx <- sample(vc_contexts, 1)[[1]]
    M   <- sample(ctx$means, 1); k <- ctx$k
    repeat {
      d <- sample(-k:k, vc_n - 1, replace = TRUE); d <- c(d, -sum(d))
      if (abs(d[vc_n]) <= k && length(unique(d)) >= 3) break
    }
    ss  <- sum(d^2)
    den <- if (VAR_DENOM == "N") vc_n else vc_n - 1
    v   <- ss / den
    list(ctx = ctx, M = M, x = M + d, dev = d, sq = d^2, ss = ss, den = den, var = v, sd = sqrt(v),
         interp = shuffle(
           sprintf("On average, participants' scores were about %s %s away from the mean of %s %s.", fmt(sqrt(v)), ctx$unit, M, ctx$unit),
           c(sprintf("On average, participants' scores were about %s %s away from the mean of %s %s.", fmt(v), ctx$unit, M, ctx$unit),
             sprintf("On average, participants' scores were about %s squared %s away from the mean of %s %s.", fmt(sqrt(v)), ctx$unit, M, ctx$unit),
             sprintf("Most participants' scores were exactly %s %s above or below the mean of %s %s.", fmt(sqrt(v)), ctx$unit, M, ctx$unit))))
  }
  
  den_txt <- if (VAR_DENOM == "N") "<em>N</em>" else "(<em>N</em> &minus; 1)"
  vc_eqs <- eq_box(
    eq_line("Deviation score = <em>X</em> &minus; <em>M</em>"),
    eq_line("<em>SS</em> = &Sigma;(<em>X</em> &minus; <em>M</em>)&sup2;"),
    eq_note("Square each deviation score, then add up the squared deviations."),
    eq_line(sprintf("<em>SD</em>&sup2; = <em>SS</em> / %s", den_txt)),
    eq_note("The variance is the average squared deviation. Its units are squared (e.g., minutes&sup2;)."),
    eq_line("<em>SD</em> = &radic;<em>SD</em>&sup2;"),
    eq_note("Taking the square root puts the standard deviation back in the original units: roughly how far scores are from the mean, on average.")
  )
  
  vc_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("vc_stem")),
    vc_eqs,
    div(class = "qcard",
        h5("1. Complete the table."),
        uiOutput("vc_table")
    ),
    div(class = "qcard",
        h5("2. Calculate the sum of squares, variance, and standard deviation."),
        div(class = "stat-row",
            numericInput("vc_ss",  "Sum of Squares (SS)",       value = NA, width = "190px"),
            numericInput("vc_var", HTML("Variance (SD&sup2;)"), value = NA, width = "190px"),
            numericInput("vc_sd",  "Standard Deviation (SD)",   value = NA, width = "190px")
        ),
        uiOutput("vc_v2")
    ),
    div(class = "qcard",
        h5("3. Interpret the value of the standard deviation. What is it telling you about how far scores are from the mean?"),
        div(class = "pill-group stacked mc", uiOutput("vc_interp_ui")),
        uiOutput("vc_v3")
    ),
    actionButton("vc_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("vc_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- ""
  
  server <- function(input, output, session) {
    # ---- Variability ----
    vc <- reactiveValues(prob = vc_new_problem(), checked = FALSE)
    observeEvent(input$vc_new, {
      vc$prob <- vc_new_problem(); vc$checked <- FALSE
      for (id in c("vc_ss", "vc_var", "vc_sd")) updateNumericInput(session, id, value = NA)
    })
    observeEvent(input$vc_check, vc$checked <- TRUE)
    
    output$vc_stem <- renderUI({
      p <- vc$prob
      HTML(sprintf("A researcher recruited %d participants and %s. Using the data in the table, calculate the Sum of Squares, Variance, and Standard Deviation (the mean is provided).",
                   vc_n, p$ctx$task))
    })
    
    output$vc_table <- renderUI({
      p <- vc$prob
      cell_row <- function(lab, pre) tags$tr(tags$td(class = "lbl", HTML(lab)), lapply(seq_len(vc_n), function(i) tags$td(
        numericInput(paste0(pre, i), NULL, value = NA), uiOutput(paste0(pre, "_fb", i), inline = TRUE))))
      tags$table(class = "vc-table",
                 tags$thead(tags$tr(tags$th(HTML(sprintf("<em>M</em> = %s", p$M))), lapply(LETTERS[seq_len(vc_n)], tags$th))),
                 tags$tbody(
                   tags$tr(tags$td(class = "lbl", HTML("<em>X</em>")), lapply(p$x, function(v) tags$td(paste(v, p$ctx$unit)))),
                   cell_row("<em>X</em> &minus; <em>M</em>", "vc_dev"),
                   cell_row("(<em>X</em> &minus; <em>M</em>)&sup2;", "vc_sq")
                 ))
    })
    
    for (i in seq_len(vc_n)) local({
      ii <- i
      output[[paste0("vc_dev_fb", ii)]] <- renderUI({ req(vc$checked); mark(num_ok(input[[paste0("vc_dev", ii)]], vc$prob$dev[ii], 1e-6)) })
      output[[paste0("vc_sq_fb", ii)]]  <- renderUI({ req(vc$checked); mark(num_ok(input[[paste0("vc_sq", ii)]], vc$prob$sq[ii], 1e-6)) })
    })
    
    output$vc_v2 <- renderUI({
      req(vc$checked)
      p <- vc$prob; u <- p$ctx$unit
      tagList(
        div(class = "clt-marks",
            key_mark("SS", num_ok(input$vc_ss, p$ss, 1e-6), p$ss),
            key_mark("Variance", num_ok(input$vc_var, p$var, 0.011), fmt(p$var)),
            key_mark("SD", num_ok(input$vc_sd, p$sd, 0.011), fmt(p$sd))),
        div(class = "clt-note", HTML(sprintf(
          "<em>SS</em> = %s = %s %s&sup2;. &nbsp; <em>SD</em>&sup2; = %s / %s = %s %s&sup2;. &nbsp; <em>SD</em> = &radic;%s = %s %s.",
          paste(p$sq, collapse = " + "), p$ss, u, p$ss, p$den, fmt(p$var), u, fmt(p$var), fmt(p$sd), u)))
      )
    })
    
    output$vc_interp_ui <- renderUI(mc_radio("vc_interp", vc$prob$interp))
    output$vc_v3 <- renderUI({
      req(vc$checked)
      key <- vc$prob$interp
      ok  <- identical(input$vc_interp, as.character(key$correct))
      verdict(ok, if (!ok) paste("Correct answer:", key$text[key$correct]) else
        "The SD is in the original units and describes the typical distance of scores from the mean.")
    })
  }
  
  list(ui = vc_ui, css = css, server = server)
})
