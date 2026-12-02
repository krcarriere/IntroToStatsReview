# =====================================================================
# Central tendency (mean, median, mode)
# =====================================================================
ct_app <- local({
  # ---- Central tendency ------------------------------------------------
  ct_mode <- function(x) { t <- table(x); as.numeric(names(t)[t == max(t)]) }
  ct_new_problem <- function() {
    repeat {
      ctr <- sample(20:75, 1)
      x <- ctr + sample(-5:5, 9, replace = TRUE, prob = dnorm(-5:5, 0, 2.2))
      if (length(ct_mode(x)) == 1 && max(table(x)) >= 2) break
    }
    up  <- runif(1) < .5
    thr <- if (up) max(x) + sample(5:10, 1) else min(x) - sample(5:10, 1)
    new <- if (up) thr + sample(1:12, 2) else thr - sample(1:12, 2)
    lo  <- 5 * floor((min(x, thr, new) - 3) / 5); hi <- 5 * ceiling((max(x, thr, new) + 3) / 5)
    x2  <- c(x, new)
    dir <- if (up) c(big = "Increases a lot", small = "Increases slightly or stays the same", none = "Stays the same", wrong = "Decreases")
    else    c(big = "Decreases a lot", small = "Decreases slightly or stays the same", none = "Stays the same", wrong = "Increases")
    list(x = x, up = up, thr = thr, new = new, lo = lo, hi = hi, dir = dir,
         mean = mean(x), median = median(x), mode = ct_mode(x),
         mean2 = mean(x2), median2 = median(x2), mode2 = ct_mode(x2),
         key = list(mean = "big", median = c("small", if (median(x2) == median(x)) "none"), mode = "none"))
  }
  
  ct_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("ct_stem")),
    div(class = "qcard",
        h5("Part 1: Calculate/identify the mean, median, and mode for this data."),
        div(class = "stat-row",
            numericInput("ct_mean",   "Mean",   value = NA, width = "160px"),
            numericInput("ct_median", "Median", value = NA, width = "160px"),
            numericInput("ct_mode",   "Mode",   value = NA, width = "160px")),
        uiOutput("ct_v1")),
    div(class = "qcard",
        uiOutput("ct_part2_title"),
        p(class = "hint", "You don't need to recalculate anything. Think about how each measure responds to extreme scores."),
        uiOutput("ct_part2"),
        uiOutput("ct_v2")),
    actionButton("ct_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("ct_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .data-grid { border-collapse: collapse; margin-top: 10px; background: #fff; }
    .data-grid td { border: 1px solid #e3dccf; padding: 5px 16px; text-align: center; font-size: 1.05em; }
    .hint { color: #555; font-size: 0.95em; margin-bottom: 6px; }
    .ct-row { display: flex; align-items: center; gap: 14px; margin-bottom: 10px; flex-wrap: wrap; }
    .ct-row .ct-lab { min-width: 70px; font-weight: bold; color: #582C83; }
    .ct-row .pill-group { flex: 1; }
  ", ".app-ct")
  
  server <- function(input, output, session) {
    # ---- Central tendency ----
    ct <- reactiveValues(prob = ct_new_problem(), checked = FALSE)
    observeEvent(input$ct_new, {
      ct$prob <- ct_new_problem(); ct$checked <- FALSE
      for (id in c("ct_mean", "ct_median", "ct_mode")) updateNumericInput(session, id, value = NA)
    })
    observeEvent(input$ct_check, ct$checked <- TRUE)
    
    output$ct_stem <- renderUI({
      p <- ct$prob
      tagList(HTML(sprintf("A researcher is interested in the scores of a group of students on a self-esteem scale that ranges from %d-%d. They collect the following set of data from students:", p$lo, p$hi)),
              tags$table(class = "data-grid", tags$tbody(tags$tr(lapply(p$x, tags$td)))))
    })
    
    output$ct_v1 <- renderUI({
      req(ct$checked)
      p <- ct$prob
      tagList(
        div(class = "clt-marks",
            key_mark("Mean", num_ok(input$ct_mean, p$mean, 0.011), fmt(p$mean)),
            key_mark("Median", num_ok(input$ct_median, p$median, 1e-6), format(p$median)),
            key_mark("Mode", num_ok(input$ct_mode, p$mode, 1e-6), format(p$mode))),
        div(class = "clt-note", HTML(sprintf(
          "Sorted: %s.<br>Mean = %d / 9 = %s. Median = the middle (5th) score = %s. Mode = the most common score = %s (appears %d times).",
          paste(sort(p$x), collapse = ", "), sum(p$x), fmt(p$mean), format(p$median), format(p$mode), max(table(p$x))))))
    })
    
    output$ct_part2_title <- renderUI({
      p <- ct$prob
      h5(sprintf("Part 2: If they recruit two more participants with different scores %s than %d, how would each measure of central tendency change?",
                 if (p$up) "greater" else "less", p$thr))
    })
    
    output$ct_part2 <- renderUI({
      d <- ct$prob$dir
      tagList(lapply(c(mean = "Mean", median = "Median", mode = "Mode"), function(lab) {
        id <- paste0("ct_q_", tolower(lab))
        div(class = "ct-row", span(class = "ct-lab", lab), pill_radio(id, setNames(names(d), unname(d))))
      }))
    })
    
    output$ct_v2 <- renderUI({
      req(ct$checked)
      p <- ct$prob; k <- p$key
      ok <- c(mean = isTRUE(input$ct_q_mean %in% k$mean), median = isTRUE(input$ct_q_median %in% k$median),
              mode = isTRUE(input$ct_q_mode %in% k$mode))
      tagList(
        div(class = "clt-marks",
            key_mark("Mean", ok[["mean"]], p$dir[["big"]]),
            key_mark("Median", ok[["median"]], p$dir[["small"]]),
            key_mark("Mode", ok[["mode"]], p$dir[["none"]])),
        div(class = "clt-note", HTML(sprintf(
          "The mean uses every score's value, so extreme scores pull it toward them. The median only depends on the middle position, so it shifts by at most one score. The two new scores are different from each other and appear only once, so the mode does not change.<br>
           <strong>Example:</strong> adding %s and %s: mean %s &rarr; %s, median %s &rarr; %s, mode %s &rarr; %s.",
          p$new[1], p$new[2], fmt(p$mean), fmt(p$mean2), format(p$median), format(p$median2), format(p$mode), format(p$mode2)))))
    })
  }
  
  list(ui = ct_ui, css = css, server = server)
})
