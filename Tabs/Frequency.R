# =====================================================================
# Frequency table and histogram
# =====================================================================
fq_app <- local({
  purple <- "#582C83"   # histogram bar color before checking
  
  # ---- Frequency table + histogram -------------------------------------
  fq_n <- 20
  fq_new_problem <- function() {
    repeat {
      ctr <- sample(4:15, 1); s <- runif(1, 1.5, 3.2)
      x <- round(rnorm(fq_n, ctr, s) + if (runif(1) < .4) sample(c(-1, 1), 1) * rexp(fq_n, .6) else 0)
      x <- pmin(pmax(x, 1), 20)
      if (diff(range(x)) >= 5 && diff(range(x)) <= 13) break
    }
    vals <- min(x):max(x)
    f <- as.vector(table(factor(x, levels = vals)))
    list(x = x, vals = vals, f = f, prop = f / fq_n, pct = 100 * f / fq_n)
  }
  
  fq_ui <- tagList(
    br(),
    div(class = "stem", HTML(sprintf(
      "A researcher collects data from %d participants who completed a measure with scores ranging from 1-20. Using the data in the table below, create a frequency table (including proportion and percent) and a histogram.", fq_n)),
      uiOutput("fq_data")),
    div(class = "fq-split",
        div(class = "qcard fq-left",
            h5("1. Complete the frequency table."),
            uiOutput("fq_table"),
            uiOutput("fq_v1")),
        div(class = "qcard fq-right",
            h5("2. Create a histogram."),
            p(class = "hint", "Click above a score to set the height of its bar. Click at 0 to remove a bar."),
            plotOutput("fq_hist", click = "fq_click", height = "380px"),
            actionButton("fq_clear", "Clear bars", class = "btn-light round-btn"),
            uiOutput("fq_v2"))),
    actionButton("fq_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("fq_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .data-grid { border-collapse: collapse; margin-top: 10px; background: #fff; }
    .data-grid td { border: 1px solid #e3dccf; padding: 5px 16px; text-align: center; font-size: 1.05em; }
    .hint { color: #555; font-size: 0.95em; margin-bottom: 6px; }
    .fq-split { display: flex; flex-wrap: wrap; gap: 18px; align-items: flex-start; }
    .fq-split > .qcard { margin-bottom: 18px; }
    .fq-left  { flex: 0 0 auto; }
    .fq-right { flex: 1 1 0; min-width: 380px; position: sticky; top: 12px; }
    .fq-table td { padding: 2px 8px; }
    .fq-table input { height: 32px; padding: 2px 8px; }
    .fq-table input { width: 90px !important; }
  ", ".app-fq")
  
  server <- function(input, output, session) {
    # ---- Frequency ----
    fq <- reactiveValues(prob = fq_new_problem(), checked = FALSE, h = NULL)
    observe({ if (is.null(fq$h)) fq$h <- rep(0, length(isolate(fq$prob$vals))) })
    observeEvent(input$fq_new, { fq$prob <- fq_new_problem(); fq$checked <- FALSE; fq$h <- rep(0, length(fq$prob$vals)) })
    observeEvent(input$fq_clear, fq$h <- rep(0, length(fq$prob$vals)))
    observeEvent(input$fq_check, fq$checked <- TRUE)
    observeEvent(input$fq_click, {
      v <- fq$prob$vals; i <- match(round(input$fq_click$x), v)
      if (!is.na(i)) { h <- fq$h; h[i] <- max(0, round(input$fq_click$y)); fq$h <- h }
    })
    
    output$fq_data <- renderUI({
      x <- fq$prob$x
      tags$table(class = "data-grid", tags$tbody(lapply(split(x, rep(1:2, each = 10)), function(r) tags$tr(lapply(r, tags$td)))))
    })
    
    output$fq_table <- renderUI({
      v <- fq$prob$vals
      tags$table(class = "vc-table fq-table",
                 tags$thead(tags$tr(tags$th("Score"), tags$th("Frequency"), tags$th("Proportion"), tags$th("Percent"))),
                 tags$tbody(
                   lapply(seq_along(v), function(i) tags$tr(
                     tags$td(class = "lbl", v[i]),
                     tags$td(numericInput(paste0("fq_f", i), NULL, value = NA), uiOutput(paste0("fq_ff", i), inline = TRUE)),
                     tags$td(numericInput(paste0("fq_p", i), NULL, value = NA, step = 0.01), uiOutput(paste0("fq_pf", i), inline = TRUE)),
                     tags$td(numericInput(paste0("fq_c", i), NULL, value = NA, step = 1), uiOutput(paste0("fq_cf", i), inline = TRUE)))),
                   tags$tr(tags$td(class = "lbl", "Total"), tags$td(fq_n), tags$td("1.00"), tags$td("100%"))))
    })
    
    # Feedback marks for up to 20 rows (one per possible score)
    for (i in 1:20) local({
      ii <- i
      output[[paste0("fq_ff", ii)]] <- renderUI({ req(fq$checked, ii <= length(fq$prob$f)); mark(num_ok(input[[paste0("fq_f", ii)]], fq$prob$f[ii], 1e-6)) })
      output[[paste0("fq_pf", ii)]] <- renderUI({ req(fq$checked, ii <= length(fq$prob$f)); mark(num_ok(input[[paste0("fq_p", ii)]], fq$prob$prop[ii], 0.006)) })
      output[[paste0("fq_cf", ii)]] <- renderUI({ req(fq$checked, ii <= length(fq$prob$f)); mark(num_ok(input[[paste0("fq_c", ii)]], fq$prob$pct[ii], 0.06)) })
    })
    
    output$fq_v1 <- renderUI({
      req(fq$checked)
      p <- fq$prob; k <- seq_along(p$vals)
      nf <- sum(vapply(k, function(i) num_ok(input[[paste0("fq_f", i)]], p$f[i], 1e-6), logical(1)))
      np <- sum(vapply(k, function(i) num_ok(input[[paste0("fq_p", i)]], p$prop[i], 0.006), logical(1)))
      nc <- sum(vapply(k, function(i) num_ok(input[[paste0("fq_c", i)]], p$pct[i], 0.06), logical(1)))
      verdict(nf == length(k) && np == length(k) && nc == length(k),
              sprintf("%d of %d frequencies, %d of %d proportions, and %d of %d percents correct. Count how many times each score appears (include scores with a frequency of 0 between the lowest and highest score). Proportion = frequency / %d; percent = proportion &times; 100. The frequencies should add up to %d, the proportions to 1, and the percents to 100.",
                      nf, length(k), np, length(k), nc, length(k), fq_n, fq_n))
    })
    
    output$fq_hist <- renderPlot({
      p <- fq$prob; h <- fq$h; req(length(h) == length(p$vals))
      d <- data.frame(v = p$vals, h = h, f = p$f)
      ymax <- max(8, max(p$f) + 3, max(h) + 1)
      fill <- if (fq$checked) ifelse(d$h == d$f, ok_col, bad_col) else purple
      g <- ggplot(d, aes(v, h)) +
        geom_col(width = 1, fill = fill, alpha = 0.55, colour = "white")
      if (fq$checked) g <- g + geom_col(aes(y = f), width = 1, fill = NA, colour = "#333333", linetype = "dashed", linewidth = 0.7)
      g + scale_x_continuous(breaks = p$vals, limits = range(p$vals) + c(-0.6, 0.6), expand = c(0, 0)) +
        scale_y_continuous(breaks = 0:ymax, limits = c(0, ymax), expand = c(0, 0)) +
        labs(x = "Score", y = "Frequency") +
        theme_minimal(base_size = 14) +
        theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
              axis.text = element_text(size = 14), axis.title = element_text(size = 15))
    })
    
    output$fq_v2 <- renderUI({
      req(fq$checked)
      p <- fq$prob; nb <- sum(fq$h == p$f)
      verdict(nb == length(p$f), sprintf("%d of %d bars correct. Dashed outlines show the correct histogram: one bar per score, bar height = frequency, bars touching, and a gap (height 0) for any score with no one at it.",
                                         nb, length(p$f)))
    })
  }
  
  list(ui = fq_ui, css = css, server = server)
})
