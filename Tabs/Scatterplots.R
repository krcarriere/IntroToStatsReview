# =====================================================================
# Scatterplot shapes
# =====================================================================
sc_app <- local({
  # ---- Scatterplot shapes -------------------------------------------------
  sc_types <- c(none = "No relationship", pos = "Positive linear", neg = "Negative linear", curv = "Curvilinear")
  sc_new_problem <- function() {
    types <- sample(c(names(sc_types), sample(names(sc_types), 2)))
    d <- do.call(rbind, lapply(seq_along(types), function(i) {
      n  <- sample(70:110, 1)
      xr <- sample(list(c(0, 6), c(-20, 20), c(0, 120), c(0, 50), c(0, 14)), 1)[[1]]
      x  <- runif(n, xr[1], xr[2]); z <- (x - mean(xr)) / (diff(xr) / 2)       # z in [-1, 1]
      y  <- switch(types[i],
                   none = rnorm(n),
                   pos  = { r <- runif(1, .65, .95); r * z / sd(z) + sqrt(1 - r^2) * rnorm(n) },
                   neg  = { r <- runif(1, .65, .95); -r * z / sd(z) + sqrt(1 - r^2) * rnorm(n) },
                   curv = switch(sample(c("u", "n", "s"), 1),
                                 u = 3 * z^2 + rnorm(n, 0, .45), n = -3 * z^2 + rnorm(n, 0, .45),
                                 s = 2 * sin(pi * z * 1.2) + rnorm(n, 0, .5)))
      y <- y * runif(1, .8, 2) + sample(c(0, 2, 5, 10, -5), 1)
      data.frame(plot = paste("Plot", i), x = x, y = y)
    }))
    d$plot <- factor(d$plot, levels = paste("Plot", seq_along(types)))
    list(types = types, d = d)
  }
  
  sc_ui <- tagList(
    br(),
    div(class = "stem", "For each scatterplot below, what shape/form of relationship is depicted? Note: some options may be used multiple times."),
    div(class = "qcard", plotOutput("sc_plot", height = "520px")),
    div(class = "qcard", uiOutput("sc_questions")),
    actionButton("sc_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("sc_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .sc-row { display: flex; align-items: center; gap: 14px; margin-bottom: 8px; flex-wrap: wrap; }
    .sc-row .sc-lab { min-width: 60px; font-weight: bold; color: #582C83; }
    .sc-row .pill-group { flex: 1; }
  ", ".app-sc")
  
  server <- function(input, output, session) {
    # ---- Scatterplots ----
    sc <- reactiveValues(prob = sc_new_problem(), checked = FALSE)
    observeEvent(input$sc_new, { sc$prob <- sc_new_problem(); sc$checked <- FALSE })
    observeEvent(input$sc_check, sc$checked <- TRUE)
    output$sc_plot <- renderPlot({
      ggplot(sc$prob$d, aes(x, y)) + geom_point(size = 1.8, alpha = .8) +
        facet_wrap(~plot, ncol = 3, scales = "free") + labs(x = NULL, y = NULL) +
        theme_bw(base_size = 14) + theme(strip.text = element_text(face = "bold", size = 14), panel.grid.minor = element_blank())
    })
    output$sc_questions <- renderUI({
      tps <- sc$prob$types
      tagList(lapply(seq_along(tps), function(i) div(class = "sc-row",
                                                     span(class = "sc-lab", paste("Plot", i)), pill_radio(paste0("sc_q", i), setNames(names(sc_types), sc_types)),
                                                     uiOutput(paste0("sc_v", i), inline = TRUE))))
    })
    for (i in 1:6) local({
      ii <- i
      output[[paste0("sc_v", ii)]] <- renderUI({
        req(sc$checked, ii <= length(sc$prob$types))
        k <- sc$prob$types[ii]; key_mark("", identical(input[[paste0("sc_q", ii)]], k), sc_types[[k]])
      })
    })
  }
  
  list(ui = sc_ui, css = css, server = server)
})
