# =====================================================================
# 1. Guess the Median / Mean / Mode
# =====================================================================
dist_app <- local({
  # ---- tunable grading tolerances (as a fraction of the data's range) ----
  ORDERING_TOLERANCE_FRAC <- 0.03   # how close mean/median can be and still count as "symmetric"
  MODE_TOLERANCE_FRAC     <- 0.15   # how far off the mode click can be and still count as correct
  
  # ---- helper functions ----
  
  generate_distribution <- function() {
    skew_type <- sample(c("negative", "positive", "symmetric"), 1)
    n <- 2000
    
    if (skew_type == "positive") {
      # long right tail -> mean pulled above (right of) median
      raw <- rbeta(n, 1.5, 9)
    } else if (skew_type == "negative") {
      # long left tail -> mean pulled below (left of) median
      raw <- 1 - rbeta(n, 1.5, 9)
    } else {
      raw <- rnorm(n, mean = 0.5, sd = 0.12)
      raw <- pmin(pmax(raw, 0), 1)
    }
    
    list(x = raw * 100, skew_type = skew_type)
  }
  
  get_mode_location <- function(x, bins = 30) {
    h <- hist(x, breaks = bins, plot = FALSE)
    h$mids[which.max(h$counts)]
  }
  
  classify_relationship <- function(mean_val, median_val, tolerance) {
    diff <- mean_val - median_val
    if (abs(diff) <= tolerance) {
      "symmetric"
    } else if (diff > 0) {
      "positive"
    } else {
      "negative"
    }
  }
  
  ui <- sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Instructions"),
      p("Estimate where the ", strong("median"), ", ", strong("mean"), ", and ",
        strong("mode"), " are. Pick a marker below, then click on the graph ",
        "to place it. Click again to move it."),
      
      radioButtons(
        "gd_marker", "Marker to place:",
        choices = c("Median" = "median", "Mean" = "mean", "Mode" = "mode"),
        selected = "median"
      ),
      
      tags$div(
        tags$span(class = "legend-dot", style = "background-color:#1f78b4;"), "Median", tags$br(),
        tags$span(class = "legend-dot", style = "background-color:#e31a1c;"), "Mean", tags$br(),
        tags$span(class = "legend-dot", style = "background-color:#33a02c;"), "Mode"
      ),
      
      hr(),
      selectInput(
        "gd_skew", "This distribution is:",
        choices = c(
          "-- select one --" = "",
          "Negatively skewed" = "negative",
          "Positively skewed" = "positive",
          "Symmetric" = "symmetric"
        )
      ),
      
      hr(),
      actionButton("gd_check", "Check My Answer", class = "btn-primary"),
      actionButton("gd_new", "Generate New Distribution", class = "btn-default"),
      
      uiOutput("gd_feedback")
    ),
    
    mainPanel(
      width = 8,
      plotOutput("gd_plot", click = "gd_click", height = "500px")
    )
  )
  
  css <- scope_css("
  body { font-family: 'Helvetica Neue', Arial, sans-serif; }
  .well { background-color: #f7f7f9; }
  h2 { margin-top: 0; }
  .feedback-box { padding: 12px 14px; border-radius: 6px; margin-top: 10px; }
  .feedback-correct { background-color: #e6f4ea; border: 1px solid #34a853; }
  .feedback-incorrect { background-color: #fce8e6; border: 1px solid #ea4335; }
  .legend-dot { display:inline-block; width:12px; height:12px; border-radius:50%; margin-right:6px; }
  ", ".app-dist")
  
  server <- function(input, output, session) {
    
    state <- reactiveValues(
      x = NULL, skew_type = NULL,
      median_click = NULL, mean_click = NULL, mode_click = NULL,
      checked = FALSE, result = NULL
    )
    
    new_round <- function() {
      d <- generate_distribution()
      state$x <- d$x
      state$skew_type <- d$skew_type
      state$median_click <- NULL
      state$mean_click <- NULL
      state$mode_click <- NULL
      state$checked <- FALSE
      state$result <- NULL
      updateRadioButtons(session, "gd_marker", selected = "median")
      updateSelectInput(session, "gd_skew", selected = "")
    }
    
    new_round()  # first distribution on app load
    
    observeEvent(input$gd_new, new_round())
    
    observeEvent(input$gd_click, {
      if (state$checked) return(NULL)
      x_click <- input$gd_click$x
      if (is.null(x_click)) return(NULL)
      
      switch(input$gd_marker,
             "median" = state$median_click <- x_click,
             "mean"   = state$mean_click   <- x_click,
             "mode"   = state$mode_click   <- x_click
      )
    })
    
    observeEvent(input$gd_check, {
      req(state$x)
      if (is.null(state$median_click) || is.null(state$mean_click) || is.null(state$mode_click)) {
        state$result <- list(error = "Place all three markers (median, mean, mode) before checking.")
        return(NULL)
      }
      if (is.null(input$gd_skew) || input$gd_skew == "") {
        state$result <- list(error = "Pick negatively skewed, positively skewed, or symmetric before checking.")
        return(NULL)
      }
      
      x <- state$x
      actual_mean   <- mean(x)
      actual_median <- median(x)
      actual_mode   <- get_mode_location(x)
      range_x       <- diff(range(x))
      
      ordering_tol <- ORDERING_TOLERANCE_FRAC * range_x
      mode_tol     <- MODE_TOLERANCE_FRAC * range_x
      
      true_relationship <- classify_relationship(actual_mean, actual_median, ordering_tol)
      user_relationship  <- classify_relationship(state$mean_click, state$median_click, ordering_tol)
      
      state$result <- list(
        error = NULL,
        true_relationship = true_relationship,
        user_relationship = user_relationship,
        relationship_correct = (user_relationship == true_relationship),
        mode_correct = abs(state$mode_click - actual_mode) <= mode_tol,
        skew_guess = input$gd_skew,
        skew_guess_correct = (input$gd_skew == true_relationship),
        actual_mean = actual_mean,
        actual_median = actual_median,
        actual_mode = actual_mode
      )
      state$checked <- TRUE
    })
    
    output$gd_plot <- renderPlot({
      req(state$x)
      df <- data.frame(x = state$x)
      
      p <- ggplot(df, aes(x = x)) +
        geom_histogram(bins = 30, fill = "#a6cee3", color = "white") +
        theme_minimal(base_size = 14) +
        labs(x = "Value", y = "Frequency", title = "Estimate the median, mean, and mode") +
        theme(plot.title = element_text(face = "bold"))
      
      if (!is.null(state$median_click))
        p <- p + geom_vline(xintercept = state$median_click, color = "#1f78b4", linewidth = 1.1)
      if (!is.null(state$mean_click))
        p <- p + geom_vline(xintercept = state$mean_click, color = "#e31a1c", linewidth = 1.1)
      if (!is.null(state$mode_click))
        p <- p + geom_vline(xintercept = state$mode_click, color = "#33a02c", linewidth = 1.1)
      
      if (state$checked && is.null(state$result$error)) {
        p <- p +
          geom_vline(xintercept = state$result$actual_median, color = "#1f78b4", linewidth = 1.1, linetype = "dashed") +
          geom_vline(xintercept = state$result$actual_mean, color = "#e31a1c", linewidth = 1.1, linetype = "dashed") +
          geom_vline(xintercept = state$result$actual_mode, color = "#33a02c", linewidth = 1.1, linetype = "dashed")
      }
      
      p
    })
    
    output$gd_feedback <- renderUI({
      res <- state$result
      if (is.null(res)) return(NULL)
      
      if (!is.null(res$error)) {
        return(tags$div(class = "feedback-box feedback-incorrect", res$error))
      }
      
      def_text <- tags$div(
        tags$p(strong("Median"), ": the middle value when the data are sorted — half the values fall above it, half below."),
        tags$p(strong("Mean"), ": the arithmetic average of all values, pulled toward extreme values (outliers/long tails)."),
        tags$p(strong("Mode"), ": the value (or bin) that occurs most often — the tallest bar/peak of the distribution.")
      )
      
      explain_text <- switch(res$true_relationship,
                             "negative" = "This distribution is negatively skewed: a long tail toward lower values pulls the mean below (left of) the median.",
                             "positive" = "This distribution is positively skewed: a long tail toward higher values pulls the mean above (right of) the median.",
                             "symmetric" = "This distribution is roughly symmetric: the mean and median sit at about the same location."
      )
      
      rel_box_class   <- if (res$relationship_correct) "feedback-box feedback-correct" else "feedback-box feedback-incorrect"
      mode_box_class  <- if (res$mode_correct) "feedback-box feedback-correct" else "feedback-box feedback-incorrect"
      skew_box_class  <- if (res$skew_guess_correct) "feedback-box feedback-correct" else "feedback-box feedback-incorrect"
      
      skew_label <- function(s) switch(s, "negative" = "negatively skewed", "positive" = "positively skewed", "symmetric" = "symmetric")
      
      skew_msg <- if (res$skew_guess_correct) {
        paste0("Correct — this distribution is ", skew_label(res$true_relationship), ".")
      } else {
        paste0("Not quite — you said ", skew_label(res$skew_guess), ", but this distribution is ",
               skew_label(res$true_relationship), ".")
      }
      
      rel_msg <- if (res$relationship_correct) {
        "Nice work — your mean/median placement matches the correct relationship for this shape."
      } else {
        paste0("Not quite. Your placement implies a ", res$user_relationship,
               " relationship, but this distribution is actually ", res$true_relationship, ".")
      }
      
      mode_msg <- if (res$mode_correct) {
        "Your mode estimate is close enough to the peak of the distribution."
      } else {
        "Your mode estimate is too far from the tallest bar — the mode should sit right at the peak."
      }
      
      tagList(
        def_text,
        hr(),
        tags$div(class = skew_box_class, tags$strong("Shape: "), skew_msg),
        tags$div(class = rel_box_class, tags$strong("Mean vs. Median: "), rel_msg),
        tags$div(class = mode_box_class, tags$strong("Mode: "), mode_msg),
        hr(),
        tags$p(explain_text),
        tags$p(em("Dashed lines show the actual median (blue), mean (red), and mode (green)."))
      )
    })
  }
  
  list(ui = ui, css = css, server = server)
})
