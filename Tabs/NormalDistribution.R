# =====================================================================
# Normal distribution skill check (percent <-> z-score)
# =====================================================================
nd_app <- local({
  # ==== Normal Distribution Skill Check =========================================
  
  nd_new_problem <- function(type_choice) {
    type <- if (type_choice == "both") sample(c("pct", "z"), 1) else type_choice
    
    if (type == "pct") {
      z   <- round(runif(1, -2.99, 2.99), 2)
      dir <- sample(c("higher", "lower"), 1)
      key <- if (dir == "higher") pnorm(z, lower.tail = FALSE) * 100 else pnorm(z) * 100
      list(
        type = "pct", z = z, dir = dir, key = key,
        text = sprintf(
          "What percentage will be selected if you prioritize observations whose z-score is %.2f or %s?",
          z, dir
        )
      )
    } else {
      p     <- sample(c(1, 2.5, 5, 10, 20, 25, 1:49), 1)
      dir   <- sample(c("bottom", "top"), 1)
      exact <- if (dir == "bottom") qnorm(p / 100) else qnorm(1 - p / 100)
      list(
        type = "z", p = p, dir = dir, exact = exact, key = round_out(exact),
        text = sprintf(
          "What z-score can you use to exclude the %s %s%% of observations?",
          dir, format(p)
        )
      )
    }
  }
  
  nd_is_correct <- function(prob, ans) {
    if (is.na(ans)) return(FALSE)
    if (prob$type == "pct") abs(ans - prob$key) <= 0.015
    else abs(ans - prob$key) < 0.005
  }
  
  nd_plot_curve <- function(prob, ans, correct) {
    d <- curve_df()
    
    if (prob$type == "pct") {
      side    <- if (prob$dir == "higher") "right" else "left"
      cut_key <- prob$z
      cut_ans <- if (is.na(ans)) NA else {
        a <- min(max(ans, 0.001), 99.999) / 100
        if (side == "right") qnorm(1 - a) else qnorm(a)
      }
    } else {
      side    <- if (prob$dir == "bottom") "left" else "right"
      cut_key <- prob$key
      cut_ans <- ans
    }
    if (!is.na(cut_ans)) cut_ans <- min(max(cut_ans, -4), 4)
    
    region  <- function(cut) if (side == "right") d[d$x >= cut, ] else d[d$x <= cut, ]
    ans_col <- if (correct) ok_col else bad_col
    
    g <- ggplot(d, aes(x, y)) +
      geom_area(data = region(cut_key), fill = "#582C83", alpha = 0.18) +
      geom_line(linewidth = 0.8) +
      geom_vline(xintercept = cut_key, colour = "#582C83", linewidth = 1) +
      annotate("label", x = lab_x(cut_key), y = 0.43,
               label = sprintf("Correct: z = %.2f", cut_key),
               colour = "#582C83", size = 4)
    
    if (!is.na(cut_ans)) {
      g <- g +
        geom_area(data = region(cut_ans), fill = NA, colour = ans_col,
                  linetype = "dashed", linewidth = 0.6) +
        geom_vline(xintercept = cut_ans, colour = ans_col,
                   linetype = "dashed", linewidth = 1) +
        annotate("label", x = lab_x(cut_ans), y = 0.37,
                 label = sprintf("Your answer: z = %.2f", cut_ans),
                 colour = ans_col, size = 4)
    }
    curve_theme(g, ymax = 0.45)
  }
  
  ui <- tagList(
      br(),
      sidebarLayout(
        sidebarPanel(
          div(class = "pill-group stacked",
              radioButtons("nd_type", "Problem type",
                           c("Both" = "both",
                             "Percent from a z-score" = "pct",
                             "z-score from a percent" = "z"))
          ),
          br(),
          actionButton("nd_new", "New problem", class = "btn-primary round-btn full-btn"),
          hr(),
          helpText("Enter percentages as percents (e.g., 6.68, not .0668)."),
          helpText("For z-scores, use Table A-1: pick the more extreme of the two",
                   "neighboring values (e.g., .674 rounds to .68).")
        ),
        mainPanel(
          div(class = "question", textOutput("nd_question")),
          fluidRow(
            column(5, numericInput("nd_ans", NULL, value = NA, step = 0.01)),
            column(3, actionButton("nd_check", "Check answer", class = "btn-secondary round-btn"))
          ),
          uiOutput("nd_verdict"),
          plotOutput("nd_plot", height = "380px")
        )
      )
  )
  
  css <- scope_css("
    .well { background: #fff; border: 1px solid #e3dccf; border-radius: 10px; }
    .full-btn  { width: 100%; }
    .question { font-size: 1.25em; margin: 5px 0 15px; }
    .verdict.big { font-size: 1.4em; }
    .verdict.big .detail { font-size: 0.75em; }
  ", ".app-nd")
  
  server <- function(input, output, session) {
    # ---- Normal Distribution ----
    nd <- reactiveValues(prob = nd_new_problem("both"), checked = FALSE)
    
    nd_reset <- function() {
      nd$prob    <- nd_new_problem(input$nd_type)
      nd$checked <- FALSE
      updateNumericInput(session, "nd_ans", value = NA)
    }
    observeEvent(input$nd_new, nd_reset())
    observeEvent(input$nd_type, nd_reset(), ignoreInit = TRUE)
    observeEvent(input$nd_check, nd$checked <- TRUE)
    
    output$nd_question <- renderText(nd$prob$text)
    
    output$nd_verdict <- renderUI({
      req(nd$checked)
      p  <- nd$prob
      ok <- nd_is_correct(p, input$nd_ans)
      key_txt <- if (p$type == "pct") {
        sprintf("Correct answer: %.3f%%", p$key)
      } else {
        sprintf("Correct answer: %.2f (exact value %.4f)", p$key, p$exact)
      }
      tagAppendAttributes(verdict(ok, key_txt), class = "big")
    })
    
    output$nd_plot <- renderPlot({
      req(nd$checked)
      nd_plot_curve(nd$prob, input$nd_ans, nd_is_correct(nd$prob, input$nd_ans))
    })
  }
  
  list(ui = ui, css = css, server = server)
})
