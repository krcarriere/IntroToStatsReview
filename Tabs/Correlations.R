# =====================================================================
# Correlation matrix (jamovi output)
# =====================================================================
cr_app <- local({
  # ---- Correlation matrix -------------------------------------------------
  # sign: expected direction for pairs (1-2, 1-3, 2-3)
  cr_contexts <- list(
    list(stem = "A college administrator wants to learn more about the relationship between different feelings students have at the beginning of the semester. Specifically, they want to know about relationships between students' ratings of happiness, their ratings of stress, and their ratings of loneliness.",
         vars = c("Happy", "Stressed", "Lonely"), lab = c("happiness", "stress", "loneliness"), sign = c(-1, -1, 1)),
    list(stem = "A researcher for a record company wants to know more about whether people's preferences for one artist are related to their preferences for other similar artists. They want to explore the relationship between ratings of The Weeknd, ratings of Drake, and ratings of Kendrick Lamar.",
         vars = c("TheWeeknd", "Drake", "Kendrick"), lab = c("ratings of TheWeeknd", "ratings of Drake", "ratings of Kendrick"), sign = c(1, 1, 1)),
    list(stem = "A researcher for a record company wants to know more about whether people's preferences for one artist are related to their preferences for other similar artists. They want to explore the relationship between ratings of Beyoncé, ratings of Ariana Grande, and ratings of Billie Eilish.",
         vars = c("Beyonce", "Ariana", "Billie"), lab = c("ratings of Beyoncé", "ratings of Ariana", "ratings of Billie"), sign = c(1, 1, 1)),
    list(stem = "An education researcher wants to know more about whether students' opinions about statistics are related to other opinions they have about math and statistics. They want to explore the relationship between students' ratings of statistics anxiety, their ratings of math comfort, and their ratings of math anxiety.",
         vars = c("StatsAnxiety", "MathComfort", "MathAnxiety"), lab = c("statistics anxiety", "math comfort", "math anxiety"), sign = c(-1, 1, -1)),
    list(stem = "A food researcher wants to know more about whether people's preferences for one type of snack are related to their preferences for other similar snacks. They want to explore the relationship between ratings of Starburst, ratings of Skittles, and ratings of M&Ms.",
         vars = c("Starburst", "Skittles", "MMs"), lab = c("ratings of Starburst", "ratings of Skittles", "ratings of M&Ms"), sign = c(1, 1, 1))
  )
  cr_pairs <- list(c(1, 2), c(1, 3), c(2, 3))
  cr_bands <- list(Small = c(.12, .25), Medium = c(.32, .45), Large = c(.53, .75))
  cr_size  <- function(r) { a <- abs(r); if (a >= .5) "Large" else if (a >= .3) "Medium" else "Small" }
  
  cr_new_problem <- function() {
    ctx <- sample(cr_contexts, 1)[[1]]
    repeat {
      sz <- sample(names(cr_bands), 3, replace = TRUE)
      r  <- round(vapply(sz, function(b) runif(1, cr_bands[[b]][1], cr_bands[[b]][2]), numeric(1)), 3)
      r  <- r * ifelse(runif(3) < .85, ctx$sign, -ctx$sign)
      det <- 1 - sum(r^2) + 2 * prod(r)
      top <- sort(abs(r), decreasing = TRUE)
      if (det > .1 && top[1] - top[2] >= .05) break
    }
    N <- sample(30:110, 1) + sample(c(0, 0, 1), 3, replace = TRUE)
    tt <- r * sqrt((N - 2) / (1 - r^2)); p <- 2 * pt(-abs(tt), N - 2)
    list(ctx = ctx, r = r, N = N, p = p, size = vapply(r, cr_size, character(1)),
         strong = which.max(abs(r)))
  }
  
  cr_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("cr_stem")),
    div(class = "qcard jmv-wrap", uiOutput("cr_table")),
    p(class = "hint", HTML("For any significance test, use &alpha; = .05. Effect size cutoffs for <em>r</em>: small = .10, medium = .30, large = .50.")),
    uiOutput("cr_questions"),
    actionButton("cr_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("cr_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- ""
  
  server <- function(input, output, session) {
    # ---- Correlations ----
    cr <- reactiveValues(prob = cr_new_problem(), checked = FALSE)
    observeEvent(input$cr_new, { cr$prob <- cr_new_problem(); cr$checked <- FALSE
    for (id in c("cr_r2", "cr_pct")) updateNumericInput(session, id, value = NA) })
    observeEvent(input$cr_check, cr$checked <- TRUE)
    output$cr_stem <- renderUI(cr$prob$ctx$stem)
    output$cr_table <- renderUI({
      p <- cr$prob; v <- p$ctx$vars
      star <- function(pp) if (pp < .001) "***" else if (pp < .01) "**" else if (pp < .05) "*" else ""
      cell <- function(i, j, what) {
        if (i == j) return("—"); if (j > i) return("")
        k <- which(vapply(cr_pairs, function(pp) all(pp == c(j, i)), logical(1)))
        switch(what, r = paste0(f3(p$r[k]), if (nzchar(star(p$p[k]))) sprintf("<sup>%s</sup>", star(p$p[k])) else ""),
               p = fp3(p$p[k]), N = p$N[k])
      }
      rows <- unlist(lapply(1:3, function(i) lapply(c(r = "Pearson's r", p = "p-value", N = "N"), function(lab) {
        what <- names(which(c(r = "Pearson's r", p = "p-value", N = "N") == lab))
        tags$tr(td(if (what == "r") v[i] else "", TRUE), td(lab, TRUE), lapply(1:3, function(j) td(cell(i, j, what))))
      })), recursive = FALSE)
      tagList(div(class = "jmv-sec", "Correlation Matrix"),
              jtbl("Correlation Matrix", c("", "", v), rows, "<em>Note</em>. * p &lt; .05, ** p &lt; .01, *** p &lt; .001"))
    })
    output$cr_questions <- renderUI({
      p <- cr$prob; lab <- p$ctx$lab
      pair_lab <- vapply(cr_pairs, function(pp) sprintf("%s and %s", lab[pp[1]], lab[pp[2]]), character(1))
      tagList(
        lapply(1:3, function(i) div(class = "qcard",
                                    h5(sprintf("%d. What was the relationship between %s? Was the relationship significant? What was the effect size of this relationship?", i, pair_lab[i])),
                                    div(class = "sub-q", "Direction"), pill_radio(paste0("cr_dir", i), c("Positive", "Negative")),
                                    div(class = "sub-q", "Significant?"), pill_radio(paste0("cr_sig", i), c("Yes", "No")),
                                    div(class = "sub-q", "Effect size"), pill_radio(paste0("cr_size", i), c("Small", "Medium", "Large")),
                                    uiOutput(paste0("cr_v", i)))),
        div(class = "qcard",
            h5("4. Which of these relationships is the strongest? What is the coefficient of determination (R²) for that relationship? What percentage of variability is shared between these two variables?"),
            pill_radio("cr_strong", setNames(as.character(1:3), tools::toTitleCase(pair_lab)), stacked = TRUE),
            div(class = "stat-row",
                numericInput("cr_r2", HTML("<em>R</em>&sup2;"), value = NA, step = 0.01, width = "160px"),
                numericInput("cr_pct", "Percent shared (%)", value = NA, step = 0.1, width = "180px")),
            uiOutput("cr_v4")))
    })
    for (i in 1:3) local({
      ii <- i
      output[[paste0("cr_v", ii)]] <- renderUI({
        req(cr$checked); p <- cr$prob; r <- p$r[ii]
        dir <- if (r > 0) "Positive" else "Negative"; sig <- if (p$p[ii] < .05) "Yes" else "No"
        tagList(
          div(class = "clt-marks",
              key_mark("Direction", identical(input[[paste0("cr_dir", ii)]], dir), dir),
              key_mark("Significant", identical(input[[paste0("cr_sig", ii)]], sig), sig),
              key_mark("Effect size", identical(input[[paste0("cr_size", ii)]], p$size[ii]), p$size[ii])),
          div(class = "clt-note", HTML(sprintf("<em>r</em> = %s, <em>p</em> %s (%s .05), |<em>r</em>| = %s is a %s effect.",
                                               fmt_d(r), ptxt(p$p[ii]), if (p$p[ii] < .05) "less than" else "greater than",
                                               fmt_d(abs(r)), tolower(p$size[ii])))))
      })
    })
    output$cr_v4 <- renderUI({
      req(cr$checked); p <- cr$prob; k <- p$strong; r <- p$r[k]; lab <- p$ctx$lab
      tagList(
        div(class = "clt-marks",
            key_mark("Strongest", identical(input$cr_strong, as.character(k)), sprintf("%s and %s", lab[cr_pairs[[k]][1]], lab[cr_pairs[[k]][2]])),
            key_mark("R²", num_ok(input$cr_r2, r^2, 0.011), fmt_d(r^2)),
            key_mark("Percent", num_ok(input$cr_pct, 100 * r^2, 1.1), paste0(fmt(100 * r^2, 1), "%"))),
        div(class = "clt-note", HTML(sprintf("The strongest relationship has the largest |<em>r</em>| (the sign only shows direction). <em>R</em>&sup2; = (%s)&sup2; = %s, so %s%% of the variability is shared.",
                                             fmt_d(r), fmt_d(r^2), fmt(100 * r^2, 1)))))
    })
  }
  
  list(ui = cr_ui, css = css, server = server)
})
