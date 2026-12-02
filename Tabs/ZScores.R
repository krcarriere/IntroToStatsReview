# =====================================================================
# z-scores: compare performance on two measures that use different scales
# =====================================================================
zs_app <- local({
  # ---- Scenario registry: add one entry to add a scenario ----------------
  # Each measure: sentence (X, M, SD filled in), short name, typical mean and
  # SD ranges, decimals for X / M / SD, and the highest possible score (max).
  zs_contexts <- list(
    list(intro = "A film producer wants to know how well their film performed in the United States and asks you to help them out. The producer knows both the amount of money the film earned at the box office and the film's ratings.",
         who = "the film", scales = "dollars vs. points",
         a = list(name = "Box office earnings", unit = "million dollars",
                  text = "The film earned a total of %s million dollars at the box office. The producer knows that other films this year earned an average of %s million dollars with a standard deviation of %s.",
                  M = c(10, 15), SD = c(70, 90), dec = c(0, 1, 0), max = Inf),
         b = list(name = "Rating", unit = "points",
                  text = "The film earned a rating of %s points. The producer knows that other films this year earned an average rating of %s points with a standard deviation of %s.",
                  M = c(58, 66), SD = c(7, 10), dec = c(0, 0, 1), max = 100)),
    list(intro = "A student took two final exams and wants to know which one they did better on compared to their classmates. The statistics exam was out of 50 points and the history exam was out of 100 points.",
         who = "the student", scales = "a 50-point exam vs. a 100-point exam",
         a = list(name = "Statistics exam", unit = "points",
                  text = "On the statistics exam, the student scored %s points. The class average was %s points with a standard deviation of %s.",
                  M = c(30, 37), SD = c(4, 7), dec = c(0, 1, 1), max = 50),
         b = list(name = "History exam", unit = "points",
                  text = "On the history exam, the student scored %s points. The class average was %s points with a standard deviation of %s.",
                  M = c(68, 80), SD = c(6, 11), dec = c(0, 1, 1), max = 100)),
    list(intro = "A basketball coach wants to know whether their star player stands out more for scoring or for rebounding compared to other players in the league.",
         who = "the player", scales = "points vs. rebounds",
         a = list(name = "Scoring", unit = "points per game",
                  text = "The player averages %s points per game. Other players in the league average %s points per game with a standard deviation of %s.",
                  M = c(10, 14), SD = c(4, 6), dec = c(1, 1, 1), max = Inf),
         b = list(name = "Rebounding", unit = "rebounds per game",
                  text = "The player averages %s rebounds per game. Other players in the league average %s rebounds per game with a standard deviation of %s.",
                  M = c(4, 6), SD = c(1.8, 3), dec = c(1, 1, 1), max = Inf)),
    list(intro = "A restaurant owner wants to know how well their restaurant is doing compared to other restaurants in the city. They know both the restaurant's monthly sales and its online rating.",
         who = "the restaurant", scales = "dollars vs. stars",
         a = list(name = "Monthly sales", unit = "thousand dollars",
                  text = "The restaurant made %s thousand dollars in sales last month. Other restaurants in the city made an average of %s thousand dollars with a standard deviation of %s.",
                  M = c(70, 100), SD = c(20, 35), dec = c(0, 0, 0), max = Inf),
         b = list(name = "Online rating", unit = "stars",
                  text = "The restaurant has an online rating of %s stars. Other restaurants in the city have an average rating of %s stars with a standard deviation of %s.",
                  M = c(3.4, 3.8), SD = c(.4, .6), dec = c(1, 1, 2), max = 5)),
    list(intro = "A musician's manager wants to know how well their latest album did compared to other albums released this year. The manager knows the number of times the album was streamed and its score from music critics.",
         who = "the album", scales = "streams vs. critic points",
         a = list(name = "Streams", unit = "million streams",
                  text = "The album was streamed %s million times. Other albums released this year were streamed an average of %s million times with a standard deviation of %s.",
                  M = c(8, 14), SD = c(15, 25), dec = c(0, 1, 0), max = Inf),
         b = list(name = "Critic score", unit = "points",
                  text = "The album earned a critic score of %s points. Other albums released this year earned an average critic score of %s points with a standard deviation of %s.",
                  M = c(60, 70), SD = c(8, 12), dec = c(0, 0, 1), max = 100))
  )

  rnd <- function(x, d) round(x, d)
  fmt_n <- function(x, d) formatC(x, format = "f", digits = d)

  # One measure: pick M and SD, then a score that lands near the target z
  zs_measure <- function(m, z_target) {
    repeat {
      M  <- rnd(runif(1, m$M[1], m$M[2]), m$dec[2])
      SD <- rnd(runif(1, m$SD[1], m$SD[2]), m$dec[3])
      X  <- rnd(M + z_target * SD, m$dec[1])
      if (X <= m$max) break
    }
    list(X = X, M = M, SD = SD, z = (X - M) / SD,
         text = sprintf(m$text, fmt_n(X, m$dec[1]), fmt_n(M, m$dec[2]), fmt_n(SD, m$dec[3])))
  }

  zs_new_problem <- function() {
    ctx <- sample(zs_contexts, 1)[[1]]
    repeat {
      zt <- runif(2, .8, 2.8)
      a  <- zs_measure(ctx$a, zt[1]); b <- zs_measure(ctx$b, zt[2])
      if (abs(a$z - b$z) >= .35) break             # a clear winner
    }
    z   <- c(a$z, b$z); nm <- c(ctx$a$name, ctx$b$name); win <- which.max(z)
    list(ctx = ctx, a = a, b = b, z = z, nm = nm, win = win,
         how = shuffle(
           sprintf("It has the larger z-score: %s was more standard deviations above the average on this measure.", ctx$who),
           c("It has the larger raw score (the bigger number).",
             "It is farther above the average in its original units.",
             "Its standard deviation is smaller, so any score above the mean is more impressive.")),
         why = shuffle(
           sprintf("A z-score tells you how many standard deviations a score is above or below the mean. Both z-scores are in standard deviation units, so the original units (%s) drop out and the two can be compared on the same scale.", ctx$scales),
           c("A z-score turns each score into a percentage, so both measures end up out of 100.",
             "A z-score subtracts the mean, and once the mean is removed the standard deviation no longer matters.",
             "A z-score rounds both scores into the same unit of measurement, so the two original units become the same thing.")))
  }

  zs_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("zs_stem")),
    eq_box(
      eq_line("<em>Z</em> = (<em>X</em> &minus; <em>M</em>) / <em>SD</em>"),
      eq_note("A z-score is the number of standard deviations a score is above (positive) or below (negative) the mean.")
    ),
    div(class = "qcard",
        h5("1. Calculate the z-score for each measure of success."),
        uiOutput("zs_inputs"),
        uiOutput("zs_v1")),
    div(class = "qcard",
        uiOutput("zs_q2"),
        div(class = "sub-q", "How do you know?"),
        uiOutput("zs_how_ui"),
        uiOutput("zs_v2")),
    div(class = "qcard",
        uiOutput("zs_q3"),
        uiOutput("zs_why_ui"),
        div(class = "sub-q", "Write your explanation to them (not graded; compare with the model answer after checking)."),
        textAreaInput("zs_own", NULL, rows = 3, width = "100%"),
        uiOutput("zs_v3")),
    actionButton("zs_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("zs_new", "New problem", class = "btn-primary round-btn")
  )

  css <- scope_css("
    .zs-parts { margin: 10px 0 0 0; padding-left: 22px; }
    .zs-parts li { margin-bottom: 6px; }
    .sub-q { font-weight: bold; color: #582C83; margin: 14px 0 8px 0; }
    .model { background: #f7f3fa; border-left: 4px solid #85714D; border-radius: 8px; padding: 10px 14px; margin-top: 8px; }
  ", ".app-zs")

  server <- function(input, output, session) {
    zs <- reactiveValues(prob = zs_new_problem(), checked = FALSE)
    observeEvent(input$zs_new, {
      zs$prob <- zs_new_problem(); zs$checked <- FALSE
      updateTextAreaInput(session, "zs_own", value = "")
    })
    observeEvent(input$zs_check, zs$checked <- TRUE)

    output$zs_stem <- renderUI({
      p <- zs$prob
      tagList(p$ctx$intro, tags$ol(class = "zs-parts", type = "a", tags$li(p$a$text), tags$li(p$b$text)))
    })
    output$zs_inputs <- renderUI({
      p <- zs$prob
      div(class = "stat-row",
          numericInput("zs_za", sprintf("a) z-score for %s", tolower(p$nm[1])), value = NA, step = 0.01, width = "230px"),
          numericInput("zs_zb", sprintf("b) z-score for %s", tolower(p$nm[2])), value = NA, step = 0.01, width = "230px"))
    })
    output$zs_q2 <- renderUI({
      p <- zs$prob
      tagList(h5(sprintf("2. On which measure of success did %s perform better?", p$ctx$who)),
              pill_radio("zs_better", setNames(as.character(1:2), p$nm)))
    })
    output$zs_how_ui <- renderUI(div(class = "pill-group stacked mc", mc_radio("zs_how", zs$prob$how)))
    output$zs_q3 <- renderUI(h5(sprintf("3. Why does the z-score let you compare these two measures even though they are on different scales (%s)?",
                                        zs$prob$ctx$scales)))
    output$zs_why_ui <- renderUI(div(class = "pill-group stacked mc", mc_radio("zs_why", zs$prob$why)))

    work <- function(m, d) sprintf("(%s &minus; %s) / %s = %.2f", fmt_n(m$X, d[1]), fmt_n(m$M, d[2]), fmt_n(m$SD, d[3]), m$z)

    output$zs_v1 <- renderUI({
      req(zs$checked); p <- zs$prob; c <- p$ctx
      ok_a <- num_ok(input$zs_za, p$a$z, .011); ok_b <- num_ok(input$zs_zb, p$b$z, .011)
      tagList(
        div(class = "clt-marks", key_mark(p$nm[1], ok_a, sprintf("%.2f", p$a$z)), key_mark(p$nm[2], ok_b, sprintf("%.2f", p$b$z))),
        div(class = "clt-note", HTML(sprintf("a) <em>Z</em> = %s. &nbsp; b) <em>Z</em> = %s.", work(p$a, c$a$dec), work(p$b, c$b$dec)))))
    })
    output$zs_v2 <- renderUI({
      req(zs$checked); p <- zs$prob
      tagList(
        div(class = "clt-marks",
            key_mark("Better measure", identical(input$zs_better, as.character(p$win)), p$nm[p$win]),
            key_mark("Reason", identical(input$zs_how, as.character(p$how$correct)), "the larger z-score")),
        div(class = "clt-note", HTML(sprintf("<em>Z</em> = %.2f for %s vs. <em>Z</em> = %.2f for %s, so %s did better on %s. Compare z-scores, not raw numbers: the raw numbers are in different units.",
                                             p$z[1], tolower(p$nm[1]), p$z[2], tolower(p$nm[2]), p$ctx$who, tolower(p$nm[p$win])))))
    })
    output$zs_v3 <- renderUI({
      req(zs$checked); p <- zs$prob; c <- p$ctx
      ok <- identical(input$zs_why, as.character(p$why$correct))
      tagList(
        verdict(ok, if (!ok) paste("Correct answer:", p$why$text[p$why$correct])),
        div(class = "sub-q", "Model answer:"),
        div(class = "model", HTML(sprintf(
          "On %s, %s was %.2f standard deviations %s the average. On %s, it was %.2f standard deviations %s the average. Because a z-score is measured in standard deviations from the mean, it has no original units (%s), so both measures are on the same scale. %s was the stronger result because it is farther above average relative to how much scores typically vary.",
          tolower(p$nm[1]), c$who, abs(p$z[1]), if (p$z[1] >= 0) "above" else "below",
          tolower(p$nm[2]), abs(p$z[2]), if (p$z[2] >= 0) "above" else "below", c$scales, p$nm[p$win]))))
    })
  }

  list(ui = zs_ui, css = css, server = server)
})
