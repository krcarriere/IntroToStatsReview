# =====================================================================
# Bar chart check (one page, two problem types)
#   draw: 3 groups, no error bars -> students click to draw them
#   read: 4 groups with error bars -> students read means and variability
# Both types ask which of the four principles of a good graph are broken.
# =====================================================================
bar_app <- local({
  purple <- "#582C83"
  ok_c   <- "#4E8A2B"
  bad_c  <- "#C0392B"

  # ---- Scenario registries: add one entry to add a scenario ----------
  # what = finishes the stem sentence, claim = what the friend wants to claim,
  # lo/hi = possible score range, noun = what one group is called
  draw_contexts <- list(
    list(what = "comparing the performance of children, younger adults, and older adults on a logic test with scores ranging from 15-60",
         claim = "how people of different ages perform on logic tests",
         groups = c("Children", "Young Adults", "Older Adults"), lo = 15, hi = 60,
         measure = "logic test score", xlab = "Age group", noun = "group"),
    list(what = "comparing how friendly observers rate different pets on a scale from 0-30",
         claim = "how friendly different types of pets are",
         groups = c("Dogs", "Cats", "Mice"), lo = 0, hi = 30,
         measure = "friendliness rating", xlab = "Pet", noun = "pet"),
    list(what = "comparing how highly people rate different side dishes on a scale from 0-40",
         claim = "which side dish people like best",
         groups = c("Tots", "Fries", "Salad"), lo = 0, hi = 40,
         measure = "rating", xlab = "Side dish", noun = "side dish"),
    list(what = "comparing how highly people rate different soft drinks on a scale from 0-60",
         claim = "which soft drink people like best",
         groups = c("Coke", "Pepsi", "Dr. Pepper"), lo = 0, hi = 60,
         measure = "rating", xlab = "Soft drink", noun = "drink"),
    list(what = "comparing how productive students feel studying in different places on a scale from 0-50",
         claim = "where students should study",
         groups = c("Library", "Dorm Room", "Coffee Shop"), lo = 0, hi = 50,
         measure = "productivity rating", xlab = "Study location", noun = "location"),
    list(what = "comparing scores on a concentration test (scored 0-100) for people listening to different kinds of music",
         claim = "what kind of music helps people concentrate",
         groups = c("Silence", "Classical", "Pop"), lo = 0, hi = 100,
         measure = "concentration score", xlab = "Music condition", noun = "condition")
  )

  read_contexts <- list(
    list(what = "scores for different countries on a measure of how proficient people are with multiple languages (scored 0-40)",
         groups = c("The U.S.", "Canada", "Mexico", "Brazil"), lo = 0, hi = 40,
         measure = "multilingual proficiency", xlab = "Country", noun = "country"),
    list(what = "scores for different European countries on a measure of how proficient people are with English (scored 0-70)",
         groups = c("France", "Spain", "Italy", "Switzerland"), lo = 0, hi = 70,
         measure = "English proficiency", xlab = "Country", noun = "country"),
    list(what = "scores for different U.S. states on a measure of how proficient people are with Spanish (scored 0-20)",
         groups = c("New York", "Connecticut", "Rhode Island", "Massachusetts"), lo = 0, hi = 20,
         measure = "Spanish proficiency", xlab = "State", noun = "state"),
    list(what = "how many hours of sleep students in different class years get per night",
         groups = c("First-years", "Sophomores", "Juniors", "Seniors"), lo = 0, hi = 12,
         measure = "hours of sleep", xlab = "Class year", noun = "class year"),
    list(what = "average commute times (in minutes) for people living in different cities",
         groups = c("Boston", "Providence", "Hartford", "Worcester"), lo = 0, hi = 90,
         measure = "commute time (minutes)", xlab = "City", noun = "city")
  )

  # ---- The four principles (phrased as the problem a chart can have) ----
  principles <- c(labels = "The axes are not clearly labeled",
                  simple = "The graph is not visually straightforward",
                  scale  = "The y-axis uses a misleading scale (it does not start at 0)",
                  var    = "The graph does not show the variability within each group")
  p_names <- c(labels = "Clearly labeled", simple = "Visually straightforward",
               scale = "Appropriate scale", var = "Shows variability")

  # ---- Generators -------------------------------------------------------
  # Means close together (like a real news graph), but with a clear highest and lowest
  gen_means <- function(k, lo, hi) {
    rng <- hi - lo
    repeat {
      ctr <- lo + runif(1, .45, .8) * rng
      d   <- runif(1, .04, .08) * rng
      m   <- round(ctr + runif(k, -1, 1) * d, 2)
      s   <- sort(m)
      if (s[2] - s[1] >= .02 * rng && s[k] - s[k - 1] >= .02 * rng) return(m)
    }
  }

  # Which principles this chart breaks (always at least one besides variability)
  gen_flaws <- function(var_missing) {
    repeat {
      f <- c(labels = runif(1) < .55, simple = runif(1) < .3, scale = runif(1) < .7)
      if (any(f)) break
    }
    c(f, var = var_missing)
  }

  bd_new_problem <- function() {
    ctx <- sample(draw_contexts, 1)[[1]]; k <- length(ctx$groups)
    m   <- gen_means(k, ctx$lo, ctx$hi)
    fl  <- gen_flaws(TRUE)
    ylo <- if (fl[["scale"]]) floor(min(m)) - 1 else 0
    # leave room above the bars for students to draw upper error bars
    ytop <- if (fl[["scale"]]) ceiling(max(m) + max(2, .5 * (max(m) - ylo))) else ceiling(max(m) + .15 * (ctx$hi - ctx$lo))
    tg  <- sample(k, 2)
    list(ctx = ctx, m = m, h = NULL, flaws = fl, ylo = ylo, ytop = ytop, most = tg[1], least = tg[2],
         stem = sprintf("Your friend tells you about a study they heard about on the news %s. They show you the graph and want to use it to make claims about %s.",
                        ctx$what, ctx$claim))
  }

  br_new_problem <- function() {
    ctx <- sample(read_contexts, 1)[[1]]; k <- length(ctx$groups)
    m   <- gen_means(k, ctx$lo, ctx$hi)
    u   <- .02 * (ctx$hi - ctx$lo)
    # one clearly short error bar, one clearly long one, the rest in between
    h   <- round(sample(c(runif(1, .25, .45), runif(k - 2, .7, 1.3), runif(1, 1.8, 2.4)) * u), 2)
    fl  <- gen_flaws(FALSE)
    ylo <- if (fl[["scale"]]) floor(min(m - h) - .3) else 0
    ytop <- ceiling(max(m + h) + if (fl[["scale"]]) .3 else .1 * (ctx$hi - ctx$lo))
    list(ctx = ctx, m = m, h = h, flaws = fl, ylo = ylo, ytop = ytop,
         most = which.max(h), least = which.min(h),
         stem = sprintf("You read a news article that features this bar chart depicting %s. Use this bar chart to answer the following questions.", ctx$what),
         how = shuffle(
           "The length of the error bars: longer error bars mean scores are more spread out around that group's mean, and shorter error bars mean they are less spread out.",
           c("The height of the bars: taller bars mean scores vary more.",
             "Where the top of the error bar is: the error bar that reaches highest on the y-axis shows the most variability.",
             "How different each bar is from the others: the bar that stands out most has the most variability.")))
  }

  # ---- Chart -------------------------------------------------------------
  # eb = student error bars (list of up/lo vectors); eb_ok = per-group colors after checking
  bar_plot <- function(p, eb = NULL, eb_ok = NULL) {
    ctx <- p$ctx; k <- length(p$m); fl <- p$flaws
    d <- data.frame(x = 1:k, m = p$m, g = factor(ctx$groups, levels = ctx$groups))
    g <- ggplot(d, aes(x, m))

    if (fl[["simple"]]) {
      g <- g + geom_col(aes(fill = g), width = .6, colour = "black", linewidth = 1.2) +
        scale_fill_manual(values = c("#FF00FF", "#00D000", "#FF8C00", "#00BFFF")[1:k], name = ctx$xlab) +
        geom_text(aes(y = p$ylo + .05 * (p$ytop - p$ylo), label = formatC(m, format = "f", digits = 4)), vjust = 0, size = 4.2, fontface = "bold")
    } else {
      g <- g + geom_col(width = .5, fill = "#D0CECE", colour = "black", linewidth = .6)
    }

    if (!is.null(p$h)) {
      d$lo <- p$m - p$h; d$up <- p$m + p$h
      g <- g + geom_errorbar(data = d, aes(x = x, ymin = lo, ymax = up), inherit.aes = FALSE, width = .12, linewidth = .8)
    }

    if (!is.null(eb)) {
      has <- !is.na(eb$up) | !is.na(eb$lo)
      if (any(has)) {
        # draw where the student clicked (average of the two ends), not snapped to the bar center
        xs <- ifelse(is.na(eb$xu), eb$xl, ifelse(is.na(eb$xl), eb$xu, (eb$xu + eb$xl) / 2))
        e <- data.frame(x = xs, lo =ifelse(is.na(eb$lo), p$m, eb$lo), up = ifelse(is.na(eb$up), p$m, eb$up),
                        col = if (is.null(eb_ok)) purple else ifelse(eb_ok, ok_c, bad_c))[has, ]
        g <- g + geom_errorbar(data = e, aes(x = x, ymin = lo, ymax = up, colour = col), inherit.aes = FALSE,
                               width = .14, linewidth = 1.2) +
          scale_colour_identity()
      }
    }

    g <- g +
      scale_x_continuous(breaks = 1:k, labels = ctx$groups, limits = c(.4, k + .6), expand = c(0, 0)) +
      coord_cartesian(ylim = c(p$ylo, p$ytop), expand = FALSE) +
      labs(x = if (fl[["labels"]]) NULL else ctx$xlab,
           y = if (fl[["labels"]]) NULL else sprintf("Average %s (%s-%s)", ctx$measure, ctx$lo, ctx$hi))

    if (fl[["simple"]]) {
      g + theme_dark(base_size = 15) +
        theme(panel.background = element_rect(fill = "#FFF59D"),
              plot.background  = element_rect(fill = "#E0F7FA", colour = NA),
              panel.grid.major.y = element_line(colour = "#333333", linewidth = .7),
              panel.grid.minor.y = element_line(colour = "#777777", linewidth = .4),
              panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(),
              axis.text.x = element_text(angle = 35, hjust = 1, face = "italic"))
    } else {
      g + theme_minimal(base_size = 15) +
        theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
              axis.line.x = element_line(colour = "#999999"),
              plot.background = element_rect(fill = "white", colour = NA))
    }
  }

  # ---- Explanations for each principle, specific to this chart ----------
  explain <- function(p) {
    m <- p$m; g <- p$ctx$groups; hi <- which.max(m); lo <- which.min(m)
    ratio <- (m[hi] - p$ylo) / (m[lo] - p$ylo)
    list(
      labels = c(bad  = "Neither axis is labeled, so a reader cannot tell what was measured, what the numbers on the y-axis mean, or what range the scores could take.",
                 good = "Both axes are labeled, so it is clear what was measured and what the groups are."),
      simple = c(bad  = "The clashing colors, dark gridlines, colored background, extra legend, tilted labels, and four-decimal numbers pull attention away from the one comparison the graph should show.",
                 good = "Plain bars and light gridlines keep the focus on the comparison between groups."),
      scale  = c(bad  = sprintf("The y-axis starts at %s instead of 0, which exaggerates the differences: %s's bar looks about %.1f times as tall as %s's, even though their averages differ by only %.2f points.",
                                p$ylo, g[hi], ratio, g[lo], m[hi] - m[lo]),
                 good = "The y-axis starts at 0, so bar heights are proportional to the averages and the differences are not exaggerated."),
      var    = c(bad  = "There are no error bars, so you cannot tell whether the differences between groups are big or small compared to how much scores vary within each group.",
                 good = "The error bars show how much scores vary within each group.")
    )
  }

  # ---- Grading -----------------------------------------------------------
  # Error bars: both ends placed, centered on the bar top (up/down) and on the
  # middle of the bar (left/right), and the right groups clearly longest/shortest
  # (at least 10% apart from the others)
  bd_grade <- function(p, eb) {
    done <- !is.na(eb$up) & !is.na(eb$lo)
    half <- (eb$up - eb$lo) / 2
    ctr  <- (eb$up + eb$lo) / 2
    xpos <- (eb$xu + eb$xl) / 2
    tol  <- pmax(.15 * half, .01 * (p$ytop - p$ylo))
    vcent <- done & abs(ctr - p$m) <= tol
    hcent <- done & abs(xpos - seq_along(p$m)) <= .07   # bars are .5 wide, so within ~1/4 of a half-bar
    cent  <- vcent & hcent
    ok_most  <- all(done) && all(half[p$most]  >= 1.1 * half[-p$most])
    ok_least <- all(done) && all(half[p$least] <= .9 * half[-p$least])
    list(done = done, cent = cent, vcent = vcent, hcent = hcent, half = half, ok_most = ok_most, ok_least = ok_least,
         ok = all(cent) && ok_most && ok_least)
  }

  # Issues: correct if at least one real issue is selected and nothing else
  issue_feedback <- function(p, sel) {
    ex <- explain(p); fl <- p$flaws
    sel <- if (is.null(sel)) character(0) else sel
    ok  <- length(sel) > 0 && all(sel %in% names(fl)[fl])
    rows <- lapply(names(principles), function(k) {
      broken <- fl[[k]]; picked <- k %in% sel
      mk <- if (!picked) span(class = "mk", style = "color:#999;", "•")
      else span(class = "mk", style = paste0("color:", if (broken) ok_c else bad_c), if (broken) "✔" else "✘")
      div(class = "bc-fb", mk,
          HTML(sprintf("<strong>%s</strong> (%s): %s", p_names[[k]], if (broken) "broken" else "met",
                       ex[[k]][[if (broken) "bad" else "good"]])))
    })
    msg <- if (!length(sel)) "Select at least one issue."
    else if (ok) "Every issue you selected is a real problem with this chart."
    else "At least one issue you selected is not actually a problem with this chart."
    tagList(verdict(ok, msg), div(class = "bc-model", rows))
  }

  hl_feedback <- function(p, hi_in, lo_in) {
    g <- p$ctx$groups; hi <- g[which.max(p$m)]; lo <- g[which.min(p$m)]
    tagList(
      div(class = "clt-marks", key_mark("Highest", identical(hi_in, hi), hi), key_mark("Lowest", identical(lo_in, lo), lo)),
      div(class = "clt-note", HTML(sprintf("Compare the tops of the bars: %s.",
                                           paste(sprintf("%s &asymp; %.2f", g, p$m), collapse = ", ")))))
  }

  # ---- UI pieces -----------------------------------------------------------
  pick_rows <- function(prefix, groups, labs = c(hi = "Highest", lo = "Lowest")) tagList(lapply(names(labs), function(s)
    div(class = "bc-row", span(class = "bc-lab", labs[[s]]), pill_radio(paste0(prefix, "_", s), setNames(groups, groups)))))

  issue_card <- function(n, id) div(class = "qcard",
    h5(sprintf("%d. Which of the four principles of a good graph does this bar chart break? Select every issue you see.", n)),
    div(class = "bc-checks", checkboxGroupInput(id, NULL, width = "100%",
                                                choiceNames = unname(principles), choiceValues = names(principles))),
    div(class = "sub-q", "Pick one issue and explain why it could make the graph misleading (not graded; compare with the feedback after checking)."),
    textAreaInput(paste0(id, "_why"), NULL, rows = 3, width = "100%"),
    uiOutput(paste0(id, "_v")))

  draw_body <- tagList(
    div(class = "stem", uiOutput("bd_stem")),
    div(class = "bc-split",
        div(class = "bc-left",
            div(class = "qcard", uiOutput("bd_hl"), uiOutput("bd_v1")),
            issue_card(2, "bd_iss"),
            div(class = "qcard",
                h5("3. Add an element to the graph to show the variability within each group."),
                uiOutput("bd_task"),
                p(class = "hint", "Click above the top of a bar to place the upper end of its error bar, and below the top to place the lower end. The error bar goes wherever you click, so line it up with the middle of the bar. Click again to move an end."),
                actionButton("bd_clear", "Clear error bars", class = "btn-light round-btn"),
                uiOutput("bd_v3"))),
        div(class = "qcard bc-right", plotOutput("bd_plot", click = "bd_click", height = "430px")))
  )

  read_body <- tagList(
    div(class = "stem", uiOutput("br_stem")),
    div(class = "bc-split",
        div(class = "bc-left",
            div(class = "qcard", uiOutput("br_hl"), uiOutput("br_v1")),
            div(class = "qcard", uiOutput("br_var"),
                div(class = "sub-q", "How do you know?"),
                uiOutput("br_how_ui"),
                uiOutput("br_v2")),
            issue_card(3, "br_iss")),
        div(class = "qcard bc-right", plotOutput("br_plot", height = "430px")))
  )
  
  bar_ui <- tagList(
    br(),
    conditionalPanel("output.bc_mode == 'draw'", draw_body),
    conditionalPanel("output.bc_mode == 'read'", read_body),
    actionButton("bc_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("bc_new", "New problem", class = "btn-primary round-btn")
  )

  css <- scope_css("
    .bc-split { display: flex; flex-wrap: wrap; gap: 18px; align-items: flex-start; }
    .bc-split > .qcard, .bc-left > .qcard { margin-bottom: 18px; }
    .bc-left  { flex: 1 1 420px; min-width: 360px; }
    .bc-right { flex: 1 1 480px; min-width: 380px; position: sticky; top: 12px; }
    .bc-row { display: flex; align-items: center; gap: 14px; margin-bottom: 10px; flex-wrap: wrap; }
    .bc-row .bc-lab { min-width: 110px; font-weight: bold; color: #582C83; }
    .bc-row .pill-group { flex: 1; }
    .bc-row .pill-group .shiny-options-group { flex-wrap: wrap; }
    .bc-checks .checkbox, .bc-checks .form-check { margin-bottom: 8px; }
    .bc-checks .checkbox label, .bc-checks .form-check-label { font-weight: normal; }
    .bc-model { margin-top: 8px; }
    .bc-fb { margin: 6px 0; line-height: 1.45; }
    .mk { font-weight: bold; margin-right: 6px; }
    .sub-q { font-weight: bold; color: #582C83; margin: 14px 0 8px 0; }
    .hint { color: #555; font-size: 0.95em; margin: 8px 0; }
  ", ".app-bar")

  server <- function(input, output, session) {
    # ---- Draw error bars ----
    blank_eb <- function(k) list(up = rep(NA_real_, k), lo = rep(NA_real_, k),
                                 xu = rep(NA_real_, k), xl = rep(NA_real_, k))
    p0 <- bd_new_problem()
    bd <- reactiveValues(prob = p0, checked = FALSE, eb = blank_eb(length(p0$m)))

    bd_reset <- function() {
      bd$prob <- bd_new_problem(); bd$checked <- FALSE; bd$eb <- blank_eb(length(bd$prob$m))
      updateCheckboxGroupInput(session, "bd_iss", selected = character(0))
      updateTextAreaInput(session, "bd_iss_why", value = "")
    }
    observeEvent(input$bd_clear, bd$eb <- blank_eb(length(bd$prob$m)))

    observeEvent(input$bd_click, {
      p <- bd$prob; x <- input$bd_click$x; y <- input$bd_click$y
      if (is.null(x) || is.null(y)) return()
      i <- round(x)
      if (i < 1 || i > length(p$m) || abs(x - i) > .45) return()
      eb <- bd$eb
      if (y >= p$m[i]) { eb$up[i] <- y; eb$xu[i] <- x } else { eb$lo[i] <- y; eb$xl[i] <- x }
      bd$eb <- eb
    })

    output$bd_stem <- renderUI(HTML(bd$prob$stem))
    output$bd_plot <- renderPlot({
      p <- bd$prob
      bar_plot(p, eb = bd$eb, eb_ok = if (bd$checked) bd_grade(p, bd$eb)$cent)
    })
    output$bd_hl <- renderUI({
      p <- bd$prob
      tagList(h5(sprintf("1. Which %s has the highest average score and which has the lowest?", p$ctx$noun)),
              pick_rows("bd", p$ctx$groups))
    })
    output$bd_v1 <- renderUI({ req(bd$checked); hl_feedback(bd$prob, input$bd_hi, input$bd_lo) })
    output$bd_iss_v <- renderUI({ req(bd$checked); issue_feedback(bd$prob, input$bd_iss) })
    output$bd_task <- renderUI({
      p <- bd$prob; g <- p$ctx$groups
      p(HTML(sprintf("Draw error bars on all %d bars. Show that <strong>%s</strong> has the most variability and <strong>%s</strong> has the least variability.",
                     length(g), g[p$most], g[p$least])))
    })
    output$bd_v3 <- renderUI({
      req(bd$checked)
      p <- bd$prob; r <- bd_grade(p, bd$eb); g <- p$ctx$groups
      flag <- function(ok, txt) span(class = "clt-mark", style = paste0("color:", if (ok) ok_c else bad_c), paste0(if (ok) "✔ " else "✘ ", txt))
      grp <- lapply(seq_along(g), function(i) flag(r$cent[i], paste0(g[i],
        if (!r$done[i]) " (needs both an upper and a lower end)"
        else if (!r$hcent[i] && !r$vcent[i]) " (not centered on the middle or the top of the bar)"
        else if (!r$hcent[i]) " (not centered on the middle of the bar)"
        else if (!r$vcent[i]) " (not centered on the top of the bar)" else "")))
      lens <- ifelse(r$done, sprintf("%s &plusmn;%.2f", g, r$half), sprintf("%s: not finished", g))
      tagList(
        verdict(r$ok, "Error bars sit in the middle of the bar and go the same distance above and below its top (the mean). Longer error bars show more variability; shorter error bars show less."),
        div(class = "clt-marks", grp),
        div(class = "clt-marks",
            flag(r$ok_most,  sprintf("%s has the longest error bars", g[p$most])),
            flag(r$ok_least, sprintf("%s has the shortest error bars", g[p$least]))),
        div(class = "clt-note", HTML(paste("Your error bars:", paste(lens, collapse = "; ")))))
    })

    # ---- Read error bars ----
    br <- reactiveValues(prob = br_new_problem(), checked = FALSE)
    br_reset <- function() {
      br$prob <- br_new_problem(); br$checked <- FALSE
      updateCheckboxGroupInput(session, "br_iss", selected = character(0))
      updateTextAreaInput(session, "br_iss_why", value = "")
    }

    output$br_stem <- renderUI(HTML(br$prob$stem))
    output$br_plot <- renderPlot(bar_plot(br$prob))
    output$br_hl <- renderUI({
      p <- br$prob
      tagList(h5(sprintf("1. Which %s had the highest average score and which had the lowest?", p$ctx$noun)),
              pick_rows("br", p$ctx$groups))
    })
    output$br_var <- renderUI({
      p <- br$prob
      tagList(h5(sprintf("2. Which %s had the greatest variability and which had the least?", p$ctx$noun)),
              pick_rows("br", p$ctx$groups, c(most = "Greatest", least = "Least")))
    })
    output$br_how_ui <- renderUI(div(class = "pill-group stacked mc", mc_radio("br_how", br$prob$how)))
    output$br_v1 <- renderUI({ req(br$checked); hl_feedback(br$prob, input$br_hi, input$br_lo) })
    output$br_v2 <- renderUI({
      req(br$checked)
      p <- br$prob; g <- p$ctx$groups
      tagList(
        div(class = "clt-marks",
            key_mark("Greatest", identical(input$br_most, g[p$most]), g[p$most]),
            key_mark("Least", identical(input$br_least, g[p$least]), g[p$least]),
            key_mark("Reason", identical(input$br_how, as.character(p$how$correct)), "the length of the error bars")),
        div(class = "clt-note", HTML(sprintf(
          "Variability is shown by how long the error bars are, not by how tall the bars are. %s has the longest error bars and %s has the shortest. (Error bars: %s.)",
          g[p$most], g[p$least], paste(sprintf("%s &plusmn;%.2f", g, p$h), collapse = ", ")))))
    })
    output$br_iss_v <- renderUI({ req(br$checked); issue_feedback(br$prob, input$br_iss) })
    
    # ---- Which type is showing (random each new problem) ----
    mode <- reactiveVal(sample(c("draw", "read"), 1))
    output$bc_mode <- renderText(mode())
    outputOptions(output, "bc_mode", suspendWhenHidden = FALSE)
    
    observeEvent(input$bc_new, {
      m <- sample(c("draw", "read"), 1)
      if (m == "draw") bd_reset() else br_reset()
      mode(m)
    })
    observeEvent(input$bc_check, if (mode() == "draw") bd$checked <- TRUE else br$checked <- TRUE)
  }
  
  list(ui = bar_ui, css = css, server = server)
})
