# =====================================================================
# Effect size (Cohen's d)
# =====================================================================
cd_app <- local({
  # ---- Cohen's d -------------------------------------------------------
  cd_contexts <- list(
    list(aim = "compare the effects of two different drugs on blood pressure", pop = "blood pressure",
         mu = 120, sigma = 12, dec = 1, grp = c("Drug A", "Drug B"),
         give = "gives a group of %d people %s", dv = "average blood pressure", what = "blood pressure"),
    list(aim = "compare two tutoring programs on a standardized math test", pop = "scores on the test",
         mu = 100, sigma = 15, dec = 1, grp = c("Program A", "Program B"),
         give = "enrolls a group of %d students in %s", dv = "average test score", what = "test scores"),
    list(aim = "compare two sleep interventions on reaction time", pop = "reaction time (in milliseconds)",
         mu = 450, sigma = 60, dec = 0, grp = c("Intervention A", "Intervention B"),
         give = "assigns a group of %d people to %s", dv = "average reaction time", what = "reaction time"),
    list(aim = "compare two therapy apps on anxiety", pop = "scores on an anxiety scale",
         mu = 50, sigma = 10, dec = 1, grp = c("App A", "App B"),
         give = "has a group of %d people use %s", dv = "average anxiety score", what = "anxiety")
  )
  cd_bands <- list(Small = c(.22, .35), Medium = c(.52, .65), Large = c(.82, 1.10))
  size_of  <- function(d) { a <- round(abs(d), 6); if (a >= .8) "Large" else if (a >= .5) "Medium" else if (a >= .2) "Small" else "Negligible" }
  
  cd_new_problem <- function() {
    ctx   <- sample(cd_contexts, 1)[[1]]
    bands <- sample(names(cd_bands), 2)
    d0    <- vapply(bands, function(b) runif(1, cd_bands[[b]][1], cd_bands[[b]][2]), numeric(1))
    # Usually make the larger effect negative and the smaller one positive, so
    # "the bigger number wins" (or "negative means less effect") is a trap
    big   <- which.max(d0)
    sgn   <- if (runif(1) < .7) replace(c(1, 1), big, -1) else sample(c(-1, 1), 2, replace = TRUE)
    d0    <- d0 * sgn
    M     <- round(ctx$mu + d0 * ctx$sigma, ctx$dec)
    d     <- (M - ctx$mu) / ctx$sigma
    ns    <- sort(sample(c(20, 30, 40, 50, 60, 80, 100), 2))
    # Usually give the bigger sample to the smaller effect, so n can't be used as a shortcut
    big_small <- if (runif(1) < .7) abs(d) else -abs(d)
    n     <- ns[rank(-big_small)]
    win   <- which.max(abs(d)); g <- ctx$grp
    list(ctx = ctx, M = M, d = d, n = n, size = vapply(d, size_of, character(1)), win = win,
         stem = sprintf(
           "A researcher wants to %s. The researcher knows from looking at large datasets that %s has a mean of &mu; = %s and a standard deviation of &sigma; = %s.<br><br>The researcher %s and finds that their %s is <em>M</em> = %s. The researcher also %s and finds that their %s is <em>M</em> = %s.",
           ctx$aim, ctx$pop, ctx$mu, ctx$sigma,
           sprintf(ctx$give, n[1], g[1]), ctx$dv, fmt(M[1], ctx$dec),
           sprintf(ctx$give, n[2], g[2]), ctx$dv, fmt(M[2], ctx$dec)),
         impact = shuffle(
           sprintf("%s, because its Cohen's <em>d</em> is farther from 0.", g[win]),
           c(sprintf("%s, because its Cohen's <em>d</em> is farther from 0.", g[3 - win]),
             sprintf("%s, because it was tested on more people.", g[which.max(n)]),
             sprintf("%s, because its Cohen's <em>d</em> is the larger number.", g[which.max(d)]))),
         es_sig = shuffle(
           "Effect size tells you how big the difference is (in standard deviation units) and does not depend on sample size; statistical significance tells you whether the difference is unlikely to be due to chance, which depends on sample size.",
           c("Statistical significance tells you how big the difference is; effect size tells you whether the difference is unlikely to be due to chance.",
             "Effect size gets larger as the sample size gets larger; statistical significance does not depend on sample size.",
             "There is no real difference: a large effect size always means the result is statistically significant, and a small effect size never is.")))
  }
  
  cd_eqs <- eq_box(
    eq_line("Cohen's <em>d</em> = (<em>M</em> &minus; &mu;) / &sigma;"),
    eq_note("The difference between the sample mean and the population mean, in standard deviation units."),
    eq_note("Judge the size from the absolute value; the sign only tells you the direction (above or below &mu;)."),
    eq_line("Small: <em>d</em> = .20 &nbsp;&nbsp; Medium: <em>d</em> = .50 &nbsp;&nbsp; Large: <em>d</em> = .80")
  )
  
  cd_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("cd_stem")),
    cd_eqs,
    uiOutput("cd_questions"),
    actionButton("cd_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("cd_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .size-q { margin-top: 12px; }
  ", ".app-cd")
  
  server <- function(input, output, session) {
    # ---- Cohen's d ----
    cd <- reactiveValues(prob = cd_new_problem(), checked = FALSE)
    observeEvent(input$cd_new, { cd$prob <- cd_new_problem(); cd$checked <- FALSE })
    observeEvent(input$cd_check, cd$checked <- TRUE)
    
    output$cd_stem <- renderUI(HTML(cd$prob$stem))
    
    output$cd_questions <- renderUI({
      p <- cd$prob; g <- p$ctx$grp
      grp_card <- function(i) div(class = "qcard",
                                  h5(sprintf("%d. Calculate the effect size (Cohen's d) for %s. Is this a small, medium, or large effect?", i, g[i])),
                                  numericInput(paste0("cd_d", i), "Cohen's d", value = NA, step = 0.01, width = "190px"),
                                  div(class = "pill-group size-q",
                                      radioButtons(paste0("cd_size", i), NULL, inline = TRUE, width = "100%", selected = character(0),
                                                   choices = c("Small", "Medium", "Large"))),
                                  uiOutput(paste0("cd_v", i)))
      tagList(
        grp_card(1), grp_card(2),
        div(class = "qcard",
            h5(sprintf("3. Which of these has a greater impact on %s? How do you know?", p$ctx$what)),
            div(class = "pill-group stacked mc", mc_radio("cd_impact", p$impact)),
            uiOutput("cd_v3")),
        div(class = "qcard",
            h5("4. What is the difference between effect size and statistical significance?"),
            div(class = "pill-group stacked mc", mc_radio("cd_essig", p$es_sig)),
            uiOutput("cd_v4"))
      )
    })
    
    for (i in 1:2) local({
      ii <- i
      output[[paste0("cd_v", ii)]] <- renderUI({
        req(cd$checked)
        p <- cd$prob; ctx <- p$ctx
        ok_d    <- num_ok(abs(if (is.null(input[[paste0("cd_d", ii)]])) NA else input[[paste0("cd_d", ii)]]), abs(p$d[ii]), 0.015)
        ok_size <- identical(input[[paste0("cd_size", ii)]], p$size[ii])
        tagList(
          div(class = "clt-marks", key_mark("Cohen's d", ok_d, fmt_d(p$d[ii])), key_mark("Size", ok_size, p$size[ii])),
          div(class = "clt-note", HTML(sprintf(
            "<em>d</em> = (%s &minus; %s) / %s = %s, a %s effect (|<em>d</em>| = %s). The sign shows that the %s mean was %s the population mean.",
            fmt(p$M[ii], ctx$dec), ctx$mu, ctx$sigma, fmt_d(p$d[ii]), tolower(p$size[ii]), fmt_d(abs(p$d[ii])),
            ctx$grp[ii], if (p$d[ii] < 0) "below" else "above"))))
      })
    })
    
    output$cd_v3 <- renderUI({
      req(cd$checked)
      p <- cd$prob; key <- p$impact; g <- p$ctx$grp
      ok <- identical(input$cd_impact, as.character(key$correct))
      verdict(ok, sprintf("|<em>d</em>| = %s for %s vs. |<em>d</em>| = %s for %s, so %s has the larger effect. A negative <em>d</em> is just as big an effect as a positive one; the sign only shows direction. Sample size does not change Cohen's <em>d</em>.",
                          fmt_d(abs(p$d[1])), g[1], fmt_d(abs(p$d[2])), g[2], g[p$win]))
    })
    
    output$cd_v4 <- renderUI({
      req(cd$checked)
      key <- cd$prob$es_sig
      ok  <- identical(input$cd_essig, as.character(key$correct))
      verdict(ok, if (!ok) paste("Correct answer:", key$text[key$correct]))
    })
  }
  
  list(ui = cd_ui, css = css, server = server)
})
