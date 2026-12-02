# =====================================================================
# Test identification
# =====================================================================
ti_app <- local({
  # ---- Test identification ----------------------------------------------
  ti_tests <- c(z = "z-score test", one = "one-sample t-test", dep = "dependent-samples t-test",
                ind = "independent-samples t-test", anova = "ANOVA", cor = "correlation")
  ti_reasons <- c(
    z     = "A single sample is compared to a population whose mean and standard deviation are both known.",
    one   = "A single sample is compared to a known value, but the population standard deviation is unknown, so it is estimated from the sample.",
    dep   = "The same people are measured twice, so each person's two scores are paired.",
    ind   = "Two separate groups of different people are compared.",
    anova = "Three or more groups are compared.",
    cor   = "Two numeric variables are measured on the same people to see whether they are related; no one is sorted into groups.")
  
  ti_contexts <- list(
    list(intro = "A group of researchers are interested in conducting a study investigating how children develop language. They plan to give children a test of a specific language skill and determine at what age that skill develops.",
         z   = "figuring out whether a sample of 36-month-old children with <em>M</em> = %s score higher than the population (&mu; = %s, &sigma; = %s) on this language skill test",
         one = "figuring out whether a sample of 36-month-old children with <em>M</em> = %s and <em>S</em> = %s score higher than a score of %s on this language skill test",
         dep = "giving the language skill test to a group of 30-month-old children and bringing those children back when they are 36 months old to take the test a second time",
         ind = "giving the language skill test to one group of 30-month-old children and a separate group of 36-month-old children at the same time",
         anova = "comparing 24-month-old, 30-month-old, 36-month-old, and 42-month-old children on the language skill test",
         cor = "recording each child's age in months (from 18 to 48) and their score on the language skill test (from 0 to 40) to see whether older children tend to score higher",
         mu = 25, sd = 5, shift = 3:8),
    list(intro = "A group of researchers want to know how sleep affects memory. They plan to give adults a memory test after different amounts of sleep.",
         z   = "figuring out whether a sample of adults who slept 4 hours with <em>M</em> = %s score lower than the population of adults (&mu; = %s, &sigma; = %s) on the memory test",
         one = "figuring out whether a sample of adults who slept 4 hours with <em>M</em> = %s and <em>S</em> = %s score lower than a score of %s on the memory test",
         dep = "giving the memory test to a group of adults after a night with 4 hours of sleep and giving the same adults the test again after a night with 8 hours of sleep",
         ind = "giving the memory test to one group of adults after 4 hours of sleep and a separate group of adults after 8 hours of sleep",
         anova = "comparing adults who slept 4, 6, 8, or 10 hours on the memory test",
         cor = "asking each adult how many hours they slept last night (from 3 to 10) and giving them the memory test (scored 0 to 100) to see whether people who sleep more tend to remember more",
         mu = 50, sd = 10, shift = -(4:10)),
    list(intro = "A group of researchers want to know how caffeine affects reaction time. They plan to measure people's reaction time (in milliseconds) after different amounts of caffeine.",
         z   = "figuring out whether a sample of people who drank 200 mg of caffeine with <em>M</em> = %s react faster than the population (&mu; = %s, &sigma; = %s)",
         one = "figuring out whether a sample of people who drank 200 mg of caffeine with <em>M</em> = %s and <em>S</em> = %s react faster than %s milliseconds",
         dep = "measuring a group of people's reaction time after no caffeine and then measuring the same people again after 200 mg of caffeine",
         ind = "measuring the reaction time of one group of people who had no caffeine and a separate group of people who had 200 mg of caffeine",
         anova = "comparing the reaction times of people who had 0 mg, 100 mg, 200 mg, or 300 mg of caffeine",
         cor = "asking each person how many cups of coffee they drank today (from 0 to 6) and measuring their reaction time in milliseconds to see whether people who drink more coffee tend to react faster",
         mu = 300, sd = 40, shift = -(15:40)),
    list(intro = "A group of researchers want to know how exercise affects mood. They plan to measure people's mood on a mood scale after different amounts of walking.",
         z   = "figuring out whether a sample of people who walked for 30 minutes with <em>M</em> = %s report a better mood than the population (&mu; = %s, &sigma; = %s)",
         one = "figuring out whether a sample of people who walked for 30 minutes with <em>M</em> = %s and <em>S</em> = %s report a better mood than a score of %s",
         dep = "measuring a group of people's mood before a 30-minute walk and measuring the same people's mood again after the walk",
         ind = "measuring the mood of one group of people who took a 30-minute walk and a separate group of people who did not walk",
         anova = "comparing the mood of people who walked for 0, 15, 30, or 45 minutes",
         cor = "asking each person how many minutes they walked today (from 0 to 90) and measuring their mood on the mood scale (scored 0 to 40) to see whether people who walk more tend to be in a better mood",
         mu = 20, sd = 4, shift = 2:5)
  )
  
  ti_new_problem <- function() {
    ctx  <- sample(ti_contexts, 1)[[1]]
    keys <- sample(names(ti_tests), 3)
    M    <- ctx$mu + sample(ctx$shift, 1)
    S    <- ctx$sd + sample(-1:1, 1) * max(1, ctx$sd %/% 5)
    text <- vapply(keys, function(k) switch(k,
                                            z   = sprintf(ctx$z, M, ctx$mu, ctx$sd),
                                            one = sprintf(ctx$one, M, S, ctx$mu),
                                            ctx[[k]]), character(1))
    lead <- c("The first researcher proposes they start by %s.", "The second researcher instead proposes %s.",
              "The third researcher wants to test the same question but proposes %s.")
    list(ctx = ctx, keys = keys, text = sprintf(lead, text),
         why = lapply(keys, function(k) shuffle(ti_reasons[[k]], unname(sample(ti_reasons[names(ti_reasons) != k], 3)))))
  }
  
  ti_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("ti_stem")),
    uiOutput("ti_questions"),
    actionButton("ti_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("ti_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .ti-sit { font-size: 1.05em; margin-bottom: 12px; }
    .pill-group .shiny-options-group { flex-wrap: wrap; }
    .pill-group:not(.stacked) .radio, .pill-group:not(.stacked) .form-check-inline { flex: 1 1 30%; }
    .sub-q { font-weight: bold; color: #582C83; margin: 14px 0 8px 0; }
  ", ".app-ti")
  
  server <- function(input, output, session) {
    # ---- Test identification ----
    ti <- reactiveValues(prob = ti_new_problem(), checked = FALSE)
    observeEvent(input$ti_new, { ti$prob <- ti_new_problem(); ti$checked <- FALSE })
    observeEvent(input$ti_check, ti$checked <- TRUE)
    
    output$ti_stem <- renderUI(HTML(ti$prob$ctx$intro))
    
    output$ti_questions <- renderUI({
      p <- ti$prob
      tagList(lapply(1:3, function(i) div(class = "qcard",
                                          h5(sprintf("Situation %d", i)),
                                          div(class = "ti-sit", HTML(p$text[i])),
                                          div(class = "sub-q", "What type of statistical test is required in this situation?"),
                                          pill_radio(paste0("ti_test", i), setNames(names(ti_tests), ti_tests)),
                                          div(class = "sub-q", "Why?"),
                                          div(class = "pill-group stacked mc", mc_radio(paste0("ti_why", i), p$why[[i]])),
                                          uiOutput(paste0("ti_v", i)))))
    })
    
    for (i in 1:3) local({
      ii <- i
      output[[paste0("ti_v", ii)]] <- renderUI({
        req(ti$checked)
        p <- ti$prob; k <- p$keys[ii]
        ok_t <- identical(input[[paste0("ti_test", ii)]], k)
        ok_w <- identical(input[[paste0("ti_why", ii)]], as.character(p$why[[ii]]$correct))
        tagList(
          div(class = "clt-marks", key_mark("Test", ok_t, ti_tests[[k]]), key_mark("Reason", ok_w, "see below")),
          div(class = "clt-note", HTML(sprintf("<strong>%s:</strong> %s", ti_tests[[k]], ti_reasons[[k]]))))
      })
    })
  }
  
  list(ui = ti_ui, css = css, server = server)
})
