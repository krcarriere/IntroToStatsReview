# =====================================================================
# Between- vs. within-groups variability
# =====================================================================
aovvar_app <- local({
  # ---- Between- vs. within-groups variability ---------------------------
  aovvar_contexts <- list(
    list(stem = "a college administrator is conducting a study to examine whether class year (first-year, second-year, third-year, and fourth-year) affects levels of happiness",
         dv = "happiness", unit = "students", grp = "class year", iv = "their class year",
         within = c("how much sleep they get", "their personality (e.g., how optimistic they are)", "how much financial stress they are under",
                    "how many close friends they have", "their physical health", "whether they have a part-time job"),
         constant = "the college they attend (all of the students attend the same college)"),
    list(stem = "an organizational psychologist is studying whether office layout (private office, shared office, or open floor plan) impacts employees' job satisfaction",
         dv = "job satisfaction", unit = "employees", grp = "office layout", iv = "their office layout",
         within = c("their salary", "how long they have worked at the company", "their relationship with their manager",
                    "their personality (e.g., how introverted they are)", "how long their commute is", "how heavy their workload is"),
         constant = "the company they work for (all of the employees work for the same company)"),
    list(stem = "a sports scientist is testing whether different training programs (strength-focused, cardio-focused, or mixed training) affect athletes' reaction times",
         dv = "reaction time", unit = "athletes", grp = "training program", iv = "their training program",
         within = c("how much sleep they got the night before testing", "their age", "how many years they have played their sport",
                    "their natural reflexes", "how motivated they were during testing", "whether they had caffeine before testing"),
         constant = "the reaction-time test used (all of the athletes took the same test)"),
    list(stem = "a health psychologist is studying whether diet type (vegetarian, Mediterranean, or standard American) affects people's energy levels",
         dv = "energy level", unit = "participants", grp = "diet type", iv = "their diet type",
         within = c("how much they exercise", "how much they sleep", "their age", "how stressful their job is",
                    "how much caffeine they drink", "their overall health"),
         constant = "the energy questionnaire used (all of the participants completed the same questionnaire)")
  )
  
  aovvar_new_problem <- function() {
    ctx <- sample(aovvar_contexts, 1)[[1]]
    def_between <- sprintf("How much the average %s differs from one %s to another.", ctx$dv, ctx$grp)
    def_within  <- sprintf("How much %s differs among %s who are in the same %s group.", ctx$dv, ctx$unit, ctx$grp)
    def_range   <- sprintf("The difference between the highest and lowest %s score in the whole study.", ctx$dv)
    def_n       <- sprintf("How much the number of %s differs from one %s to another.", ctx$unit, ctx$grp)
    def_time    <- sprintf("How much each person's %s changes over time.", ctx$dv)
    wi   <- sample(ctx$within, 4)
    q3   <- sample(c(wi[1:2], ctx$iv, ctx$constant))
    list(ctx = ctx,
         stem = sprintf("Suppose %s.", ctx$stem),
         q1 = shuffle(def_between, c(def_within, def_range, def_n)),
         q2 = shuffle(def_within, c(def_between, def_range, def_time)),
         q3 = q3, q3_key = which(q3 %in% wi[1:2]),
         q4 = shuffle(ctx$iv, c(wi[3:4], ctx$constant)))
  }
  
  aovvar_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("aovvar_stem")),
    uiOutput("aovvar_questions"),
    actionButton("aovvar_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("aovvar_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .vb-checks .checkbox, .vb-checks .form-check { margin-bottom: 8px; }
    .vb-checks .checkbox label, .vb-checks .form-check-label { font-weight: normal; }
  ", ".app-vb")
  
  server <- function(input, output, session) {
    # ---- Between vs. within variability ----
    vb <- reactiveValues(prob = aovvar_new_problem(), checked = FALSE)
    observeEvent(input$aovvar_new, { vb$prob <- aovvar_new_problem(); vb$checked <- FALSE })
    observeEvent(input$aovvar_check, vb$checked <- TRUE)
    
    output$aovvar_stem <- renderUI(HTML(vb$prob$stem))
    
    output$aovvar_questions <- renderUI({
      p <- vb$prob; c <- p$ctx
      tagList(
        div(class = "qcard", h5("1. In this study, what is between-groups variability?"),
            div(class = "pill-group stacked mc", mc_radio("aovvar_q1", p$q1)), uiOutput("aovvar_v1")),
        div(class = "qcard", h5("2. In this study, what is within-groups variability?"),
            div(class = "pill-group stacked mc", mc_radio("aovvar_q2", p$q2)), uiOutput("aovvar_v2")),
        div(class = "qcard", h5(sprintf("3. Select the TWO characteristics of the %s that would contribute to within-groups variability.", c$unit)),
            div(class = "vb-checks", checkboxGroupInput("aovvar_q3", NULL, width = "100%",
                                                        choiceNames = p$q3, choiceValues = as.character(seq_along(p$q3)))),
            uiOutput("aovvar_v3")),
        div(class = "qcard", h5(sprintf("4. What is the main characteristic of the %s that contributes to between-groups variability?", c$unit)),
            div(class = "pill-group stacked mc", mc_radio("aovvar_q4", p$q4)), uiOutput("aovvar_v4"))
      )
    })
    
    output$aovvar_v1 <- renderUI({
      req(vb$checked); p <- vb$prob
      ok <- identical(input$aovvar_q1, as.character(p$q1$correct))
      verdict(ok, paste(if (!ok) paste0("Correct answer: ", p$q1$text[p$q1$correct], "<br>") else "",
                        sprintf("Between-groups variability reflects differences among the group means: how far each %s's mean %s is from the others.", p$ctx$grp, p$ctx$dv)))
    })
    output$aovvar_v2 <- renderUI({
      req(vb$checked); p <- vb$prob
      ok <- identical(input$aovvar_q2, as.character(p$q2$correct))
      verdict(ok, paste(if (!ok) paste0("Correct answer: ", p$q2$text[p$q2$correct], "<br>") else "",
                        sprintf("Within-groups variability reflects differences among %s who are all in the same %s group, caused by everything else about them.", p$ctx$unit, p$ctx$grp)))
    })
    output$aovvar_v3 <- renderUI({
      req(vb$checked); p <- vb$prob
      ok <- setequal(if (is.null(input$aovvar_q3)) character(0) else input$aovvar_q3, as.character(p$q3_key))
      verdict(ok, sprintf("Correct: %s and %s. These differ from person to person even within the same %s group, so they spread out scores inside each group. The %s defines the groups, so it is the same for everyone within a group, and %s is the same for everyone in the study.",
                          p$q3[p$q3_key[1]], p$q3[p$q3_key[2]], p$ctx$grp, p$ctx$grp, sub(" \\(.*", "", p$ctx$constant)))
    })
    output$aovvar_v4 <- renderUI({
      req(vb$checked); p <- vb$prob
      ok <- identical(input$aovvar_q4, as.character(p$q4$correct))
      verdict(ok, sprintf("The %s is what differs systematically from one group to another, so it is the main source of between-groups variability. Individual differences contribute to both types, but they are what make up within-groups variability.", p$ctx$grp))
    })
  }
  
  list(ui = aovvar_ui, css = css, server = server)
})
