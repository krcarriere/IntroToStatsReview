# =====================================================================
# Regression coefficients (jamovi output)
# A Shiny module, so the tab can appear in more than one menu:
#   UI:     rc_app$ui("some_id")      Server: rc_app$server("some_id")
# Use a different id for each copy.
# =====================================================================
rc_app <- local({
  # ---- jamovi regression coefficients ------------------------------------
  rc_dvs <- list(Benev = "benevolence", Integ = "integrity", Compet = "competence", Trust = "trust")
  rc_new_problem <- function() {
    dv <- sample(names(rc_dvs), 1)
    gl <- sample(c("Male", "Female or Other"))                 # gl[2] = reference level
    cl <- sample(c("Truly Being Honest", "Paid to Be Honest"))  # cl[2] = reference level
    b  <- c(runif(1, 3.6, 5.2), sample(c(-1, 1), 1) * runif(1, .05, .6), sample(c(-1, 1), 1) * runif(1, .3, 1.2),
            sample(c(-1, 1), 1) * runif(1, .1, .6))
    b  <- round(b, 3); se <- round(runif(4, .25, .55), 3); se[1] <- round(runif(1, .2, .3), 3)
    tv <- b / se; p <- 2 * pt(-abs(tv), 116)
    g_phrase <- function(g) if (g == "Male") "identifies as male" else sample(c("identifies as female", "identifies as non-binary"), 1)
    c_phrase <- function(cc) if (cc == "Paid to Be Honest") "is being paid to be honest" else "is truly being honest"
    combos <- expand.grid(g = 1:2, c = 1:2)                     # 2 = reference
    val <- function(g, cc) b[1] + b[2] * (g == 1) + b[3] * (cc == 1) + b[4] * (g == 1 & cc == 1)
    qs <- combos[sample(4), ][1:3, ]
    if (!any(qs$g == 1 & qs$c == 1)) qs[3, ] <- c(1, 1)         # always ask about the interaction cell
    qs <- lapply(seq_len(3), function(i) {
      g <- qs$g[i]; cc <- qs$c[i]
      list(text = sprintf("How much %s does your partner receive if the participant %s and meets someone who they find out %s?",
                          rc_dvs[[dv]], g_phrase(gl[g]), c_phrase(cl[cc])),
           key = val(g, cc), g = g, c = cc)
    })
    desc <- function(g, cc) sprintf("A participant who identifies as %s and meets someone who is %s",
                                    if (gl[g] == "Male") "male" else "female or other (e.g., non-binary)", tolower(cl[cc]))
    pred <- sample(setdiff(names(rc_dvs), dv), 1)
    sb <- round(c(runif(1, -2, 1.5), runif(1, .3, 1.3)), 3); sse <- round(c(runif(1, .1, .3), runif(1, .02, .06)), 3)
    xq <- sample(2:6, 1)
    list(dv = dv, gl = gl, cl = cl, b = b, se = se, t = tv, p = p, qs = qs,
         q1 = shuffle(desc(2, 2), c(desc(1, 2), desc(2, 1), desc(1, 1))[sample(3)]),
         pred = pred, sb = sb, sse = sse, xq = xq, q5 = sb[1] + sb[2] * xq)
  }
  
  rc_ui <- function(id) {
    ns <- NS(id)
    tagList(
    br(),
    div(class = "stem", uiOutput(ns("rc_stem"))),
    div(class = "qcard jmv-wrap", uiOutput(ns("rc_output"))),
    uiOutput(ns("rc_questions")),
    actionButton(ns("rc_check"), "Check answers", class = "btn-secondary round-btn"),
    actionButton(ns("rc_new"), "New problem", class = "btn-primary round-btn")
    )
  }
  
  css <- ""
  
  server <- function(id) moduleServer(id, function(input, output, session) {
    ns <- session$ns   # inputs created inside renderUI need the module prefix
    # ---- Regression coefficients ----
    rc <- reactiveValues(prob = rc_new_problem(), checked = FALSE)
    observeEvent(input$rc_new, { rc$prob <- rc_new_problem(); rc$checked <- FALSE
    for (id in c("rc_q2", "rc_q3", "rc_q4", "rc_q5")) updateNumericInput(session, id, value = NA) })
    observeEvent(input$rc_check, rc$checked <- TRUE)
    output$rc_stem <- renderUI({
      p <- rc$prob
      sprintf("I hypothesized that someone who is honest to you at cost to themselves will be viewed as having more %s. Participants interact with someone who does one of 2 actions: they are either Truly Being Honest with you, or they were Paid to be Honest with you. I also measure the participant's identified gender. I ask them to report how much %s they believe their partner has.",
              rc_dvs[[p$dv]], rc_dvs[[p$dv]])
    })
    output$rc_output <- renderUI({
      p <- rc$prob; gl <- p$gl; cl <- p$cl
      fp <- function(x) if (x < .001) "< .001" else formatC(x, format = "f", digits = 3)
      row <- function(lab, i, indent = FALSE) tags$tr(tags$td(class = "lbl", style = if (indent) "padding-left: 40px;", HTML(lab)),
                                                      td(f3(p$b[i])), td(f3(p$se[i])), td(f3(p$t[i])), td(fp(p$p[i])))
      hdr <- function(lab) tags$tr(tags$td(class = "lbl", lab), td(""), td(""), td(""), td(""))
      gtxt <- sprintf("%s – %s", gl[1], gl[2]); ctxt <- sprintf("%s – %s", cl[1], cl[2])
      t1 <- jtbl(paste("Model Coefficients -", p$dv), c("Predictor", "Estimate", "SE", "t", "p"), list(
        row("Intercept<sup>a</sup>", 1), hdr("Gender:"), row(gtxt, 2, TRUE), hdr("EMvHD:"), row(ctxt, 3, TRUE),
        hdr("Gender ∗ EMvHD:"), row(sprintf("(%s) ∗ (%s)", gtxt, ctxt), 4, TRUE)),
        "<sup>a</sup> Represents reference level")
      tagList(t1)
    })
    output$rc_questions <- renderUI({
      p <- rc$prob
      tagList(
        div(class = "qcard", h5("1. What kind of individual is represented in our intercept?"),
            div(class = "pill-group stacked mc", mc_radio(ns("rc_q1"), p$q1)), uiOutput(ns("rc_v1"))),
        lapply(1:3, function(i) div(class = "qcard", h5(sprintf("%d. %s", i + 1, p$qs[[i]]$text)),
                                    numericInput(ns(paste0("rc_q", i + 1)), NULL, NA, step = 0.001, width = "180px"), uiOutput(ns(paste0("rc_v", i + 1))))),
        div(class = "qcard",
            h5(sprintf("5. I also ran this regression, using a scale of %s (1-7) to predict reported %s. How much %s would we expect if they scored a %d on %s?",
                       rc_dvs[[p$pred]], rc_dvs[[p$dv]], rc_dvs[[p$dv]], p$xq, rc_dvs[[p$pred]])),
            div(class = "jmv-wrap", jtbl(paste("Model Coefficients -", p$dv), c("Predictor", "Estimate", "SE", "t", "p"), list(
              tags$tr(td("Intercept", TRUE), td(f3(p$sb[1])), td(f3(p$sse[1])), td(f3(p$sb[1] / p$sse[1])), td(fp3(2 * pt(-abs(p$sb[1] / p$sse[1]), 116)))),
              tags$tr(td(p$pred, TRUE), td(f3(p$sb[2])), td(f3(p$sse[2])), td(f3(p$sb[2] / p$sse[2])), td(fp3(2 * pt(-abs(p$sb[2] / p$sse[2]), 116))))))),
            numericInput(ns("rc_q5"), NULL, NA, step = 0.001, width = "180px"), uiOutput(ns("rc_v5"))))
    })
    output$rc_v1 <- renderUI({
      req(rc$checked); p <- rc$prob
      ok <- identical(input$rc_q1, as.character(p$q1$correct))
      verdict(ok, sprintf("%sThe intercept is the predicted score when every predictor is at its reference level: the level after the dash (%s for gender, %s for condition).",
                          if (!ok) paste0("Correct answer: ", p$q1$text[p$q1$correct], ".<br>") else "", p$gl[2], p$cl[2]))
    })
    for (i in 1:3) local({
      ii <- i
      output[[paste0("rc_v", ii + 1)]] <- renderUI({
        req(rc$checked); p <- rc$prob; q <- p$qs[[ii]]; b <- p$b
        terms <- c(b[1], if (q$g == 1) b[2], if (q$c == 1) b[3], if (q$g == 1 && q$c == 1) b[4])
        labs  <- c("intercept", if (q$g == 1) "gender", if (q$c == 1) "condition", if (q$g == 1 && q$c == 1) "interaction")
        expr <- paste0(sprintf("%.3f", terms[1]), paste0(ifelse(terms[-1] < 0, " &minus; ", " + "), sprintf("%.3f", abs(terms[-1])), collapse = ""))
        verdict(num_ok(input[[paste0("rc_q", ii + 1)]], q$key, 0.006),
                if (length(terms) == 1)
                  sprintf("This person is at the reference level of both predictors, so the answer is just the intercept: %.3f.", q$key)
                else sprintf("%s = %.3f. Start at the intercept and add each estimate whose level applies (%s).",
                             expr, q$key, paste(labs, collapse = ", ")))
      })
    })
    output$rc_v5 <- renderUI({
      req(rc$checked); p <- rc$prob
      verdict(num_ok(input$rc_q5, p$q5, 0.006), sprintf("Predicted %s = intercept + slope &times; score = %s + %.3f &times; %d = %.3f.",
                                                        rc_dvs[[p$dv]], sub("^-", "&minus;", sprintf("%.3f", p$sb[1])), p$sb[2], p$xq, p$q5))
    })
  })
  
  list(ui = rc_ui, css = css, server = server)
})
