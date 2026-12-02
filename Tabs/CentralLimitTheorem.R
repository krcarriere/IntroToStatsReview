# =====================================================================
# Central Limit Theorem skill check
# =====================================================================
clt_app <- local({
  # ==== Central Limit Theorem Skill Check =======================================
  
  clt_shapes <- c(
    "Unimodal and positively skewed", "Unimodal and negatively skewed", "Unimodal and symmetric",
    "Multimodal and positively skewed", "Multimodal and negatively skewed", "Multimodal and symmetric",
    "Normal"
  )
  
  clt_random_shape <- function() {
    sprintf("%s and %s", sample(c("Unimodal", "Multimodal"), 1),
            sample(c("positively skewed", "negatively skewed", "symmetric"), 1))
  }
  
  clt_new_problem <- function() {
    mu    <- sample(10:100, 1)
    sigma <- round(runif(1, 2, max(3, mu / 3)), 1)
    n     <- sample(15:40, 1)
    M     <- round(mu + rnorm(1, 0, sigma / sqrt(n)), 2)
    SD    <- round(sigma * runif(1, 0.8, 1.2), 2)
    pop_shape  <- clt_random_shape()
    samp_shape <- clt_random_shape()
    list(
      mu = mu, sigma = sigma, n = n, M = M, SD = SD,
      pop_shape = pop_shape, samp_shape = samp_shape,
      se = sigma / sqrt(n),
      dsm_shape = if (n >= 30) "Normal" else pop_shape,
      stem = sprintf(
        "You know that, in the population, a set of scores is %s with a mean of &mu; = %s and a standard deviation of &sigma; = %s. You collect a sample of %d people from this population, and the sample is %s and has a mean of M = %.2f and a standard deviation of SD = %.2f.",
        tolower(pop_shape), format(mu), format(sigma), n, tolower(samp_shape), M, SD
      )
    )
  }
  
  clt_mark <- function(label, ok, key) {
    tags$span(class = "clt-mark", style = paste0("color:", if (ok) ok_col else bad_col),
              paste0(if (ok) "✔ " else "✘ ", label,
                     if (!ok) paste0(" (correct: ", key, ")") else ""))
  }
  
  clt_num_ok <- function(ans, key, tol = 0.005) !is.na(ans) && abs(ans - key) <= tol
  
  clt_part <- function(id, spread_label) {
    fluidRow(
      column(3, numericInput(paste0(id, "_m"), "Mean", value = NA)),
      column(3, numericInput(paste0(id, "_s"), spread_label, value = NA)),
      column(6, selectInput(paste0(id, "_shape"), "Shape",
                            choices = c("Choose a shape..." = "", clt_shapes), width = "100%"))
    )
  }
  
  ui <- tagList(
      br(),
      div(class = "stem", uiOutput("clt_stem")),
      
      div(class = "qcard",
          h5("a) What is the mean, standard deviation, and shape of the population distribution?"),
          clt_part("clt_pop", "SD"),
          uiOutput("clt_va")
      ),
      
      div(class = "qcard",
          h5("b) What is the mean, standard deviation, and shape of the sample distribution?"),
          clt_part("clt_samp", "SD"),
          uiOutput("clt_vb")
      ),
      
      div(class = "qcard",
          h5("c) What is the mean, standard error, and shape of the distribution of sample means (note the sample size)?"),
          clt_part("clt_dsm", "SE"),
          uiOutput("clt_vc")
      ),
      
      actionButton("clt_check", "Check answers", class = "btn-secondary round-btn"),
      actionButton("clt_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .clt-note { line-height: 1.5; }
  ", ".app-clt")
  
  server <- function(input, output, session) {
    # ---- Central Limit Theorem ----
    clt <- reactiveValues(prob = clt_new_problem(), checked = FALSE)
    
    observeEvent(input$clt_new, {
      clt$prob    <- clt_new_problem()
      clt$checked <- FALSE
      for (id in c("clt_pop", "clt_samp", "clt_dsm")) {
        updateNumericInput(session, paste0(id, "_m"), value = NA)
        updateNumericInput(session, paste0(id, "_s"), value = NA)
        updateSelectInput(session, paste0(id, "_shape"), selected = "")
      }
    })
    
    observeEvent(input$clt_check, clt$checked <- TRUE)
    
    output$clt_stem <- renderUI(HTML(clt$prob$stem))
    
    output$clt_va <- renderUI({
      req(clt$checked)
      p <- clt$prob
      div(class = "clt-marks",
          clt_mark("Mean", clt_num_ok(input$clt_pop_m, p$mu), format(p$mu)),
          clt_mark("SD", clt_num_ok(input$clt_pop_s, p$sigma), format(p$sigma)),
          clt_mark("Shape", identical(input$clt_pop_shape, p$pop_shape), p$pop_shape))
    })
    
    output$clt_vb <- renderUI({
      req(clt$checked)
      p <- clt$prob
      div(class = "clt-marks",
          clt_mark("Mean", clt_num_ok(input$clt_samp_m, p$M), sprintf("%.2f", p$M)),
          clt_mark("SD", clt_num_ok(input$clt_samp_s, p$SD), sprintf("%.2f", p$SD)),
          clt_mark("Shape", identical(input$clt_samp_shape, p$samp_shape), p$samp_shape))
    })
    
    output$clt_vc <- renderUI({
      req(clt$checked)
      p <- clt$prob
      shape_why <- if (p$n >= 30) {
        sprintf("Because N = %d is at least 30, the distribution of sample means is normal regardless of the population's shape.", p$n)
      } else {
        sprintf("Because N = %d is less than 30, the distribution of sample means takes the shape of the population.", p$n)
      }
      tagList(
        div(class = "clt-marks",
            clt_mark("Mean", clt_num_ok(input$clt_dsm_m, p$mu), format(p$mu)),
            clt_mark("SE", clt_num_ok(input$clt_dsm_s, p$se, tol = 0.01), sprintf("%.2f", p$se)),
            clt_mark("Shape", identical(input$clt_dsm_shape, p$dsm_shape), p$dsm_shape)),
        div(class = "clt-note",
            HTML(sprintf("Mean = &mu; = %s. SE = &sigma; / &radic;N = %s / &radic;%d = %.2f. %s",
                         format(p$mu), format(p$sigma), p$n, p$se, shape_why)))
      )
    })
  }
  
  list(ui = ui, css = css, server = server)
})
