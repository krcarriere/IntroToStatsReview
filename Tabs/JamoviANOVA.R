# =====================================================================
# One-way ANOVA (jamovi output)
# =====================================================================
ja_app <- local({
  # ---- jamovi ANOVA -------------------------------------------------------
  ja_contexts <- list(
    list(dv = "Compet", what = "perceived competence", iv = "Actions of Partner", lv = c("Control", "Pure Honesty", "Amb. HD", "Paid to be Honest"),
         stem = "I hypothesized that someone who is honest to you at cost to themselves will be viewed as having more competence. I recruit participants and have them interact with someone who does one of 4 actions: Pure Honesty, Paid to be Honest, Unclear If Honest (Amb. HD), or a Control, where they say nothing. I analyzed whether reported competence differed by condition."),
    list(dv = "Integ", what = "perceived integrity", iv = "Actions of Partner", lv = c("Control", "Pure Honesty", "Amb. HD", "Paid to be Honest"),
         stem = "I hypothesized that someone who is honest to you at cost to themselves will be viewed as having more integrity. I recruit participants and have them interact with someone who does one of 4 actions: Pure Honesty, Paid to be Honest, Unclear If Honest (Amb. HD), or a Control, where they say nothing. I analyzed whether reported integrity differed by condition."),
    list(dv = "Trust", what = "perceived trust", iv = "Actions of Partner", lv = c("Control", "Pure Honesty", "Amb. HD", "Paid to be Honest"),
         stem = "I hypothesized that someone who is honest to you at cost to themselves will be viewed as having more trust. I recruit participants and have them interact with someone who does one of 4 actions: Pure Honesty, Paid to be Honest, Unclear If Honest (Amb. HD), or a Control, where they say nothing. I analyzed whether reported trust differed by condition."),
    list(dv = "Support", what = "support for unions", iv = "Union Type", lv = c("General", "Post Office", "Police", "Teacher"),
         stem = "I hypothesized that support for unions differs by the type of union that is in people's mind when asked if they support unions. I recruit participants and have them answer questions about one of four kinds of unions: unions generally, post office unions, police unions, and teacher unions. I analyzed whether reported support for unions differed by the type of union they were asked about.")
  )
  
  ja_new_problem <- function() {
    ctx <- sample(ja_contexts, 1)[[1]]; k <- 4
    repeat {
      n  <- sample(55:70, k)
      mu <- runif(1, 4.2, 5.4) + sample(c(0, runif(3, -.7, .8)))
      y  <- lapply(1:k, function(i) rnorm(n[i], mu[i], runif(1, 1.0, 1.3)))
      m  <- vapply(y, mean, numeric(1))
      ssw <- sum(vapply(1:k, function(i) sum((y[[i]] - m[i])^2), numeric(1)))
      gm  <- sum(n * m) / sum(n); ssb <- sum(n * (m - gm)^2)
      dfb <- k - 1; dfw <- sum(n) - k; msw <- ssw / dfw; Fv <- (ssb / dfb) / msw
      pF  <- pf(Fv, dfb, dfw, lower.tail = FALSE)
      pr  <- t(combn(k, 2))
      md  <- m[pr[, 1]] - m[pr[, 2]]; se <- sqrt(msw * (1 / n[pr[, 1]] + 1 / n[pr[, 2]]))
      tv  <- md / se; pb <- pmin(1, nrow(pr) * 2 * pt(-abs(tv), dfw))
      if (any(pb < .05) && any(pb > .10) && all(abs(pb - .05) > .004)) break
    }
    emm_se <- sqrt(msw / n); crit <- qt(.975, dfw)
    a_txt <- if (pF < .001) "< .001" else formatC(pF, format = "f", digits = 3)
    list(ctx = ctx, n = n, m = m, ssb = ssb, ssw = ssw, dfb = dfb, dfw = dfw, msb = ssb / dfb, msw = msw, F = Fv, pF = pF,
         pr = pr, md = md, se = se, t = tv, pb = pb, emm_se = emm_se, lo = m - crit * emm_se, hi = m + crit * emm_se,
         q1b = shuffle(sprintf("<em>p</em> %s, from the ANOVA table", ptxt(pF)),
                       c(sprintf("<em>F</em> = %s, from the ANOVA table", formatC(Fv, format = "f", digits = 3)),
                         sprintf("Mean Square = %s, from the ANOVA table", formatC(ssb / dfb, format = "f", digits = 3)),
                         sprintf("<em>p</em><sub>bonferroni</sub> %s, from the Post Hoc Tests table", ptxt(pb[1])))))
  }
  
  ja_ui <- tagList(
    br(),
    div(class = "stem", uiOutput("ja_stem")),
    div(class = "qcard jmv-wrap", uiOutput("ja_output")),
    uiOutput("ja_questions"),
    actionButton("ja_check", "Check answers", class = "btn-secondary round-btn"),
    actionButton("ja_new", "New problem", class = "btn-primary round-btn")
  )
  
  css <- scope_css("
    .pair-row { display: flex; gap: 16px; flex-wrap: wrap; align-items: flex-end; margin-bottom: 8px; }
    .pair-row .lbl { font-weight: bold; color: #582C83; min-width: 110px; }
  ", ".app-ja")
  
  server <- function(input, output, session) {
    # ---- jamovi ANOVA ----
    ja <- reactiveValues(prob = ja_new_problem(), checked = FALSE)
    observeEvent(input$ja_new, { ja$prob <- ja_new_problem(); ja$checked <- FALSE })
    observeEvent(input$ja_check, ja$checked <- TRUE)
    output$ja_stem <- renderUI(ja$prob$ctx$stem)
    output$ja_output <- renderUI({
      p <- ja$prob; c <- p$ctx; lv <- c$lv
      fp <- if (p$pF < .001) "< .001" else formatC(p$pF, format = "f", digits = 3)
      anova <- jtbl(paste("ANOVA -", c$dv), c("", "Sum of Squares", "df", "Mean Square", "F", "p"), list(
        tags$tr(td(c$iv, TRUE), td(f3(p$ssb)), td(p$dfb), td(f3(p$msb)), td(f3(p$F)), td(fp)),
        tags$tr(td("Residuals", TRUE), td(f3(p$ssw)), td(p$dfw), td(f3(p$msw)), td(""), td(""))))
      ph_rows <- lapply(seq_len(nrow(p$pr)), function(i) {
        a <- p$pr[i, 1]; first <- i == 1 || p$pr[i - 1, 1] != a
        tags$tr(td(if (first) lv[a] else "", TRUE), td("-", TRUE), td(lv[p$pr[i, 2]], TRUE),
                td(f3(p$md[i])), td(f3(p$se[i])), td(f3(p$dfw)), td(f3(p$t[i])), td(fp3(p$pb[i])))
      })
      posthoc <- jtbl(paste("Post Hoc Comparisons -", c$iv), c(c$iv, "", c$iv, "Mean Difference", "SE", "df", "t", "p<sub>bonferroni</sub>"),
                      ph_rows, "<em>Note</em>. Comparisons are based on estimated marginal means")
      emm <- jtbl(paste("Estimated Marginal Means -", c$iv), c(c$iv, "Mean", "SE", "95% CI Lower", "95% CI Upper"),
                  lapply(1:4, function(i) tags$tr(td(lv[i], TRUE), td(f3(p$m[i])), td(f3(p$emm_se[i])), td(f3(p$lo[i])), td(f3(p$hi[i])))))
      tagList(anova, div(class = "jmv-sec", "Post Hoc Tests"), posthoc, div(class = "jmv-sec", "Estimated Marginal Means"), emm)
    })
    output$ja_questions <- renderUI({
      p <- ja$prob; lv <- p$ctx$lv; ch <- c("Choose a group..." = "", setNames(as.character(1:4), lv))
      tagList(
        div(class = "qcard",
            h5(sprintf("1. Is there a significant difference in %s across the four groups (is the overall ANOVA significant)? Use α = .05.", p$ctx$what)),
            pill_radio("ja_sig", c("Yes", "No")),
            div(class = "sub-q", "Which number from the tables did you use to make this decision?"),
            div(class = "pill-group stacked mc", mc_radio("ja_num", p$q1b)),
            uiOutput("ja_v1")),
        div(class = "qcard",
            h5("2. Regardless of your answer to the previous question, use the Post Hoc Tests to identify 2 groups that significantly differ from each other. Report the means and standard errors for the groups that are different."),
            div(class = "pair-row",
                selectInput("ja_g1", "Group 1", ch, width = "200px"),
                numericInput("ja_m1", "Mean", NA, width = "120px"), numericInput("ja_s1", "SE", NA, width = "120px")),
            div(class = "pair-row",
                selectInput("ja_g2", "Group 2", ch, width = "200px"),
                numericInput("ja_m2", "Mean", NA, width = "120px"), numericInput("ja_s2", "SE", NA, width = "120px")),
            uiOutput("ja_v2")))
    })
    output$ja_v1 <- renderUI({
      req(ja$checked); p <- ja$prob; sig <- if (p$pF < .05) "Yes" else "No"
      fp <- if (p$pF < .001) "< .001" else sub("^0", "", formatC(p$pF, format = "f", digits = 3))
      tagList(
        div(class = "clt-marks",
            key_mark("Significant", identical(input$ja_sig, sig), sig),
            key_mark("Number used", identical(input$ja_num, as.character(p$q1b$correct)), "p from the ANOVA table")),
        div(class = "clt-note", HTML(sprintf("The overall ANOVA <em>p</em> %s is %s than &alpha; = .05, so the groups %s significantly differ overall. Use the <em>p</em> in the ANOVA table for this decision; the post hoc <em>p</em>-values compare specific pairs of groups.",
                                             ptxt(p$pF), if (p$pF < .05) "less" else "greater", if (p$pF < .05) "do" else "do not"))))
    })
    output$ja_v2 <- renderUI({
      req(ja$checked); p <- ja$prob; lv <- p$ctx$lv
      g <- suppressWarnings(as.integer(c(input$ja_g1, input$ja_g2)))
      sig_pairs <- which(p$pb < .05)
      list_txt <- paste(vapply(sig_pairs, function(i) sprintf("%s vs. %s (<em>p</em> %s)", lv[p$pr[i, 1]], lv[p$pr[i, 2]],
                                                              ptxt(p$pb[i])), character(1)), collapse = "; ")
      if (length(g) != 2 || anyNA(g) || g[1] == g[2])
        return(verdict(FALSE, paste("Pick two different groups. Significant pairs:", list_txt)))
      k <- which((p$pr[, 1] == min(g)) & (p$pr[, 2] == max(g)))
      ok_pair <- p$pb[k] < .05
      tagList(
        div(class = "clt-marks",
            key_mark("Pair differs", ok_pair, "see below"),
            key_mark(paste(lv[g[1]], "M"), num_ok(input$ja_m1, p$m[g[1]], 0.006), formatC(p$m[g[1]], format = "f", digits = 3)),
            key_mark(paste(lv[g[1]], "SE"), num_ok(input$ja_s1, p$emm_se[g[1]], 0.006), formatC(p$emm_se[g[1]], format = "f", digits = 3)),
            key_mark(paste(lv[g[2]], "M"), num_ok(input$ja_m2, p$m[g[2]], 0.006), formatC(p$m[g[2]], format = "f", digits = 3)),
            key_mark(paste(lv[g[2]], "SE"), num_ok(input$ja_s2, p$emm_se[g[2]], 0.006), formatC(p$emm_se[g[2]], format = "f", digits = 3))),
        div(class = "clt-note", HTML(paste0("Pairs with <em>p</em><sub>bonferroni</sub> &lt; .05: ", list_txt,
                                            ". Means and SEs come from the Estimated Marginal Means table."))))
    })
  }
  
  list(ui = ja_ui, css = css, server = server)
})
