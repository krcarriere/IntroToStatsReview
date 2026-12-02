# =====================================================================
# Shared machinery for the ANOVA table tabs (OneWayANOVA.R, TwoWayANOVA.R)
# Source this file BEFORE those two. It defines:
#   anova_env : algebra engine, cell/row builders, equation helpers,
#               page_ui/page_server (kept in their own environment so
#               names like quiz_card and page_ui never clash with the
#               t-test tabs)
#   anova_css : styles for any page with class "app-anova"
# =====================================================================
anova_env <- local({
  difficulties <- c("Medium", "Hard")
  
  # Number of blank table cells per design and difficulty. Hard also
  # withholds the design (levels, N) and asks students to work it out.
  # If a count can't produce a solvable table, the app drops one blank.
  blank_counts <- list(
    oneway  = list(Medium = 5:7,   Hard = 5:6),
    ow_within = list(Medium = 6:7, Hard = 6:7),
    between = list(Medium = 8:10,  Hard = 8:10),
    mixed   = list(Medium = 10:12, Hard = 10:12),
    within  = list(Medium = 11:13, Hard = 11:13)
  )
  
  # =====================================================================
  # Shared helpers
  # =====================================================================
  
  eff_size <- function() if (runif(1) < 0.5) runif(1, 0.35, 0.8) else runif(1, 0, 0.1)   # big or ~null
  main_eff <- function(k) sample(seq(-1, 1, length.out = k))
  int_eff  <- function(a, b) {                       # double-centered, unit-SD interaction
    m <- matrix(rnorm(a * b), a, b)
    m <- m - outer(rowMeans(m), colMeans(m), "+") + mean(m)
    m / sd(as.vector(m))
  }
  
  fmt_val  <- function(x, digits) if (digits == 0) as.character(round(x)) else formatC(x, format = "f", digits = digits)
  
  # =====================================================================
  # Algebra engine (shared by all ANOVA tables)
  # A cell has a label, true value, and display digits. Relations are
  #   sum:   lhs = rhs[1] + rhs[2] + ... + const
  #   ratio: a = b / c
  # Blank cells are filled by repeatedly solving any relation with exactly
  # one unknown, using the values students can see (rounded as displayed).
  # Relations are tried in listed order, so list the simplest ones first.
  # =====================================================================
  cell      <- function(label, val, digits) list(label = label, val = val, digits = digits)
  rel_sum   <- function(lhs, rhs, const = 0) list(type = "sum", lhs = lhs, rhs = rhs, const = const)
  rel_ratio <- function(a, b, c) list(type = "ratio", a = a, b = b, c = c)
  rel_peta  <- function(eta, ss, err) list(type = "peta", eta = eta, ss = ss, err = err)   # eta = ss / (ss + err)
  rel_vars  <- function(r) switch(r$type, sum = c(r$lhs, r$rhs), ratio = c(r$a, r$b, r$c), peta = c(r$eta, r$ss, r$err))
  
  solve_rel <- function(r, v, target, cells) {
    L  <- function(id) cells[[id]]$label
    fv <- function(id) fmt_val(v[[id]], cells[[id]]$digits)
    if (r$type == "sum") {
      k_lab <- if (r$const != 0) as.character(r$const)
      if (target == r$lhs) {
        raw  <- sum(unlist(v[r$rhs])) + r$const
        form <- paste(c(sapply(r$rhs, L), k_lab), collapse = " + ")
        nums <- paste(c(sapply(r$rhs, fv), k_lab), collapse = " + ")
      } else {
        others <- setdiff(r$rhs, target)
        raw  <- v[[r$lhs]] - sum(unlist(v[others])) - r$const
        form <- paste(c(L(r$lhs), sapply(others, L), k_lab), collapse = " &minus; ")
        nums <- paste(c(fv(r$lhs), sapply(others, fv), k_lab), collapse = " &minus; ")
      }
    } else if (r$type == "peta") {
      E <- L(r$eta); S <- L(r$ss); R <- L(r$err)
      if (target == r$eta) {
        raw <- v[[r$ss]] / (v[[r$ss]] + v[[r$err]])
        form <- sprintf("%s / (%s + %s)", S, S, R); nums <- sprintf("%s / (%s + %s)", fv(r$ss), fv(r$ss), fv(r$err))
      } else if (target == r$ss) {
        raw <- v[[r$eta]] * v[[r$err]] / (1 - v[[r$eta]])
        form <- sprintf("%s &times; %s / (1 &minus; %s)", E, R, E); nums <- sprintf("%s &times; %s / (1 &minus; %s)", fv(r$eta), fv(r$err), fv(r$eta))
      } else {
        raw <- v[[r$ss]] * (1 - v[[r$eta]]) / v[[r$eta]]
        form <- sprintf("%s &times; (1 &minus; %s) / %s", S, E, E); nums <- sprintf("%s &times; (1 &minus; %s) / %s", fv(r$ss), fv(r$eta), fv(r$eta))
      }
    } else {
      if (target == r$a) {
        raw <- v[[r$b]] / v[[r$c]]
        form <- paste(L(r$b), "/", L(r$c)); nums <- paste(fv(r$b), "/", fv(r$c))
      } else if (target == r$b) {
        raw <- v[[r$a]] * v[[r$c]]
        form <- paste(L(r$a), "&times;", L(r$c)); nums <- paste(fv(r$a), "&times;", fv(r$c))
      } else {
        raw <- v[[r$b]] / v[[r$a]]
        form <- paste(L(r$b), "/", L(r$a)); nums <- paste(fv(r$b), "/", fv(r$a))
      }
    }
    d   <- cells[[target]]$digits
    val <- round(raw, d)
    res <- if (d == 0 && abs(raw - val) > 1e-6) sprintf("%s &asymp; %s", fmt_val(raw, 2), fmt_val(val, 0))
    else fmt_val(val, d)
    list(val = val, text = sprintf("%s = %s = %s = <strong>%s</strong>", L(target), form, nums, res))
  }
  
  propagate <- function(cells, rels, hidden) {
    v <- lapply(cells, function(cl) round(cl$val, cl$digits))
    known <- setNames(!(names(cells) %in% hidden), names(cells))
    steps <- character(0)
    repeat {
      progress <- FALSE
      for (r in rels) {
        vars <- rel_vars(r); unk <- vars[!known[vars]]
        if (length(unk) != 1) next
        s <- solve_rel(r, v, unk, cells)
        v[[unk]] <- s$val; known[unk] <- TRUE
        steps <- c(steps, s$text); progress <- TRUE
        break   # restart so earlier (simpler) relations take priority
      }
      if (!progress) break
    }
    list(ok = all(known), v = v, steps = steps)
  }
  
  # Reject blank sets whose solution path drifts from the true values
  # through rounding (e.g., backing out MS from a small F)
  stable <- function(pr, cells, hidden) all(vapply(hidden, function(id) {
    tr <- cells[[id]]$val; d <- cells[[id]]$digits
    isTRUE(if (d == 0) pr$v[[id]] == round(tr) else abs(pr$v[[id]] - tr) <= 0.01 * abs(tr) + 10^-d)
  }, logical(1)))
  
  pick_hidden <- function(cells, rels, pool, m, forced = character(0)) {
    for (i in 1:500) {
      h  <- c(sample(pool, m), forced)
      pr <- propagate(cells, rels, h)
      if (pr$ok && stable(pr, cells, h)) return(list(hidden = h, steps = pr$steps))
    }
    if (m > 1) pick_hidden(cells, rels, pool, m - 1, forced) else stop("No solvable blank set found")
  }
  
  grade_cell <- function(x, cl) {
    if (is.null(x) || is.na(x)) return(FALSE)
    tr <- round(cl$val, cl$digits)
    if (cl$digits == 0) return(x == tr)
    abs(x - tr) <= max(1.5 * 10^-cl$digits, 0.015 * abs(tr))
  }
  
  # =====================================================================
  # Cell, row, and question builders shared by every design
  # =====================================================================
  ss_cell  <- function(sub, v) cell(sprintf("SS<sub>%s</sub>", sub), v, 2)
  df_cell  <- function(sub, v) cell(sprintf("df<sub>%s</sub>", sub), v, 0)
  ms_cell  <- function(sub, v) cell(sprintf("MS<sub>%s</sub>", sub), v, 2)
  f_cell   <- function(sub, v) cell(sprintf("<em>F</em><sub>%s</sub>", sub), v, 2)
  eta_cell <- function(sub, v) cell(sprintf("&eta;<sup>2</sup><sub>p, %s</sub>", sub), v, 3)
  
  # effects: named list (id -> list(sub, ss, df, err)) where err is the id
  # of the error term; adds SS/df/MS/F/eta cells and their relations
  twoway_effects <- function(cells, rels, effects, eta) {
    for (e in names(effects)) {
      x <- effects[[e]]; err <- x$err
      cells[[paste0("ms", e)]] <- ms_cell(x$sub, x$ss / x$df)
      cells[[paste0("f", e)]]  <- f_cell(x$sub, (x$ss / x$df) / (cells[[paste0("ss", err)]]$val / cells[[paste0("df", err)]]$val))
      rels <- c(rels, list(rel_ratio(paste0("f", e), paste0("ms", e), paste0("ms", err))))
      if (eta) {
        ss_err <- cells[[paste0("ss", err)]]$val
        cells[[paste0("eta", e)]] <- eta_cell(x$sub, x$ss / (x$ss + ss_err))
        rels <- c(rels, list(rel_peta(paste0("eta", e), paste0("ss", e), paste0("ss", err))))
      }
    }
    list(cells = cells, rels = rels)
  }
  
  effect_row <- function(label, e, p, eta) c(label, paste0("ss", e), paste0("df", e), paste0("ms", e),
                                             paste0("f", e), fmt_p(p), if (eta) paste0("eta", e))
  error_row  <- function(label, e, eta, ms = TRUE) c(label, paste0("ss", e), paste0("df", e),
                                                     if (ms) paste0("ms", e) else "", "", "", if (eta) "")
  twoway_hdr <- function(eta) c("", "Sum of Squares", "df", "Mean Square", "F", "p", if (eta) "&eta;&sup2;<sub>p</sub>")
  
  twoway_sig <- function(sc, p) list(
    list(q = sprintf("Was the main effect of %s significant?", sc$A$desc), p = p[1], name = sprintf("The main effect of %s", sc$A$desc)),
    list(q = sprintf("Was the main effect of %s significant?", sc$B$desc), p = p[2], name = sprintf("The main effect of %s", sc$B$desc)),
    list(q = sprintf("Was the %s &times; %s interaction significant?", sc$A$desc, sc$B$desc), p = p[3],
         name = sprintf("The %s &times; %s interaction", sc$A$desc, sc$B$desc))
  )
  
  lv_txt <- function(f) sprintf("%s (%s)", f$desc, paste(f$levels, collapse = ", "))
  
  # =====================================================================
  # Equation helpers (each tab builds its own equations list from these)
  # =====================================================================
  S  <- function(x, sub) sprintf("%s<sub>%s</sub>", x, sub)
  eq <- function(lhs, rhs) div(class = "eq", HTML(lhs), HTML(" = "), HTML(rhs))
  eq_sec  <- function(title, ...) div(class = "eq-sec", div(class = "eq-sec-title", HTML(title)), ...)
  eq_note <- function(txt) div(class = "eq-note", HTML(txt))
  peta    <- function(f, err) sprintf("%s / (%s + %s)", S("SS", f), S("SS", f), S("SS", err))
  ETA_P   <- function(sub) sprintf("&eta;<sup>2</sup><sub>p, %s</sub>", sub)
  
  eq_general <- function(err_txt) eq_sec("Every table",
                                         eq(S("MS", "Anything"), sprintf("%s / %s", S("SS", "Anything"), S("df", "Anything"))),
                                         eq(S("<em>F</em>", "Factor"), sprintf("%s / %s", S("MS", "Factor"), S("MS", "Error of that factor"))),
                                         eq_note(err_txt),
                                         eq_note("SS<sub>Total</sub> and df<sub>Total</sub> are the sums of every row above them. If you have all but one, solve for the missing piece using addition and subtraction."),
                                         eq_note("It does not make sense to calculate an effect size for error, since that is &ldquo;everything else that isn&rsquo;t explained by our science.&rdquo;")
  )
  eq_bench <- eq_sec("Effect size benchmarks (&eta;<sup>2</sup><sub>p</sub>)",
                     eq_note("Small: .01 &nbsp;&nbsp; Medium: .09 &nbsp;&nbsp; Large: .25"))
  
  # =====================================================================
  # Page module (generic: any make() returning the list above)
  # =====================================================================
  
  num_in <- function(ns, id) numericInput(ns(paste0("c_", id)), NULL, value = NA, step = "any", width = "105px")
  fb_out <- function(ns, id) uiOutput(ns(paste0("fb_", id)), inline = TRUE)
  blank  <- function(ns, id) div(class = "blank-in", num_in(ns, id), fb_out(ns, id))
  
  fb <- function(ok) if (ok) span(class = "fb ok", "✓") else span(class = "fb bad", "✗")
  
  source_table <- function(ns, ds) {
    td <- function(e, i) {
      if (i == 1) return(tags$td(class = "lbl", HTML(e)))
      if (!(e %in% names(ds$cells))) return(tags$td(HTML(e)))
      if (e %in% ds$hidden) return(tags$td(class = "blank", blank(ns, e)))
      cl <- ds$cells[[e]]
      tags$td(fmt_val(round(cl$val, cl$digits), cl$digits))
    }
    tags$div(
      tags$div(class = "jmv-table-title", HTML(ds$title)),
      tags$table(class = "jmv",
                 tags$thead(tags$tr(lapply(ds$hdr, function(h) tags$th(HTML(h))))),
                 tags$tbody(lapply(seq_along(ds$rows), function(r) {
                   row <- ds$rows[[r]]
                   tags$tr(class = if (r == length(ds$rows)) "total",
                           lapply(seq_along(row), function(i) td(row[i], i)))
                 }))
      )
    )
  }
  
  q_block <- function(title, body) div(class = "q", div(class = "q-title", HTML(title)), div(class = "q-body", body))
  
  quiz_card <- function(ns, ds) {
    extras <- intersect(names(ds$extra_q), ds$hidden)
    qs <- c(
      lapply(extras, function(id) list(ds$extra_q[[id]],
                                       div(class = "cell", span(class = "lbl-n", HTML(paste0(ds$cells[[id]]$label, ":"))), blank(ns, id)))),
      lapply(seq_along(ds$sig), function(i) list(
        sprintf("%s (use &alpha; = %s)", ds$sig[[i]]$q, fmt_a(ds$alpha)),
        div(class = "cell",
            selectInput(ns(paste0("sig", i)), NULL, choices = c("Choose..." = "", "Yes", "No"), width = "150px"),
            fb_out(ns, paste0("sig", i)))))
    )
    div(class = "quiz",
        div(class = "quiz-head", "Questions"),
        lapply(seq_along(qs), function(i) q_block(paste0(i, ". ", qs[[i]][[1]]), qs[[i]][[2]])),
        div(class = "quiz-foot",
            actionButton(ns("check"), "Check answers"),
            actionButton(ns("solve"), "Show solution"),
            uiOutput(ns("score"), inline = TRUE)),
        uiOutput(ns("solution"))
    )
  }
  
  # types: named choices for the Design selector; a value not in `makers` means "pick one at random"
  page_ui <- function(id, types, default) {
    ns <- NS(id)
    tagList(
      div(class = "ctrl-bar",
          actionButton(ns("new"), "New problem"),
          span("Design:"),
          radioButtons(ns("type"), NULL, choices = types, selected = default, inline = TRUE),
          span(class = "ctrl-sep"),
          span("Difficulty:"),
          selectInput(ns("diff"), NULL, choices = difficulties, selected = "Hard", width = "130px"),
          checkboxInput(ns("eta"), HTML("Include &eta;&sup2;<sub>p</sub>"), value = TRUE)
      ),
      tags$details(class = "eq-toggle",
                   tags$summary(span(class = "chev"), "Equations"),
                   uiOutput(ns("eqs"), class = "eq-body")),
      div(class = "stem", uiOutput(ns("stem"))),
      div(class = "jmv-results", uiOutput(ns("table"))),
      uiOutput(ns("quiz"))
    )
  }
  
  # makers: named list of problem generators; eqs: equations for each, with the same names
  page_server <- function(id, makers, eqs, default) moduleServer(id, function(input, output, session) {
    ns <- session$ns
    build <- function(type, diff = "Hard", eta = TRUE) {
      k <- if (type %in% names(makers)) type else sample(names(makers), 1)
      d <- makers[[k]](new_seed(), diff, eta); d$design <- k; d
    }
    ds <- reactiveVal(build(default))
    results  <- reactiveVal(NULL)
    show_sol <- reactiveVal(FALSE)
    
    regen <- function() {
      ds(build(input$type, input$diff, isTRUE(input$eta)))
      results(NULL); show_sol(FALSE)
    }
    observeEvent(input$new, regen())
    observeEvent(list(input$type, input$diff, input$eta), regen(), ignoreInit = TRUE)
    
    output$eqs   <- renderUI(eqs[[ds()$design]])
    output$stem  <- renderUI(HTML(ds()$stem))
    output$table <- renderUI(source_table(ns, ds()))
    output$quiz  <- renderUI(quiz_card(ns, ds()))
    
    observeEvent(input$check, {
      d <- ds()
      res <- lapply(setNames(d$hidden, d$hidden), function(h) grade_cell(input[[paste0("c_", h)]], d$cells[[h]]))
      for (i in seq_along(d$sig))
        res[[paste0("sig", i)]] <- identical(input[[paste0("sig", i)]], if (d$sig[[i]]$p < d$alpha) "Yes" else "No")
      results(res)
    })
    observeEvent(input$solve, show_sol(TRUE))
    
    for (k in c(unique(unlist(lapply(makers, function(m) names(m(1)$cells)))), paste0("sig", 1:3))) local({
      kk <- k
      output[[paste0("fb_", kk)]] <- renderUI({ res <- results(); if (!is.null(res[[kk]])) fb(res[[kk]]) })
    })
    
    output$score <- renderUI({
      res <- results(); if (is.null(res)) return(NULL)
      span(class = "score", sprintf("%d of %d correct", sum(unlist(res)), length(res)))
    })
    
    output$solution <- renderUI({
      if (!show_sol()) return(NULL)
      d <- ds()
      div(class = "solution",
          div(class = "sol-head", "Solution"),
          tags$ol(lapply(d$steps, function(s) tags$li(HTML(s)))),
          lapply(d$sig, function(x) {
            sig <- x$p < d$alpha
            p(HTML(sprintf("%s: <em>p</em> %s is %s &alpha; = %s, so it is <strong>%s</strong>.",
                           x$name, if (x$p < .001) "< .001" else paste("=", fmt_p(x$p)),
                           if (sig) "less than" else "greater than", fmt_a(d$alpha),
                           if (sig) "significant" else "not significant")))
          })
      )
    })
  })
  
  environment()
})

anova_css <- local({
  # =====================================================================
  # Styling
  # =====================================================================
  css <- '

  .ctrl-bar { display: flex; align-items: center; gap: 12px; padding: 10px 30px;
              background: #f2f2f2; border-bottom: 1px solid #d9d9d9; font-size: 13px; }
  .ctrl-bar .form-group, .ctrl-bar .checkbox { margin: 0; }
  .ctrl-bar .shiny-options-group { display: flex; gap: 14px; }
  .ctrl-bar .radio-inline, .ctrl-bar .form-check-inline { margin: 0 !important; }
  .ctrl-sep { width: 1px; height: 22px; background: #c8c8c8; margin: 0 6px; }
  .ctrl-bar .shiny-input-container { width: auto !important; }

  .stem { max-width: 900px; margin: 20px 30px 0 30px; font-size: 16px; line-height: 1.5;
          background: #f7f9fb; border-left: 5px solid #0b3d5c; border-radius: 6px; padding: 12px 18px; }

  .jmv-results { font-family: "Segoe UI", -apple-system, BlinkMacSystemFont, "Helvetica Neue", Helvetica, Arial, sans-serif;
                 color: #333333; background: #ffffff; padding: 24px 30px 0 30px; }
  .jmv-table-title { font-size: 16px; color: #333333; margin-bottom: 8px; }

  table.jmv { border-collapse: collapse; font-size: 15px; margin-bottom: 30px; }
  table.jmv thead th { font-weight: 400; text-align: center; white-space: nowrap; padding: 8px 18px;
                       border-top: 1px solid #333333; border-bottom: 1px solid #333333; }
  table.jmv tbody td { text-align: right; white-space: nowrap; padding: 7px 18px; vertical-align: middle; }
  table.jmv tbody tr:first-child td { padding-top: 14px; }
  table.jmv tbody tr:last-child td { padding-bottom: 14px; border-bottom: 2px solid #333333; }
  table.jmv tbody tr.total td { border-top: 1px solid #bbbbbb; }
  table.jmv td.lbl { text-align: left; }
  table.jmv td.blank { padding-top: 4px; padding-bottom: 4px; }

  .blank-in { display: inline-flex; align-items: center; gap: 4px; }
  .blank-in .form-group { margin: 0; }
  .blank-in .shiny-input-container { width: auto !important; }
  .blank-in input.form-control { width: 95px !important; text-align: right; background: #fffbea; border: 1px dashed #b08900; height: 30px; padding: 4px 8px; }

  .quiz { max-width: 900px; margin: 0 30px 40px 30px; border: 1px solid #d9e2ec; border-radius: 8px;
          overflow: hidden; font-family: "Helvetica Neue", Helvetica, Arial, sans-serif; color: #1f2933; }
  .quiz-head { background: linear-gradient(135deg, #0b3d5c 0%, #124a73 100%); color: #fff;
               padding: 14px 20px; font-size: 18px; font-weight: bold; }
  .q { border-top: 1px solid #d9e2ec; }
  .q-title { background: #f7f9fb; border-bottom: 1px solid #d9e2ec; padding: 10px 20px; font-weight: bold; color: #0b3d5c; }
  .q-body { padding: 14px 20px; }
  .cell { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; }
  .cell .form-group { margin: 0; }
  .cell .shiny-input-container { width: auto !important; }
  .cell .lbl-n { min-width: 40px; }
  .fb { font-size: 13px; font-weight: bold; padding: 2px 7px; border-radius: 4px; }
  .fb.ok  { background: #e6f4ea; color: #1e7b34; }
  .fb.bad { background: #fdecea; color: #922b21; }
  .quiz-foot { padding: 14px 20px; background: #f7f9fb; border-top: 1px solid #d9e2ec;
               display: flex; align-items: center; gap: 14px; }
  .score { font-weight: bold; color: #0b3d5c; }
  .solution { border-top: 1px solid #d9e2ec; padding: 14px 20px; }
  .sol-head { font-weight: bold; color: #0b3d5c; margin-bottom: 8px; }
  .solution li { margin-bottom: 6px; line-height: 1.5; }

  .eq-toggle { max-width: 900px; margin: 16px 30px 0 30px; border: 1px solid #d9e2ec; border-radius: 8px; overflow: hidden;
               font-family: "Helvetica Neue", Helvetica, Arial, sans-serif; }
  .eq-toggle > summary { list-style: none; cursor: pointer; user-select: none; background: #f7f9fb;
                         padding: 10px 20px; font-weight: bold; color: #0b3d5c; }
  .eq-toggle > summary::-webkit-details-marker { display: none; }
  .eq-toggle > summary:hover { background: #eef3f7; }
  .eq-toggle[open] > summary { border-bottom: 1px solid #d9e2ec; }
  .eq-toggle .chev { display: inline-block; width: 0; height: 0; margin-right: 10px; vertical-align: middle;
                     border-top: 5px solid transparent; border-bottom: 5px solid transparent;
                     border-left: 7px solid #0b3d5c; transition: transform 0.15s; }
  .eq-toggle[open] .chev { transform: rotate(90deg); }
  .eq-toggle:not([open]) > summary::after { content: " (click to show)"; font-weight: normal; color: #52606d; }
  .eq-toggle[open] > summary::after { content: " (click to hide)"; font-weight: normal; color: #52606d; }
  .eq-body { padding: 6px 20px 14px 20px; display: grid; grid-template-columns: 1fr 1fr; gap: 4px 30px; }
  .eq-sec { margin-top: 10px; }
  .eq-sec-title { font-weight: bold; color: #0b3d5c; margin-bottom: 4px; }
  .eq { font-family: "Cambria Math", "Times New Roman", serif; font-size: 16px; padding: 2px 0 2px 12px; }
  .eq-note { font-size: 13px; color: #52606d; padding: 2px 0 4px 12px; line-height: 1.45; }
  '
  
  css <- scope_css(css, ".app-anova")
  css
})
