# =====================================================================
# Table A-1 (normal curve areas)
# =====================================================================
za_app <- local({
  # ==== Table A-1 ===============================================================
  # Layout: 4 pages, each with a left and right block
  
  table_pages <- list(
    list(c(0.00, 0.29), c(0.30, 0.59)),
    list(c(0.60, 1.02), c(1.03, 1.45)),
    list(c(1.46, 1.87), c(1.88, 2.29)),
    list(c(2.30, 2.66), c(2.67, 2.99))
  )
  
  # Tiny normal-curve icons for the column headers, like the printed handout:
  # a line at the mean (0) and at z (1), shading either between them or the tail.
  mini_curve <- function(shade = c("mean_to_z", "tail")) {
    shade <- match.arg(shade)
    w <- 72; h <- 30; base <- 24; top <- 3
    px <- function(x) (x + 3.2) / 6.4 * w
    py <- function(x) base - dnorm(x) / dnorm(0) * (base - top)
    xs <- seq(-3.2, 3.2, length.out = 60)
    curve <- paste(sprintf("%.1f,%.1f", px(xs), py(xs)), collapse = " ")
    zc <- 1
    fx <- if (shade == "tail") seq(zc, 3.2, length.out = 25) else seq(0, zc, length.out = 25)
    fill <- paste(c(sprintf("%.1f,%.1f", px(fx[1]), base),
                    sprintf("%.1f,%.1f", px(fx), py(fx)),
                    sprintf("%.1f,%.1f", px(fx[length(fx)]), base)), collapse = " ")
    sprintf(paste0(
      '<svg width="%d" height="%d" viewBox="0 0 %d %d" style="display:block;margin:2px auto 3px;">',
      '<polygon points="%s" fill="rgba(255,255,255,.55)"/>',
      '<polyline points="%s" fill="none" stroke="#fff" stroke-width="1.3"/>',
      '<line x1="0" y1="%d" x2="%d" y2="%d" stroke="#fff" stroke-width="1"/>',
      '<line x1="%.1f" y1="%d" x2="%.1f" y2="%.1f" stroke="#fff" stroke-width="1"/>',
      '<line x1="%.1f" y1="%d" x2="%.1f" y2="%.1f" stroke="#fff" stroke-width="1"/>',
      '<text x="%.1f" y="%d" font-size="6.5" fill="#fff" text-anchor="middle">mean</text>',
      '<text x="%.1f" y="%d" font-size="6.5" fill="#fff" text-anchor="middle">Z</text>',
      '</svg>'),
      w, h, w, h, fill, curve, base, w, base,
      px(0), base, px(0), py(0), px(zc), base, px(zc), py(zc),
      px(0), h, px(zc) + 2, h)
  }
  
  z_header <- c(
    "Z",
    paste0(mini_curve("mean_to_z"), "% Mean to Z"),
    paste0(mini_curve("tail"), "% in Tail")
  )
  
  z_block <- function(rng) {
    z <- round(seq(rng[1], rng[2], by = 0.01), 2)
    data.frame(
      Z              = sub("^0", "", sprintf("%.2f", z)),
      `% Mean to Z`  = sprintf("%.2f", (pnorm(z) - 0.5) * 100),
      `% in Tail`    = sprintf("%.2f", pnorm(z, lower.tail = FALSE) * 100),
      check.names = FALSE
    )
  }
  
  page_label <- function(i) {
    r <- unlist(table_pages[[i]])
    sprintf("Page %d (%s to %s)", i,
            sub("^0", "", sprintf("%.2f", min(r))),
            sub("^0", "", sprintf("%.2f", max(r))))
  }
  
  ui <- tagList(
      br(),
      p(strong("Table A-1."), "Normal curve areas: percentage of the normal curve between",
        "the mean and the z-scores shown, and percentage of scores in the tail.",
        "The table lists positive z-scores only; the curve is symmetric, so for a",
        "negative z-score look up its absolute value."),
      div(class = "pill-group",
          radioButtons("za_page", NULL, inline = TRUE, width = "100%",
                       choices = setNames(seq_along(table_pages),
                                          sapply(seq_along(table_pages), page_label)))
      ),
      br(),
      fluidRow(class = "ztab",
               column(6, tableOutput("tab_left")),
               column(6, tableOutput("tab_right"))
      )
  )
  
  css <- scope_css("
    .ztab table { font-size: 0.95em; width: 100% !important; }
    .ztab th { background: #582C83; color: #fff; }
    .ztab th, .ztab td { text-align: center !important; padding: 3px 14px !important; }
    .ztab th { vertical-align: bottom !important; }
  ", ".app-za")
  
  server <- function(input, output, session) {
    # ---- Table A-1 ----
    output$tab_left  <- renderTable(z_block(table_pages[[as.integer(input$za_page)]][[1]]),
                                    striped = TRUE, bordered = TRUE,
                                    sanitize.colnames.function = function(x) z_header)
    output$tab_right <- renderTable(z_block(table_pages[[as.integer(input$za_page)]][[2]]),
                                    striped = TRUE, bordered = TRUE,
                                    sanitize.colnames.function = function(x) z_header)
  }
  
  list(ui = ui, css = css, server = server)
})
