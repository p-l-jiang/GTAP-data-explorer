## ---------------------------------------------------------------------------
##  GTAP HAR Explorer
##
##  A browser-based replacement for ViewHAR / the copy-and-paste-into-Excel
##  workflow. Reads GEMPACK header-array files with HARr, labels everything in
##  plain language, and builds the derived aggregates an economist actually
##  wants to see (gross output, gross value added, GDP from both sides,
##  effective tariff rates, trade intensities).
##
##  Run with:  shiny::runApp("gtap-explorer")
##  Point it at up to three folders of files in the first tab, one per database.
## ---------------------------------------------------------------------------

library(shiny)
library(DT)
library(ggplot2)

HAS_PLOTLY  <- requireNamespace("plotly",  quietly = TRUE)
HAS_OPENXLSX <- requireNamespace("openxlsx", quietly = TRUE)

for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

if (!requireNamespace("HARr", quietly = TRUE)) {
  stop("Package HARr is required. Install with:\n",
       "  install.packages('HARr')  # or\n",
       "  remotes::install_github('mivanic/HARr')")
}

VALUE_NOTE <- "Values are in the units of the database itself: US$ million unless stated otherwise."

## --- Small presentation helpers --------------------------------------------

## Interactive plots: plotly gives hover values on every point. If plotly is
## not installed the app still runs, just with static plots.
iplotOutput <- function(id, height = "420px") {
  if (HAS_PLOTLY) plotly::plotlyOutput(id, height = height) else plotOutput(id, height = height)
}

renderIPlot <- function(expr, env = parent.frame(), quoted = FALSE,
                        tooltip = c("x", "y", "colour", "text")) {
  ## `env` MUST be forced here, while this call is still on the stack.
  ## Leaving it as a lazy default and forcing it later (at render time) would
  ## resolve parent.frame() against whatever frame happens to be executing
  ## then, not the server function, and every server-local reactive would
  ## look like an undefined function.
  fn <- if (quoted) expr else substitute(expr)
  force(env)
  force(tooltip)
  build <- function() eval(fn, env)

  if (HAS_PLOTLY) {
    plotly::renderPlotly({
      p <- build()
      req(!is.null(p))
      gp <- suppressWarnings(plotly::ggplotly(p, tooltip = tooltip))
      plotly::config(
        plotly::layout(gp, hovermode = "closest",
                       legend = list(orientation = "h", y = -0.15)),
        displaylogo = FALSE,
        modeBarButtonsToRemove = list("lasso2d", "select2d"))
    })
  } else {
    shiny::renderPlot({
      p <- build()
      req(!is.null(p))
      p
    })
  }
}


## Number of decimals to show, per column, so that money and percentages do
## not get the same treatment.
dt_digits <- function(df, money = 0, pct = 2) {
  vapply(names(df), function(n) {
    if (grepl("\\(%\\)|per cent|percent|%|rate|share|intensity", n, ignore.case = TRUE)) pct
    else money
  }, numeric(1))
}

dt_table <- function(df, digits = 1, page = 15, filter = "top", title = NULL,
                     fname = "gtap_extract", per_col = FALSE, state = TRUE) {
  if (is.null(df) || !nrow(df)) {
    return(DT::datatable(data.frame(Message = "Nothing to show yet."),
                         rownames = FALSE, options = list(dom = "t")))
  }
  num <- names(df)[vapply(df, is.numeric, logical(1))]
  tab <- DT::datatable(
    df, rownames = FALSE, filter = filter, extensions = c("Buttons", "FixedHeader"),
    caption = title, class = "compact stripe hover row-border",
    options = list(pageLength = page, scrollX = TRUE, dom = "Blfrtip",
                   lengthMenu = c(10, 15, 25, 50, 100, 250, -1),
                   fixedHeader = TRUE,
                   stateSave = state, stateDuration = -1,
                   buttons = list(
                     list(extend = "copy", text = "Copy"),
                     list(extend = "csv", filename = fname, title = NULL),
                     list(extend = "excel", filename = fname, title = NULL),
                     list(extend = "colvis", text = "Columns")))
  )
  if (length(num)) {
    if (per_col) {
      d <- dt_digits(df)
      for (k in unique(d[num])) {
        cols <- num[d[num] == k]
        tab <- DT::formatRound(tab, columns = cols, digits = k, mark = ",")
      }
    } else {
      tab <- DT::formatRound(tab, columns = num, digits = digits, mark = ",")
    }
  }
  tab
}

bar_chart <- function(labels, values, title = "", xlab = "", n = 20, flip = TRUE) {
  blank <- ggplot() + theme_void() + labs(title = title)
  if (is.null(values) || !length(values)) return(blank)
  labels <- make.unique(as.character(labels))
  ok <- is.finite(values)
  labels <- labels[ok]; values <- values[ok]
  if (!length(values)) return(blank)
  ord <- order(-abs(values))
  keep <- utils::head(ord, n)
  df <- data.frame(x = factor(labels[keep], levels = rev(labels[keep][order(values[keep])])),
                   y = values[keep])
  df$text <- paste0(df$x, ": ", formatC(df$y, format = "f", big.mark = ",", digits = 2))
  p <- ggplot(df, aes(x = x, y = y, fill = y > 0, text = text)) +
    geom_col(width = 0.75) +
    scale_fill_manual(values = c(`TRUE` = "#2c6e91", `FALSE` = "#b5442e"), guide = "none") +
    labs(title = title, x = NULL, y = xlab) +
    theme_minimal(base_size = 13) +
    theme(panel.grid.major.y = element_blank())
  if (flip) p <- p + coord_flip()
  p
}

heat_map <- function(m, title = "", legend = "", row_role = "Exporter", col_role = "Importer") {
  if (is.null(m)) return(NULL)
  df <- data.frame(v = as.vector(m))
  rl <- make.unique(pretty_elems(rownames(m), row_role))
  cl <- make.unique(pretty_elems(colnames(m), col_role))
  df$row <- factor(rep(rl, times = ncol(m)), levels = rev(rl))
  df$col <- factor(rep(cl, each = nrow(m)), levels = cl)
  df$text <- paste0(df$row, " \u2192 ", df$col, ": ",
                    formatC(df$v, format = "f", big.mark = ",", digits = 2))
  ggplot(df, aes(x = col, y = row, fill = v, text = text)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    scale_fill_gradient(low = "#f2f6f8", high = "#1f4f68", na.value = "grey92") +
    labs(title = title, x = paste0(col_role, " \u2192"), y = row_role, fill = legend) +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank())
}

## Build one selectize filter per dimension of a header. `prev` is a named
## list of previously chosen values keyed by role, so that switching variable
## or solution file keeps the region and sector you were already looking at.
filter_ui <- function(prefix, x, code, max_default = 25, prev = NULL) {
  roles <- dim_roles(x, code)
  dn <- dimnames(x)
  if (is.null(dn)) dn <- lapply(dim(x), function(n) as.character(seq_len(n)))
  big <- prod(dim(x)) > 2e5
  do.call(tagList, lapply(seq_along(roles), function(k) {
    els <- as.character(dn[[k]] %||% seq_len(dim(x)[k]))
    sel <- if (big && length(els) > max_default) els[seq_len(max_default)] else els
    ## solution files carry a subtotal dimension: default to the total column
    if (grepl("subtotal", tolower(roles[k]))) {
      tot <- els[grepl("^total$", tolower(els))]
      sel <- if (length(tot)) tot[1] else els[length(els)]
    }
    ## carry forward what the user had chosen for a dimension of this role
    keep <- prev[[roles[k]]]
    if (!is.null(keep)) {
      keep <- intersect(keep, els)
      if (length(keep)) sel <- keep
    }
    selectizeInput(paste0(prefix, k), roles[k],
                   choices = elem_choices(els, roles[k]), selected = sel,
                   multiple = TRUE, width = "100%",
                   options = list(plugins = list("remove_button"),
                                  placeholder = "type to search"))
  }))
}

## Harvest the current filter selections, keyed by role, for the next render.
collect_filters <- function(roles, input, prefix) {
  out <- list()
  for (k in seq_along(roles)) {
    v <- input[[paste0(prefix, k)]]
    if (!is.null(v) && length(v)) out[[roles[k]]] <- v
  }
  out
}

apply_filters <- function(df, roles, input, prefix) {
  for (k in seq_along(roles)) {
    keep <- input[[paste0(prefix, k)]]
    if (!is.null(keep) && length(keep)) df <- df[df[[roles[k]]] %in% keep, , drop = FALSE]
  }
  df
}

## ---------------------------------------------------------------------------
##  Databases
## ---------------------------------------------------------------------------

## The app holds up to three databases side by side, each one a folder of HAR
## files. Database 1 is the working database that every analysis tab reads;
## databases 2 and 3 are optional and exist so that one database can be held
## against another - a different vintage, a different aggregation, or the
## updated database a simulation wrote.
DB_N <- 3L

db_title <- function(k) paste("Database", k)

## Where a database's parts sit in rv. Database 1 is unsuffixed, so every tab
## written against rv$dat, rv$sets and rv$prm keeps reading the working one.
db_key <- function(k, part) if (k == 1L) part else paste0(part, k)

## Input and output ids are suffixed for all three, including the first.
db_id <- function(k, what) paste0(what, k)

## Folder to open a database from at startup, if the environment names one.
db_env_dir <- function(k) {
  Sys.getenv(if (k == 1L) "GTAP_DATA_DIR" else paste0("GTAP_DATA_DIR_", k),
             unset = if (k == 1L) "data" else "")
}

## One folder panel. All three are identical apart from the wording, which is
## the point: a database is a folder of HAR files, whichever slot it goes in.
db_panel <- function(k) {
  wellPanel(
    h4(if (k == 1L) db_title(k) else paste0(db_title(k), " (optional)")),
    p(class = "small-note",
      if (k == 1L)
        "The working database. Every analysis tab reads this one."
      else
        paste("A further folder, held alongside database 1 for comparison:",
              "another vintage, another aggregation, or the updated database",
              "a simulation wrote.")),
    textInput(db_id(k, "dir"), "Folder containing the HAR files",
              value = db_env_dir(k), width = "100%"),
    actionButton(db_id(k, "scan"), "Scan folder", class = "btn-primary"),
    br(), br(),
    uiOutput(db_id(k, "dir_assign"))
  )
}

## File choices for the header browser: every part of every database.
hb_file_choices <- function() {
  parts <- c("Base data" = "dat", "Sets" = "sets", "Parameters" = "prm")
  stats::setNames(
    lapply(seq_len(DB_N), function(k) vapply(parts, function(p) db_key(k, p), "")),
    vapply(seq_len(DB_N), db_title, ""))
}

## ---------------------------------------------------------------------------
##  UI
## ---------------------------------------------------------------------------

ui <- navbarPage(
  title = "GTAP HAR Explorer",
  id = "nav",
  header = tags$head(tags$style(HTML("
      .navbar-default { background-color:#1f4f68; border-color:#1f4f68; }
      .navbar-default .navbar-brand, .navbar-default .navbar-nav > li > a { color:#ffffff; }
      .navbar-default .navbar-nav > .active > a { background-color:#153a4d; color:#fff; }
      body { font-size: 14px; }
      .well { background-color:#f7f9fa; }
      .small-note { color:#666; font-size:12px; }
      .warn-note { color:#8a3b28; font-size:12px; background:#fbe6df;
                   border-left:3px solid #b5442e; padding:6px 8px; margin-top:6px; }
  "))),

  ## ---- 1. Load -------------------------------------------------------------
  tabPanel(
    "Load data",
    fluidRow(
      column(
        5,
        do.call(tagList, lapply(seq_len(DB_N), db_panel))
      ),
      column(
        7,
        h4("What is loaded"),
        verbatimTextOutput("load_status"),
        hr(),
        h4("Headers found in the database 1 base data"),
        p(class = "small-note",
          "Long names come from the file itself where GEMPACK stored them; the plain-language",
          " labels and dimension roles come from the built-in dictionary."),
        DT::dataTableOutput("header_index")
      )
    )
  ),

  ## ---- 1b. RunDynam run ----------------------------------------------------
  tabPanel(
    "RunDynam run",
    fluidRow(
      column(
        5,
        wellPanel(
          textInput("rd_dir", "RunDynam results folder",
                    value = Sys.getenv("GTAP_RUN_DIR", unset = ""), width = "100%"),
          actionButton("rd_scan", "Index folder", class = "btn-primary"),
          hr(),
          checkboxInput("rd_check", "Also run the accounting identities on each year", TRUE),
          actionButton("rd_build", "Build levels panel from the updated databases",
                       class = "btn-success"),
          hr(),
          selectInput("rd_sol_case", "Solution files to load",
                      c("Policy run only" = "Policy", "Rerun only" = "Rerun",
                        "Base only" = "Base", "All three runs" = "All")),
          actionButton("rd_load_sol", "Load solutions into the results tab"),
          p(class = "small-note",
            "Indexing reads nothing. Building the panel opens every updated",
            " database in turn and discards it again, so a long run does not sit",
            " in memory.")
        )
      ),
      column(
        7,
        h4("Run provenance"),
        p(class = "small-note",
          "RunDynam writes three streams. The stream name gains a segment at each",
          " stage, so bs1b is the base, bs1b-br1r the rerun, and bs1b-br1r-pl1p the",
          " policy run. The policy result is the deviation of the policy run from",
          " the rerun, not from the base."),
        verbatimTextOutput("rd_hist")
      )
    ),
    hr(),
    h4("Files found"),
    DT::dataTableOutput("rd_files"),
    hr(),
    h4("Levels across the projection"),
    fluidRow(
      column(4, uiOutput("rd_ind_ui")),
      column(5, uiOutput("rd_reg_ui")),
      column(3, br(), checkboxInput("rd_free_y", "Free vertical scales", TRUE))
    ),
    iplotOutput("rd_path_plot", "460px"),
    hr(),
    h4("Policy deviation: policy run less rerun"),
    iplotOutput("rd_dev_plot", "420px"),
    br(),
    DT::dataTableOutput("rd_dev_tbl"),
    hr(),
    h4("Accounting identities, year by year"),
    p(class = "small-note",
      "Each updated database re-checked against the same identities as the base",
      " data. A run that drifts here is telling you something about the closure or",
      " the shocks before you look at a single result."),
    DT::dataTableOutput("rd_qa")
  ),

  ## ---- Analysis tabs mirroring the results workbook -------------------------
  navbarMenu(
    "Scenario analysis",

    tabPanel(
      "Sectoral GDP",
      fluidRow(
        column(3, uiOutput("sg_case_ui"), uiOutput("sg_region_ui")),
        column(3, uiOutput("sg_window_ui"), uiOutput("sg_db_ui")),
        column(3, uiOutput("sg_basis_ui")),
        column(3, br(), downloadButton("sg_dl", "Download workbook (.xlsx)"),
               br(), br(),
               p(class = "small-note",
                 "The reporting window is the set of years both runs have",
                 " solutions for. The chain starts from the database for the",
                 " year before it opens."))
      ),
      htmlOutput("sg_status"),
      hr(),
      tabsetPanel(
        tabPanel(
          "Results",
          br(),
          p(class = "small-note",
            "Average change over the window in output, intermediate inputs and",
            " gross value added, by activity. Levels are US$ million; the",
            " percentage columns are the average change over the average",
            " reference level."),
          DT::dataTableOutput("sg_tbl"),
          br(),
          fluidRow(
            column(6, iplotOutput("sg_plot_gva", "560px")),
            column(6, iplotOutput("sg_plot_pct", "560px")))
        ),
        tabPanel(
          "Year by year",
          br(),
          p(class = "small-note",
            "The chained levels behind a single row, so any figure in the",
            " results table can be traced back to its inputs."),
          fluidRow(column(4, uiOutput("sg_act_ui"))),
          DT::dataTableOutput("sg_detail"),
          br(),
          iplotOutput("sg_detail_plot", "420px")
        ),
        tabPanel(
          "Base-year levels",
          br(),
          p(class = "small-note",
            "The levels the whole calculation is anchored to, with every",
            " candidate definition side by side. Compare these against column L",
            " of the workbook's Sectoral GDP sheet: if the output column",
            " matches under MAKB, the app and the spreadsheet are starting from",
            " the same place, and everything downstream follows."),
          DT::dataTableOutput("sg_base_tbl")
        ),
        tabPanel(
          "GVA to GDP",
          br(),
          p(class = "small-note",
            "The sum of sectoral value added will not equal the national GDP",
            " change, and should not: GDP at market prices is value added plus",
            " net taxes on products. This reads the updated databases for both",
            " runs and shows where the difference sits. Levels are nominal,",
            " averaged over the window."),
          actionButton("sg_bridge_go", "Build the bridge", class = "btn-primary"),
          br(), br(),
          DT::dataTableOutput("sg_bridge"),
          br(),
          iplotOutput("sg_bridge_plot", "420px"),
          hr(),
          h4("Tax variables in the loaded solutions"),
          p(class = "small-note",
            "Which variables the model writes for the tax side. Names differ",
            " between TABLO versions, so these are read from the file rather",
            " than assumed."),
          DT::dataTableOutput("sg_taxvars")
        ),
        tabPanel(
          "Checks",
          br(),
          p(class = "small-note",
            "Each row independently recomputes something the results table",
            " asserts. Anything marked Review is worth resolving before the",
            " figures are quoted."),
          DT::dataTableOutput("sg_checks")
        )
      )
    ),

    ## Ontario conversion: national results for Canada -> Ontario (R/ontario.R)
    tabPanel(
      "Ontario conversion",
      fluidRow(
        column(3, uiOutput("on_case_ui"),
               textInput("on_region", "GTAP region holding the results", "Canada")),
        column(3, uiOutput("on_window_ui"), uiOutput("on_db_ui")),
        column(3, uiOutput("on_year_ui"),
               checkboxInput("on_refresh", "Download Statistics Canada data again", FALSE)),
        column(3, br(), actionButton("on_go", "Run the conversion", class = "btn-primary"),
               br(), br(), downloadButton("on_dl", "Results (.xlsx)"),
               br(), br(), downloadButton("on_dl_wb", "Filled Excel workbook (.xlsx)"))
      ),
      p(class = "small-note",
        "Each Ontario industry takes the per-cent change of its Canadian GTAP sector:",
        " GDP from the average change in gross value added over the window, jobs from",
        " the change in labour (qes) at its end. Ontario's own GDP and employment by",
        " industry come from Statistics Canada (cached in ontario/statcan-cache/). The",
        " concordances are the CSV files in ontario/. See docs/ONTARIO_CONVERSION.md."),
      htmlOutput("on_status"),
      hr(),
      tabsetPanel(
        tabPanel("Summary", br(), DT::dataTableOutput("on_summary"), br(),
                 h4("National GDP against the sum of industries"),
                 p(class = "small-note",
                   "The totals above are GDP at basic prices, the sum of the industries.",
                   " GTAP's qgdp is GDP at market prices and also counts taxes on products",
                   " (sales taxes, tariffs), which belong to no industry. The gap is that,",
                   " not an error: see docs/GDP_TOTALS.md."),
                 DT::dataTableOutput("on_memo")),
        tabPanel("GDP by sector", br(), DT::dataTableOutput("on_gdp_sector"), br(),
                 iplotOutput("on_gdp_plot", "620px")),
        tabPanel("GDP by NAICS industry", br(), DT::dataTableOutput("on_gdp_naics")),
        tabPanel("Jobs by sector", br(), DT::dataTableOutput("on_jobs_group"), br(),
                 iplotOutput("on_jobs_plot", "620px")),
        tabPanel("Jobs by NAICS industry", br(), DT::dataTableOutput("on_jobs_lines")),
        tabPanel("Canada (GTAP)", br(),
                 p(class = "small-note", "The GTAP results for Canada that drive the conversion. US$ million."),
                 DT::dataTableOutput("on_canada")),
        tabPanel("Checks", br(), DT::dataTableOutput("on_checks"))
      )
    ),

    tabPanel(
      "Forecasts",
      fluidRow(
        column(3, uiOutput("fc_var_ui")),
        column(3, uiOutput("fc_window_ui")),
        column(3, uiOutput("fc_item_ui")),
        column(3, br(), checkboxInput("fc_index", "Index to the first year (= 100)", FALSE))
      ),
      p(class = "small-note",
        "Level paths by scenario, chained from the base-year database. This is",
        " the shape of the workbook's level forecast sheets."),
      iplotOutput("fc_plot", "480px"),
      br(),
      h4("Deviation from the reference run"),
      iplotOutput("fc_dev_plot", "420px"),
      br(),
      DT::dataTableOutput("fc_tbl")
    ),

    tabPanel(
      "Variable panel",
      fluidRow(
        column(3, uiOutput("vp_var_ui")),
        column(3, uiOutput("vp_region_ui")),
        column(3, selectInput("vp_mode", "Show",
                              c("Year on year" = "yoy", "Cumulative" = "cum"))),
        column(3, br(), downloadButton("vp_dl", "Download CSV"))
      ),
      p(class = "small-note",
        "Any solution variable, every run, every year, in one table. Year-on-year",
        " percentage changes compound rather than add, which is what the",
        " cumulative option does."),
      iplotOutput("vp_plot", "480px"),
      br(),
      DT::dataTableOutput("vp_tbl")
    )
  ),

  ## ---- 2. Overview ---------------------------------------------------------
  tabPanel(
    "Overview",
    fluidRow(column(12,
      h4("Regional accounts"),
      p(class = "small-note", VALUE_NOTE),
      DT::dataTableOutput("macro_tbl"))),
    hr(),
    fluidRow(
      column(6, iplotOutput("plot_gdp", "420px")),
      column(6, iplotOutput("plot_open", "420px"))
    ),
    hr(),
    fluidRow(column(12,
      h4("GDP from both sides of the accounts"),
      p(class = "small-note",
        "Expenditure GDP is consumption plus investment plus net exports. The second block",
        " builds the same total from gross value added at producers' prices plus each",
        " category of net product tax. The discrepancy column should be zero up to the",
        " single-precision rounding of the HAR format."),
      DT::dataTableOutput("gdp_tbl")))
  ),

  ## ---- 3. Region profile ---------------------------------------------------
  tabPanel(
    "Region profile",
    fluidRow(column(4, uiOutput("region_ui")),
             column(8, uiOutput("region_cards"))),
    hr(),
    tabsetPanel(
      tabPanel("Industries",
               br(),
               p(class = "small-note",
                 "Gross output is the column sum of the MAKE matrix at supply prices, which",
                 " equals total production cost. Gross value added is the primary factor bill",
                 " at agents' prices."),
               DT::dataTableOutput("act_tbl"),
               br(), iplotOutput("plot_gva", "480px")),
      tabPanel("Commodities",
               br(),
               DT::dataTableOutput("comm_tbl"),
               br(),
               fluidRow(column(6, iplotOutput("plot_expint", "460px")),
                        column(6, iplotOutput("plot_tariff", "460px")))),
      tabPanel("Primary factors",
               br(), DT::dataTableOutput("fac_tbl"),
               br(), iplotOutput("plot_fac", "360px")),
      tabPanel("Trade partners",
               br(), DT::dataTableOutput("partner_tbl"),
               br(), DT::dataTableOutput("product_tbl"))
    )
  ),

  ## ---- 4. Sector across regions -------------------------------------------
  tabPanel(
    "Sector across regions",
    fluidRow(
      column(4, uiOutput("sector_ui")),
      column(4, selectInput("sector_basis", "Basis",
                            c("Commodity (COMM)" = "comm", "Activity (ACTS)" = "acts"))),
      column(4, br(), p(class = "small-note",
                        "Commodities are what is sold; activities are what industries do.",
                        " In the v7 data structure they are linked by the MAKE matrix."))
    ),
    DT::dataTableOutput("sector_tbl"),
    br(),
    fluidRow(column(6, iplotOutput("plot_sec_out", "420px")),
             column(6, iplotOutput("plot_sec_trade", "420px")))
  ),

  ## ---- 5. Bilateral trade --------------------------------------------------
  tabPanel(
    "Bilateral trade",
    fluidRow(
      column(4, uiOutput("bt_comm_ui")),
      column(4, selectInput("bt_measure", "Measure", c(
        "Exports, FOB" = "vfob",
        "Imports, CIF" = "vcif",
        "Exports at basic prices" = "vxsb",
        "Imports at domestic prices" = "vmsb",
        "Import duty collected" = "tfrv",
        "Export tax collected" = "xtrv",
        "Applied tariff rate (%)" = "rate_tariff",
        "Export tax rate (%)" = "rate_exptax",
        "Freight margin (% of FOB)" = "rate_margin"))),
      column(4, br(), checkboxInput("bt_log", "Shade heat map on a log scale", FALSE))
    ),
    iplotOutput("bt_heat", "520px"),
    hr(),
    fluidRow(
      column(7, h4("Matrix: rows export, columns import"), DT::dataTableOutput("bt_matrix")),
      column(5, h4("Largest flows"), DT::dataTableOutput("bt_top"))
    )
  ),

  ## ---- 6. Parameters -------------------------------------------------------
  tabPanel(
    "Parameters",
    fluidRow(column(12,
      h4("Behavioural parameters"),
      p(class = "small-note",
        "Summary of every header in the parameter file. Use the browser tab to see",
        " individual cells."),
      DT::dataTableOutput("prm_summary"))),
    hr(),
    fluidRow(
      column(4, uiOutput("prm_pick_ui")),
      column(8, br(), textOutput("prm_note"))
    ),
    DT::dataTableOutput("prm_detail"),
    br(), iplotOutput("prm_plot", "460px")
  ),

  ## ---- 7. Header browser ---------------------------------------------------
  tabPanel(
    "Header browser",
    fluidRow(
      column(3,
        wellPanel(
          selectInput("hb_file", "File", hb_file_choices()),
          uiOutput("hb_header_ui"),
          hr(),
          uiOutput("hb_filter_ui"),
          hr(),
          radioButtons("hb_view", "View", c("Long list" = "long", "Cross-tab" = "wide")),
          uiOutput("hb_pivot_ui"),
          downloadButton("hb_dl", "Download CSV")
        )),
      column(9,
        h4(textOutput("hb_title")),
        htmlOutput("hb_desc"),
        br(),
        DT::dataTableOutput("hb_tbl"),
        br(),
        iplotOutput("hb_plot", "420px"))
    )
  ),

  ## ---- 8. Simulation results ----------------------------------------------
  tabPanel(
    "Simulation results",
    fluidRow(
      column(3,
        wellPanel(
          uiOutput("sl_file_ui"),
          uiOutput("sl_var_ui"),
          hr(),
          uiOutput("sl_filter_ui"),
          checkboxInput("sl_path", "Chart the path across every loaded solution file", FALSE),
          downloadButton("sl_dl", "Download CSV")
        )),
      column(9,
        h4(textOutput("sl_title")),
        p(class = "small-note",
          "Most variables are percentage changes from that year's pre-simulation",
          " database; welfare and balance variables are changes in US$ million.",
          " Your variable and dimension choices are kept when you switch files."),
        DT::dataTableOutput("sl_tbl"),
        br(),
        iplotOutput("sl_plot", "460px"),
        conditionalPanel("input.sl_path == true",
                         br(),
                         p(class = "small-note",
                           "One line per run, plotted against the simulation year."),
                         iplotOutput("sl_path_plot", "480px")))
    )
  ),

  ## ---- 9. Compare two databases -------------------------------------------
  tabPanel(
    "Compare databases",
    fluidRow(
      column(3, uiOutput("cmp_pair_ui")),
      column(3, uiOutput("cmp_header_ui")),
      column(3, selectInput("cmp_metric", "Show",
                            c("Percentage change" = "pct", "Level change" = "lev",
                              "Both plus levels" = "both"))),
      column(3, br(), p(class = "small-note",
                        "Point two of the folder panels on the first tab at the databases",
                        " you want to hold against each other, for example the base data",
                        " and the post-simulation file RunDynam writes for a given year."))
    ),
    DT::dataTableOutput("cmp_tbl"),
    br(), iplotOutput("cmp_plot", "460px")
  ),

  ## ---- 10. Checks ----------------------------------------------------------
  tabPanel(
    "Data checks",
    h4("Accounting identities"),
    p(class = "small-note",
      "Each row compares two ways of computing the same magnitude. Because HAR files",
      " store single-precision reals, relative gaps below about 1e-4 are rounding, not",
      " error. Worth re-running on any database an update program has rewritten."),
    DT::dataTableOutput("check_tbl"),
    hr(),
    h4("Set sizes"),
    DT::dataTableOutput("set_tbl"),
    hr(),
    h4("Aggregation mapping"),
    p(class = "small-note",
      "Which underlying database regions and sectors were folded into each aggregate."),
    fluidRow(column(6, DT::dataTableOutput("map_reg")),
             column(6, DT::dataTableOutput("map_comm")))
  ),

  ## ---- 11. About -----------------------------------------------------------
  tabPanel(
    "About",
    fluidRow(column(9, htmlOutput("about")))
  )
)

## ---------------------------------------------------------------------------
##  Server
## ---------------------------------------------------------------------------

server <- function(input, output, session) {

  rv <- reactiveValues(dat  = NULL, sets  = NULL, prm  = NULL, meta  = NULL,
                       dat2 = NULL, sets2 = NULL, prm2 = NULL, meta2 = NULL,
                       dat3 = NULL, sets3 = NULL, prm3 = NULL, meta3 = NULL,
                       files = character(0), files2 = character(0),
                       files3 = character(0),
                       sol = list(),
                       log = character(0), rd_idx = NULL, rd_hist = NULL,
                       rd_panel = NULL, rd_qa = NULL, sl_filt = list(),
                       sol_meta = data.frame(Label = character(0), Case = character(0),
                                             Year = integer(0),
                                             stringsAsFactors = FALSE),
                       base_db = NULL, base_year = NA_integer_, base_key = NULL,
                       sg_bridge = NULL)

  ## Reading a reactiveValues entry is only legal inside a reactive context, and
  ## the loaders run at startup as well as from observers. isolate() makes both
  ## the read-modify-write of rv$log and rv$sol safe wherever they are called.
  say <- function(...) {
    msg <- paste0(...)
    isolate(rv$log <- c(rv$log, msg))
    invisible(msg)
  }

  ## Solutions from every database share one pool, so tag the ones that did
  ## not come from database 1.
  sol_label <- function(k, path) {
    if (k == 1L) basename(path) else paste0("[", db_title(k), "] ", basename(path))
  }

  load_one <- function(path, role, label = basename(path), case = NULL, db = 1L) {
    tryCatch({
      if (role == "sol") {
        obj <- read_sl4_file(path)
        isolate({
          sol <- rv$sol
          sol[[label]] <- obj
          rv$sol <- sol
          ## record which run and year this solution belongs to
          yr <- regmatches(basename(path), regexpr("[0-9]{4}", basename(path)))
          cs <- if (!is.null(case)) case else NA_character_
          md <- rv$sol_meta
          md <- md[md$Label != label, , drop = FALSE]
          rv$sol_meta <- rbind(md, data.frame(
            Label = label, Case = cs,
            Year = if (length(yr)) as.integer(yr) else NA_integer_,
            stringsAsFactors = FALSE))
        })
        say(sprintf("Solution '%s': %d variables.", label, length(obj)))
      } else {
        ## SLC/UDC/AVC files store coefficient values under meaningless header
        ## names; the coefficient name is what identifies the array.
        coefs <- grepl("[.](slc|udc|avc)$", path, ignore.case = TRUE)
        obj <- read_har_file(path, coef_names = coefs)
        meta <- if (role == "dat") har_file_meta(path) else NULL
        isolate({
          rv[[db_key(db, role)]] <- obj
          if (role == "dat") rv[[db_key(db, "meta")]] <- meta
        })
        say(sprintf("%s %s: %s (%d headers).", db_title(db),
                    switch(role, dat = "base data", sets = "sets",
                           prm = "parameters", role),
                    basename(path), length(obj)))
      }
    }, error = function(e) say(sprintf("Could not read %s: %s", basename(path), conditionMessage(e))))
  }

  ## Auto-load on start every database whose folder is already there
  local({
    for (k in seq_len(DB_N)) {
      dir0 <- db_env_dir(k)
      if (!nzchar(dir0) || !dir.exists(dir0)) next
      fs <- list.files(dir0, pattern = "[.](har|prm|sl4)$", ignore.case = TRUE,
                       full.names = TRUE)
      pick <- function(pat) {
        hit <- fs[grepl(pat, basename(fs), ignore.case = TRUE)]
        if (length(hit)) hit[1] else NULL
      }
      b <- pick("^basedata|^gsd.*dat|dat[.]har$"); st <- pick("set")
      pr <- fs[grepl("[.]prm$", fs, ignore.case = TRUE)]
      if (!is.null(b))  load_one(b,  "dat",  db = k)
      if (!is.null(st)) load_one(st, "sets", db = k)
      if (length(pr))   load_one(pr[1], "prm", db = k)
      for (f in fs[grepl("[.]sl4$", fs, ignore.case = TRUE)]) {
        load_one(f, "sol", sol_label(k, f), db = k)
      }
    }
  })

  ## If a run folder is configured, index it at startup too.
  local({
    rdir <- Sys.getenv("GTAP_RUN_DIR", unset = "")
    if (nzchar(rdir) && dir.exists(rdir)) {
      idx <- rd_index(rdir); hist <- rd_history(rdir)
      isolate({ rv$rd_idx <- idx; rv$rd_hist <- hist })
      if (!is.null(idx)) say(sprintf("Indexed run folder: %d files.", nrow(idx)))
    }
  })

  ## Folder scan and role assignment, wired once per database. local() pins k
  ## inside each iteration, so the three panels do not share one observer.
  for (k in seq_len(DB_N)) local({
    kk <- k

    observeEvent(input[[db_id(kk, "scan")]], {
      d  <- input[[db_id(kk, "dir")]] %||% ""
      fs <- if (nzchar(d)) {
        list.files(d, pattern = "[.](har|prm|sl4|slc|udc|avc|upd)$",
                   ignore.case = TRUE, full.names = TRUE)
      } else character(0)
      isolate(rv[[db_key(kk, "files")]] <- fs)
      if (!length(fs)) {
        say(sprintf("%s: no HAR-type files found in '%s'.", db_title(kk), d))
      }
    })

    output[[db_id(kk, "dir_assign")]] <- renderUI({
      fs <- rv[[db_key(kk, "files")]]
      if (!length(fs)) return(p(class = "small-note", "Scan a folder to list its files."))
      nm <- stats::setNames(fs, basename(fs))
      guess <- function(pat) { h <- fs[grepl(pat, basename(fs), ignore.case = TRUE)]; if (length(h)) h[1] else "" }
      tagList(
        selectInput(db_id(kk, "f_dat"), "Base data", c("(none)" = "", nm),
                    selected = guess("^basedata|dat")),
        selectInput(db_id(kk, "f_sets"), "Sets", c("(none)" = "", nm),
                    selected = guess("set")),
        selectInput(db_id(kk, "f_prm"), "Parameters", c("(none)" = "", nm),
                    selected = guess("[.]prm$")),
        selectInput(db_id(kk, "f_sol"), "Solution files", nm, multiple = TRUE,
                    selected = fs[grepl("[.]sl4$", fs, ignore.case = TRUE)]),
        actionButton(db_id(kk, "load_dir"), "Load selected", class = "btn-success")
      )
    })

    observeEvent(input[[db_id(kk, "load_dir")]], {
      for (role in c("dat", "sets", "prm")) {
        f <- input[[db_id(kk, paste0("f_", role))]] %||% ""
        if (nzchar(f)) load_one(f, role, db = kk)
      }
      for (f in input[[db_id(kk, "f_sol")]] %||% character(0)) {
        load_one(f, "sol", sol_label(kk, f), db = kk)
      }
    })
  })

  ## Which databases actually hold data right now.
  db_loaded <- reactive({
    Filter(function(k) !is.null(rv[[db_key(k, "dat")]]), seq_len(DB_N))
  })

  output$load_status <- renderText({
    hdr <- unlist(lapply(db_loaded(), function(k) {
      d <- rv[[db_key(k, "dat")]]; st <- rv[[db_key(k, "sets")]]
      rel <- if (!is.null(d$drel)) paste(d$drel, collapse = " ") else "unknown"
      c(sprintf("%s - release %s", db_title(k), rel),
        sprintf("  Regions: %d   Commodities: %d   Activities: %d   Factors: %d",
                length(set_elements(d, st, "reg")),
                length(set_elements(d, st, "comm")),
                length(set_elements(d, st, "acts")),
                length(set_elements(d, st, "endw"))))
    }))
    paste(c(if (!length(hdr)) "No base data loaded yet." else c(hdr, ""), rv$log),
          collapse = "\n")
  })

  ## Index of headers in the base data
  output$header_index <- DT::renderDataTable({
    req(rv$dat)
    codes <- names(rv$dat)
    info <- lapply(codes, header_info)
    df <- data.frame(
      Header = toupper(codes),
      Coefficient = vapply(info, function(z) z$coef, ""),
      `Plain-language name` = vapply(info, function(z) z$label, ""),
      Group = vapply(info, function(z) z$group, ""),
      `Indexed over` = vapply(info, function(z) paste(z$dims, collapse = " x "), ""),
      Units = vapply(info, function(z) z$units, ""),
      Size = vapply(codes, function(z) {
        x <- rv$dat[[z]]
        if (is.null(dim(x))) as.character(length(x)) else paste(dim(x), collapse = " x ")
      }, ""),
      Description = vapply(info, function(z) z$note, ""),
      check.names = FALSE, stringsAsFactors = FALSE)
    if (!is.null(rv$meta)) {
      df$`Name in file` <- rv$meta$file_description[match(codes, rv$meta$code)]
    }
    dt_table(df, digits = 0, page = 25, filter = "top")
  })

  ## --- RunDynam run folder --------------------------------------------------
  observeEvent(input$rd_scan, {
    idx <- rd_index(input$rd_dir)
    hist <- rd_history(input$rd_dir)
    isolate({ rv$rd_idx <- idx; rv$rd_hist <- hist })
    if (is.null(idx)) {
      say(sprintf("No files found in '%s'.", input$rd_dir))
    } else {
      say(sprintf("Indexed %d files: %d updated databases, %d solutions.",
                  nrow(idx), sum(idx$Kind == "Updated database"),
                  sum(idx$Kind == "Solution")))
    }
  })

  output$rd_hist <- renderText({
    rv$rd_hist %||% "No aahist file in that folder yet. Index a run folder to see what RunDynam recorded."
  })

  output$rd_files <- DT::renderDataTable({
    req(rv$rd_idx)
    dt_table(rv$rd_idx[, setdiff(names(rv$rd_idx), "path"), drop = FALSE],
             digits = 0, page = 15)
  })

  observeEvent(input$rd_build, {
    idx <- isolate(rv$rd_idx)
    if (is.null(idx)) { say("Index a folder first."); return(NULL) }
    n <- sum(idx$Kind == "Updated database")
    if (!n) { say("No updated databases (dat-*.har) in that folder."); return(NULL) }
    res <- withProgress(message = "Reading updated databases", value = 0, {
      rd_levels_panel(idx, check = isolate(input$rd_check),
                      tick = function(i, tot, f) {
                        setProgress(value = i / tot, detail = f)
                      })
    })
    isolate({ rv$rd_panel <- res$panel; rv$rd_qa <- res$qa })
    say(sprintf("Levels panel built from %d databases.", n))
  })

  observeEvent(input$rd_load_sol, {
    idx <- isolate(rv$rd_idx)
    if (is.null(idx)) { say("Index a folder first."); return(NULL) }
    sel <- idx[idx$Kind == "Solution" & !is.na(idx$Case), , drop = FALSE]
    want <- isolate(input$rd_sol_case)
    if (!identical(want, "All")) sel <- sel[sel$Case == want, , drop = FALSE]
    if (!nrow(sel)) { say("No matching solution files."); return(NULL) }
    sel <- sel[order(match(sel$Case, RD_ROLES), sel$`Year to`), , drop = FALSE]
    withProgress(message = "Reading solution files", value = 0, {
      for (i in seq_len(nrow(sel))) {
        setProgress(value = i / nrow(sel), detail = sel$File[i])
        load_one(sel$path[i], "sol", sel$Label[i], case = sel$Case[i])
      }
    })
  })

  output$rd_ind_ui <- renderUI({
    validate(need(!is.null(rv$rd_panel), "Build the levels panel first."))
    inds <- rd_indicators(rv$rd_panel)
    selectInput("rd_ind", "Indicator", inds,
                selected = if ("GDP" %in% inds) "GDP" else inds[1], width = "100%")
  })

  output$rd_reg_ui <- renderUI({
    req(rv$rd_panel)
    rr <- unique(rv$rd_panel$Region)
    selectizeInput("rd_reg", "Regions", choices = elem_choices(rr, "Region"),
                   selected = utils::head(rr, 3), multiple = TRUE, width = "100%",
                   options = list(plugins = list("remove_button")))
  })

  rd_plot_data <- reactive({
    p <- rv$rd_panel
    req(p, input$rd_ind, input$rd_reg)
    keep <- p$Region %in% input$rd_reg
    data.frame(Region = p$`Region name`[keep],
               Case = factor(p$Case[keep], levels = RD_ROLES),
               Year = p$Year[keep],
               Value = p[[input$rd_ind]][keep],
               stringsAsFactors = FALSE)
  })

  output$rd_path_plot <- renderIPlot({
    df <- rd_plot_data(); req(nrow(df) > 0)
    ggplot(df, aes(x = Year, y = Value, colour = Case, group = Case,
                   text = paste0(Region, "<br>", Case, " ", Year, ": ",
                                 formatC(Value, format = "f", big.mark = ",", digits = 1)))) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.7) +
      facet_wrap(~ Region, scales = if (isTRUE(input$rd_free_y)) "free_y" else "fixed") +
      scale_colour_manual(values = c(Base = "#7d8b93", Rerun = "#2c6e91",
                                     Policy = "#b5442e"), drop = FALSE) +
      labs(title = input$rd_ind, x = NULL, y = input$rd_ind, colour = NULL) +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  rd_dev <- reactive({
    req(rv$rd_panel, input$rd_ind)
    rd_deviation(rv$rd_panel, input$rd_ind)
  })

  output$rd_dev_plot <- renderIPlot({
    d <- rd_dev()
    validate(need(!is.null(d) && nrow(d) > 0,
                  "A policy deviation needs both a rerun and a policy run in the panel."))
    d <- d[d$Region %in% (input$rd_reg %||% unique(d$Region)), , drop = FALSE]
    req(nrow(d) > 0)
    df <- data.frame(Region = d$`Region name`, Year = d$Year,
                     Value = d$`Per cent difference`, stringsAsFactors = FALSE)
    ggplot(df, aes(x = Year, y = Value, colour = Region, group = Region,
                   text = paste0(Region, " ", Year, ": ",
                                 formatC(Value, format = "f", digits = 3), "%"))) +
      geom_hline(yintercept = 0, colour = "grey60") +
      geom_line(linewidth = 0.9) + geom_point(size = 1.7) +
      labs(title = paste0(input$rd_ind, ": policy deviation from the rerun"),
           x = NULL, y = "% difference", colour = NULL) +
      theme_minimal(base_size = 13) + theme(legend.position = "right")
  })

  output$rd_dev_tbl <- DT::renderDataTable({
    d <- rd_dev()
    validate(need(!is.null(d), "No deviation available."))
    dt_table(d, digits = 2, page = 15)
  })

  output$rd_qa <- DT::renderDataTable({
    validate(need(!is.null(rv$rd_qa), "Build the levels panel with checks enabled."))
    dt_table(rv$rd_qa, digits = 8, page = 20, filter = "none")
  })

  ## --- Scenario analysis: shared pieces --------------------------------------

  ## Every year that has a solution loaded.
  sol_years <- reactive({
    md <- rv$sol_meta
    if (is.null(md) || !nrow(md)) return(integer(0))
    sort(unique(md$Year[!is.na(md$Year)]))
  })
  sol_cases <- reactive({
    md <- rv$sol_meta
    if (is.null(md) || !nrow(md)) return(character(0))
    intersect(RD_ROLES, unique(md$Case[!is.na(md$Case)]))
  })
  ## Variables common to the loaded solutions.
  sol_vars <- reactive({
    if (!length(rv$sol)) return(character(0))
    sort(Reduce(intersect, lapply(rv$sol, names)))
  })

  ## Years available for a given run.
  case_years <- function(cs) {
    md <- rv$sol_meta
    if (is.null(md) || !nrow(md)) return(integer(0))
    sort(unique(md$Year[md$Case == cs & !is.na(md$Year)]))
  }

  ## The reporting window is where BOTH selected runs have solutions. For a
  ## RunDynam job whose base spans 2019-2029 but whose policy run only spans
  ## 2025-2029, that intersection is 2025-2029 -- which is the window the
  ## workbook reports on.
  sg_common_years <- reactive({
    req(input$sg_policy, input$sg_ref)
    sort(intersect(case_years(input$sg_policy), case_years(input$sg_ref)))
  })

  ## Every updated database in the run, newest first.
  updated_dbs <- reactive({
    idx <- rv$rd_idx
    if (is.null(idx)) return(NULL)
    d <- idx[idx$Kind == "Updated database" & !is.na(idx$`Year to`), , drop = FALSE]
    if (!nrow(d)) return(NULL)
    d[order(-d$`Year to`, match(d$Case, RD_ROLES)), , drop = FALSE]
  })

  ## The chain starts from the database for the year BEFORE the window opens,
  ## not the year before the earliest solution loaded.
  sg_default_db <- reactive({
    yrs <- sg_common_years(); dbs <- updated_dbs()
    req(length(yrs) > 0, !is.null(dbs))
    want <- min(yrs) - 1L
    hit <- dbs[dbs$`Year to` == want, , drop = FALSE]
    if (!nrow(hit)) return(NULL)
    ## prefer the base run: at the start of the window it is the only one that
    ## exists, and both the reference and policy chains start from it
    pref <- hit[hit$Case == "Base", , drop = FALSE]
    if (nrow(pref)) pref$path[1] else hit$path[1]
  })

  ## Read and cache the chosen base-year database.
  chain_db <- reactive({
    req(input$sg_db)
    dbs <- updated_dbs(); req(!is.null(dbs))
    row <- dbs[dbs$path == input$sg_db, , drop = FALSE]
    validate(need(nrow(row) > 0, "Choose a base-year database."))
    if (!identical(isolate(rv$base_key), input$sg_db)) {
      d <- HARr::read_har(input$sg_db, toLowerCase = TRUE)
      isolate({ rv$base_db <- d; rv$base_key <- input$sg_db })
    }
    list(data = rv$base_db, year = row$`Year to`[1], file = row$File[1],
         case = row$Case[1])
  })

  ## --- Sectoral GDP ----------------------------------------------------------
  output$sg_case_ui <- renderUI({
    cs <- sol_cases()
    validate(need(length(cs) > 1, "Load solutions for at least two runs on the RunDynam tab."))
    tagList(
      selectInput("sg_policy", "Policy run", cs,
                  selected = if ("Policy" %in% cs) "Policy" else cs[length(cs)]),
      selectInput("sg_ref", "Compare against", cs,
                  selected = if ("Base" %in% cs) "Base" else cs[1])
    )
  })

  output$sg_window_ui <- renderUI({
    yrs <- sg_common_years()
    validate(need(length(yrs) > 0,
                  "The two selected runs have no year in common."))
    sel <- isolate(input$sg_window)
    selectizeInput("sg_window", "Reporting years",
                   choices = as.character(yrs),
                   selected = if (!is.null(sel) && all(sel %in% as.character(yrs))) sel
                              else as.character(yrs),
                   multiple = TRUE, width = "100%",
                   options = list(plugins = list("remove_button")))
  })

  output$sg_db_ui <- renderUI({
    dbs <- updated_dbs()
    validate(need(!is.null(dbs), "Index the RunDynam folder first."))
    yrs <- sg_common_years()
    want <- if (length(yrs)) min(yrs) - 1L else NA_integer_
    ch <- stats::setNames(dbs$path, sprintf("%s  (%s %d)", dbs$File, dbs$Case, dbs$`Year to`))
    def <- sg_default_db()
    sel <- isolate(input$sg_db)
    tagList(
      selectizeInput("sg_db", "Base-year database", ch, width = "100%",
                     selected = if (!is.null(sel) && sel %in% dbs$path) sel else def %||% dbs$path[1],
                     options = list(placeholder = "type to search")),
      if (is.null(def) && !is.na(want))
        div(class = "warn-note",
            sprintf("No database for %d, the year the window opens from. Pick the closest one deliberately: the levels it holds set the scale of every figure below.", want))
      else NULL
    )
  })

  output$sg_basis_ui <- renderUI({
    tagList(
      radioButtons("sg_out_basis", "Base-year output",
                   c("MAKB, basic prices (the workbook's MAKEBACT)" = "makb",
                     "MAKS, supply prices (= total production cost)" = "maks",
                     "VOSB, by commodity" = "vosb"),
                   selected = isolate(input$sg_out_basis) %||% "makb"),
      radioButtons("sg_int_basis", "Base-year intermediates",
                   c("Purchasers' prices (matches qf)" = "purchasers",
                     "Basic prices" = "basic"),
                   selected = isolate(input$sg_int_basis) %||% "purchasers")
    )
  })

  output$sg_region_ui <- renderUI({
    b <- try(chain_db(), silent = TRUE)
    rr <- if (inherits(b, "try-error")) character(0) else set_elements(b$data, rv$sets, "reg")
    validate(need(length(rr) > 0, "Load a base-year database first."))
    sel <- isolate(input$sg_region)
    selectizeInput("sg_region", "Region", elem_choices(rr, "Region"), width = "100%",
                   selected = if (!is.null(sel) && sel %in% rr) sel else
                     if ("Canada" %in% rr) "Canada" else rr[1],
                   options = list(placeholder = "type to search"))
  })

  sg_tab <- reactive({
    b <- chain_db()
    req(input$sg_region, input$sg_window, input$sg_policy, input$sg_ref)
    yrs <- as.integer(input$sg_window)
    validate(need(length(yrs) > 0, "Select at least one reporting year."))
    wb_sectoral_gdp(b$data, rv$sol, rv$sol_meta, input$sg_region, yrs,
                    policy_case = input$sg_policy, reference_case = input$sg_ref,
                    output_basis = input$sg_out_basis %||% "makb",
                    int_basis = input$sg_int_basis %||% "purchasers")
  })

  output$sg_status <- renderUI({
    b <- chain_db()
    t <- sg_tab()
    validate(need(!is.null(t),
                  "Could not build the table: check that qo and qint are present in the solutions for every year in the window."))
    yrs <- attr(t, "years"); bas <- attr(t, "basis")
    HTML(sprintf(
      "<p><b>%s</b>, averaged over %s (%d years). Levels chained from <code>%s</code>, the end of %d, using %s for output and %s prices for intermediates. Difference: <b>%s less %s</b>.</p>",
      pretty_elems(input$sg_region, "Region"),
      paste(range(yrs), collapse = "-"), length(yrs), b$file, b$year,
      toupper(bas[["output"]]), bas[["intermediates"]],
      input$sg_policy, input$sg_ref))
  })

  output$sg_tbl <- DT::renderDataTable({
    t <- sg_tab(); req(t)
    dt_table(t, page = 40, per_col = TRUE, filter = "none",
             fname = paste0("sectoral_gdp_", input$sg_region))
  })

  output$sg_plot_gva <- renderIPlot({
    t <- sg_tab(); req(t)
    d <- t[t$Activity != "Total", , drop = FALSE]
    bar_chart(d$`Activity name`, d$GVA,
              "Average change in gross value added", "US$ million", n = 40)
  })

  output$sg_plot_pct <- renderIPlot({
    t <- sg_tab(); req(t)
    d <- t[t$Activity != "Total", , drop = FALSE]
    bar_chart(d$`Activity name`, d$`GVA (%)`,
              "Average change in gross value added", "% of the reference level", n = 40)
  })

  output$sg_act_ui <- renderUI({
    t <- sg_tab(); req(t)
    a <- t$Activity[t$Activity != "Total"]
    sel <- isolate(input$sg_act)
    selectizeInput("sg_act", "Activity", elem_choices(a, "Activity"), width = "100%",
                   selected = if (!is.null(sel) && sel %in% a) sel else a[1],
                   options = list(placeholder = "type to search"))
  })

  sg_detail <- reactive({
    t <- sg_tab(); req(t, input$sg_act)
    wb_sectoral_detail(t, input$sg_act)
  })

  output$sg_detail <- DT::renderDataTable({
    d <- sg_detail(); req(d)
    dt_table(d, digits = 1, page = 20, filter = "none",
             fname = paste0("detail_", input$sg_act))
  })

  output$sg_detail_plot <- renderIPlot({
    d <- sg_detail(); req(d)
    long <- rbind(
      data.frame(Year = d$Year, Measure = "Output", Case = "Reference",
                 Value = d$`Output: reference`),
      data.frame(Year = d$Year, Measure = "Output", Case = "Policy",
                 Value = d$`Output: policy`),
      data.frame(Year = d$Year, Measure = "Intermediates", Case = "Reference",
                 Value = d$`Intermediates: reference`),
      data.frame(Year = d$Year, Measure = "Intermediates", Case = "Policy",
                 Value = d$`Intermediates: policy`),
      data.frame(Year = d$Year, Measure = "GVA", Case = "Reference",
                 Value = d$`GVA: reference`),
      data.frame(Year = d$Year, Measure = "GVA", Case = "Policy",
                 Value = d$`GVA: policy`))
    long$Measure <- factor(long$Measure, levels = c("Output", "Intermediates", "GVA"))
    ggplot(long, aes(x = Year, y = Value, colour = Case, group = Case,
                     text = paste0(Measure, " ", Case, " ", Year, ": ",
                                   formatC(Value, format = "f", big.mark = ",", digits = 0)))) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.7) +
      facet_wrap(~ Measure, scales = "free_y") +
      scale_colour_manual(values = c(Reference = "#7d8b93", Policy = "#b5442e")) +
      labs(title = pretty_elems(input$sg_act, "Activity"),
           x = NULL, y = "US$ million", colour = NULL) +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  observeEvent(input$sg_bridge_go, {
    idx <- isolate(rv$rd_idx)
    if (is.null(idx)) { say("Index the RunDynam folder first."); return(NULL) }
    yrs <- as.integer(isolate(input$sg_window))
    br <- withProgress(message = "Reading updated databases", value = 0, {
      wb_gdp_bridge(idx, isolate(input$sg_region), yrs,
                    policy_case = isolate(input$sg_policy),
                    reference_case = isolate(input$sg_ref),
                    tick = function(i, n, f) setProgress(value = i / n, detail = f))
    })
    isolate(rv$sg_bridge <- br)
    if (is.null(br)) say("Could not build the bridge: no updated databases for those runs and years.")
    else say(sprintf("GVA-to-GDP bridge built over %s.",
                     paste(range(attr(br, "years")), collapse = "-")))
  })

  output$sg_bridge <- DT::renderDataTable({
    b <- rv$sg_bridge
    validate(need(!is.null(b),
                  "Press Build the bridge. It reads one updated database per run per year, so it takes a moment."))
    dt_table(b, per_col = TRUE, page = 15, filter = "none", fname = "gva_to_gdp")
  })

  output$sg_bridge_plot <- renderIPlot({
    b <- rv$sg_bridge; req(b)
    d <- b[!b$Component %in% c("Net taxes on products, all heads"), , drop = FALSE]
    bar_chart(d$Component, d$Change,
              "Contribution to the national GDP change", "millions", n = 15)
  })

  output$sg_taxvars <- DT::renderDataTable({
    validate(need(length(rv$sol) > 0, "Load a solution file."))
    tv <- sol_tax_variables(rv$sol[[1]])
    validate(need(!is.null(tv), "No tax-revenue variables found in that solution."))
    dt_table(tv, page = 20, filter = "none", fname = "tax_variables")
  })

  output$sg_base_tbl <- DT::renderDataTable({
    b <- chain_db(); req(input$sg_region)
    cand <- wb_base_candidates(b$data, input$sg_region)
    validate(need(!is.null(cand), "Could not read base-year levels from that database."))
    dt_table(cand, digits = 2, page = 40, filter = "none",
             title = sprintf("%s, end of %d, from %s",
                             pretty_elems(input$sg_region, "Region"), b$year, b$file),
             fname = paste0("base_levels_", b$year))
  })

  output$sg_checks <- DT::renderDataTable({
    t <- sg_tab(); req(t)
    b <- chain_db()
    ck <- wb_sectoral_checks(t, b$data, input$sg_region)
    validate(need(!is.null(ck), "No checks available."))
    DT::formatStyle(
      dt_table(ck, digits = 0, page = 20, filter = "none", fname = "sectoral_checks"),
      "Status",
      backgroundColor = DT::styleEqual(c("OK", "Review", "Info"),
                                       c("#e3f0e6", "#fbe6df", "#eef2f5")))
  })

  output$sg_dl <- downloadHandler(
    filename = function() sprintf("sectoral_gdp_%s_%s.%s", input$sg_region,
                                  paste(range(as.integer(input$sg_window)), collapse = "_"),
                                  if (HAS_OPENXLSX) "xlsx" else "csv"),
    content = function(file) {
      t <- sg_tab(); req(t)
      if (!HAS_OPENXLSX) { utils::write.csv(t, file, row.names = FALSE); return(invisible()) }
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "Sectoral GDP")
      ttl <- sprintf("%s, average change %s: %s less %s (US$ million)",
                     pretty_elems(input$sg_region, "Region"),
                     paste(range(as.integer(input$sg_window)), collapse = "-"),
                     input$sg_policy, input$sg_ref)
      openxlsx::writeData(wb, 1, ttl, startRow = 1)
      openxlsx::addStyle(wb, 1, openxlsx::createStyle(textDecoration = "bold", fontSize = 12),
                         rows = 1, cols = 1)
      openxlsx::writeDataTable(wb, 1, t, startRow = 3, tableStyle = "TableStyleLight9")
      n <- nrow(t) + 3
      money <- which(names(t) %in% c("Output", "Intermediates", "GVA"))
      pct   <- grep("\\(%\\)", names(t))
      openxlsx::addStyle(wb, 1, openxlsx::createStyle(numFmt = "#,##0"),
                         rows = 4:n, cols = money, gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, 1, openxlsx::createStyle(numFmt = "0.00\"%\""),
                         rows = 4:n, cols = pct, gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, 1, openxlsx::createStyle(textDecoration = "bold",
                                                     border = "top"),
                         rows = n, cols = seq_along(t), gridExpand = TRUE, stack = TRUE)
      openxlsx::setColWidths(wb, 1, seq_along(t), "auto")
      openxlsx::freezePane(wb, 1, firstActiveRow = 4, firstActiveCol = 3)
      d <- sg_detail()
      if (!is.null(d)) {
        openxlsx::addWorksheet(wb, "Year by year")
        openxlsx::writeData(wb, "Year by year",
                            sprintf("%s: chained levels",
                                    pretty_elems(input$sg_act, "Activity")), startRow = 1)
        openxlsx::writeDataTable(wb, "Year by year", d, startRow = 3,
                                 tableStyle = "TableStyleLight9")
        openxlsx::setColWidths(wb, "Year by year", seq_along(d), "auto")
      }
      bb <- try(chain_db(), silent = TRUE)
      if (!inherits(bb, "try-error")) {
        cand <- wb_base_candidates(bb$data, input$sg_region)
        if (!is.null(cand)) {
          openxlsx::addWorksheet(wb, "Base-year levels")
          openxlsx::writeData(wb, "Base-year levels",
                              sprintf("%s, end of %d, from %s",
                                      pretty_elems(input$sg_region, "Region"),
                                      bb$year, bb$file), startRow = 1)
          openxlsx::writeDataTable(wb, "Base-year levels", cand, startRow = 3,
                                   tableStyle = "TableStyleLight9")
          openxlsx::setColWidths(wb, "Base-year levels", seq_along(cand), "auto")
        }
        ck <- wb_sectoral_checks(t, bb$data, input$sg_region)
        if (!is.null(ck)) {
          openxlsx::addWorksheet(wb, "Checks")
          openxlsx::writeDataTable(wb, "Checks", ck, tableStyle = "TableStyleLight9")
          openxlsx::setColWidths(wb, "Checks", seq_along(ck), "auto")
        }
      }
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    })

  ## --- Ontario conversion ------------------------------------------------------
  ## Everything is computed by on_compute() in R/ontario.R, the same function the
  ## command-line script uses, so the app and the script cannot disagree.

  output$on_case_ui <- renderUI({
    cs <- sol_cases()
    validate(need(length(cs) > 1, "Load solutions for at least two runs on the RunDynam tab."))
    tagList(
      selectInput("on_policy", "Policy run", cs,
                  selected = if ("Policy" %in% cs) "Policy" else cs[length(cs)]),
      selectInput("on_ref", "Compare against", cs,
                  selected = if ("Rerun" %in% cs) "Rerun" else if ("Base" %in% cs) "Base" else cs[1]))
  })

  on_years_common <- reactive({
    req(input$on_policy, input$on_ref)
    sort(intersect(case_years(input$on_policy), case_years(input$on_ref)))
  })

  output$on_window_ui <- renderUI({
    yrs <- on_years_common()
    validate(need(length(yrs) > 0, "The two selected runs have no year in common."))
    sel <- isolate(input$on_window)
    selectizeInput("on_window", "Reporting years", choices = as.character(yrs),
                   selected = if (!is.null(sel) && all(sel %in% as.character(yrs))) sel
                              else as.character(utils::head(yrs, 5)),
                   multiple = TRUE, width = "100%",
                   options = list(plugins = list("remove_button")))
  })

  ## Base-year levels: the reference run's database for the year before the window.
  output$on_db_ui <- renderUI({
    dbs <- updated_dbs()
    validate(need(!is.null(dbs), "Index the RunDynam folder first (RunDynam run tab)."))
    yrs <- as.integer(input$on_window %||% character(0))
    want <- if (length(yrs)) min(yrs) - 1L else NA_integer_
    hit <- dbs[dbs$`Year to` %in% want, , drop = FALSE]
    pref <- unique(c(input$on_ref, "Rerun", "Base", "Policy"))
    def <- if (nrow(hit)) hit$path[order(match(hit$Case, pref))][1] else NULL
    ch <- stats::setNames(dbs$path, sprintf("%s  (%s %d)", dbs$File, dbs$Case, dbs$`Year to`))
    tagList(
      selectizeInput("on_db", "Base-year database", ch, width = "100%",
                     selected = def %||% dbs$path[1]),
      if (is.null(def) && !is.na(want))
        div(class = "warn-note", sprintf("No database for %d, the year before the window opens.", want))
      else NULL)
  })

  output$on_year_ui <- renderUI({
    g <- tryCatch(on_gdp_data(), error = function(e) NULL)
    j <- tryCatch(on_jobs_data(), error = function(e) NULL)
    validate(need(!is.null(g) && !is.null(j),
                  "No Statistics Canada data: tick 'Download Statistics Canada data again'."))
    gy <- sort(unique(g$year), decreasing = TRUE)
    jy <- sort(unique(j$year[j$source_table == "14-10-0202"]), decreasing = TRUE)
    ay <- sort(unique(j$year[j$source_table == "32-10-0216"]), decreasing = TRUE)
    tagList(
      selectInput("on_gdp_year", "GDP year (36-10-0711-01)", gy, gy[1]),
      selectInput("on_jobs_year", "Employment year (14-10-0202-01)", jy, jy[1]),
      selectInput("on_ag_year", "Agricultural employees year (32-10-0216-01)", ay, ay[1]))
  })

  on_res <- eventReactive(input$on_go, {
    req(input$on_db, input$on_window, input$on_policy, input$on_ref)
    withProgress(message = "Ontario conversion", value = 0.2, {
      setProgress(0.3, detail = basename(input$on_db))
      d0 <- HARr::read_har(input$on_db, toLowerCase = TRUE)
      setProgress(0.6, detail = "converting")
      tryCatch(
        on_compute(d0, rv$sol, rv$sol_meta, as.integer(input$on_window),
                   policy = input$on_policy, reference = input$on_ref,
                   region = input$on_region,
                   gdp_year = as.integer(input$on_gdp_year),
                   jobs_year = as.integer(input$on_jobs_year),
                   ag_year = as.integer(input$on_ag_year),
                   refresh = isTRUE(input$on_refresh), base_file = basename(input$on_db)),
        error = function(e) structure(list(message = conditionMessage(e)), class = "on_error"))
    })
  })
  on_ok <- reactive({
    r <- on_res()
    validate(need(!inherits(r, "on_error"), if (inherits(r, "on_error")) r$message else ""))
    r
  })
  on_tb <- reactive(on_tables(on_ok()))

  output$on_status <- renderUI({
    if (!input$on_go) return(HTML("<p>Choose the runs, window and database, then press <b>Run the conversion</b>.</p>"))
    r <- on_ok(); s <- on_tb()$summary
    n_rev <- sum(r$checks$Status == "Review")
    HTML(sprintf(paste0(
      "<p><b>Ontario</b>: GDP %s%.3f%% (%s C$ million, chained 2017, average over %s); ",
      "jobs %s%.3f%% (%s at the end of the window). <b>Canada</b>: GDP %s%.3f%%, jobs %s%.3f%%. %s</p>"),
      if (s$Ontario[2] >= 0) "+" else "", s$Ontario[2], fmt_num(s$Ontario[1], 0),
      paste(range(r$years), collapse = "-"),
      if (s$Ontario[5] >= 0) "+" else "", s$Ontario[5], fmt_num(s$Ontario[4], 0),
      if (s$Canada[2] >= 0) "+" else "", s$Canada[2], if (s$Canada[5] >= 0) "+" else "", s$Canada[5],
      if (n_rev) sprintf("<span class='warn-note'>%d check(s) say Review.</span>", n_rev) else "All checks OK."))
  })

  output$on_summary    <- DT::renderDataTable(dt_table(on_tb()$summary, digits = 3, filter = "none", fname = "ontario_summary"))
  output$on_memo       <- DT::renderDataTable(dt_table(on_tb()$memo, digits = 4, filter = "none", fname = "ontario_gdp_memo"))
  output$on_gdp_sector <- DT::renderDataTable(dt_table(on_tb()$gdp_sector, digits = 3, page = 40, filter = "none", fname = "ontario_gdp_sector"))
  output$on_gdp_naics  <- DT::renderDataTable(dt_table(on_tb()$gdp_naics, digits = 3, page = 25, fname = "ontario_gdp_naics"))
  output$on_jobs_group <- DT::renderDataTable(dt_table(on_tb()$jobs_group, digits = 3, page = 40, filter = "none", fname = "ontario_jobs_sector"))
  output$on_jobs_lines <- DT::renderDataTable(dt_table(on_tb()$jobs_lines, digits = 3, page = 25, fname = "ontario_jobs_naics"))
  output$on_canada     <- DT::renderDataTable(dt_table(on_tb()$canada_gtap, digits = 3, page = 40, filter = "none", fname = "ontario_canada_gtap"))
  output$on_checks     <- DT::renderDataTable(dt_table(on_ok()$checks, filter = "none", page = 25, fname = "ontario_checks"))

  output$on_gdp_plot <- renderIPlot({
    d <- on_ok()$gdp$sector
    bar_chart(d$name, d$ontario_change, "Ontario: change in GDP by sector", "C$ million, chained 2017", n = 40)
  })
  output$on_jobs_plot <- renderIPlot({
    d <- on_ok()$jobs$group
    bar_chart(d$name, d$ontario_change, "Ontario: change in employment by sector", "jobs", n = 40)
  })

  output$on_dl <- downloadHandler(
    filename = function() sprintf("ontario_results_%s.xlsx", format(Sys.Date())),
    content = function(file) on_write_results(on_ok(), file))
  output$on_dl_wb <- downloadHandler(
    filename = function() sprintf("Ontario_Conversion_%s.xlsx", format(Sys.Date())),
    content = function(file) {
      r <- on_ok()
      on_fill_workbook(on_path("Ontario_Conversion_Template.xlsx"), file, r$base, r,
                       base_file = basename(input$on_db),
                       scenario = paste(input$on_policy, "vs", input$on_ref))
    })

  ## --- Level forecasts --------------------------------------------------------
  output$fc_var_ui <- renderUI({
    vs <- sol_vars()
    validate(need(length(vs) > 0, "Load solution files first."))
    pref <- intersect(c("qgdp", "qo", "qint", "qpriv", "qgov", "qcgds"), vs)
    sel <- isolate(input$fc_var)
    selectizeInput("fc_var", "Variable", stats::setNames(vs, var_label(vs)), width = "100%",
                   selected = if (!is.null(sel) && sel %in% vs) sel else
                     if (length(pref)) pref[1] else vs[1],
                   options = list(placeholder = "type to search"))
  })

  output$fc_window_ui <- renderUI({
    yrs <- sol_years(); validate(need(length(yrs) > 0, "No solution years."))
    sliderInput("fc_window", "Years", min = min(yrs), max = max(yrs),
                value = c(min(yrs), max(yrs)), step = 1, sep = "")
  })

  fc_data <- reactive({
    b <- chain_db()
    req(input$fc_var, input$fc_window)
    yrs <- seq(input$fc_window[1], input$fc_window[2])
    x <- rv$sol[[rv$sol_meta$Label[1]]][[input$fc_var]]
    validate(need(!is.null(x), "That variable is not in the loaded solutions."))
    ## Base levels: GDP for region-indexed variables, otherwise the matching
    ## value aggregate where we have one.
    base <- if (identical(input$fc_var, "qgdp")) {
      wb_base_gdp(b$data, rv$sets)
    } else {
      m <- gtap_macro(b$data, rv$sets)
      stats::setNames(rep(100, nrow(m)), m$Region)   # index when no natural level
    }
    validate(need(!is.null(base), "No base levels available for that variable."))
    wb_level_forecast(base, rv$sol, rv$sol_meta, input$fc_var, yrs, cases = sol_cases())
  })

  output$fc_item_ui <- renderUI({
    fc <- fc_data(); req(fc)
    it <- unique(fc$Item)
    sel <- isolate(input$fc_item)
    selectizeInput("fc_item", "Regions", elem_choices(it, "Region"), multiple = TRUE,
                   width = "100%",
                   selected = if (!is.null(sel) && all(sel %in% it)) sel else utils::head(it, 4),
                   options = list(plugins = list("remove_button"),
                                  placeholder = "type to search"))
  })

  fc_shown <- reactive({
    fc <- fc_data(); req(fc, input$fc_item)
    d <- fc[fc$Item %in% input$fc_item, , drop = FALSE]
    if (isTRUE(input$fc_index) && nrow(d)) {
      key <- paste(d$Case, d$Item, sep = "\r")
      d$Level <- unlist(lapply(split(d$Level, key), function(v) 100 * v / v[1]),
                        use.names = FALSE)
    }
    d
  })

  output$fc_plot <- renderIPlot({
    d <- fc_shown(); req(nrow(d) > 0)
    ylab <- if (isTRUE(input$fc_index)) "Index, first year = 100" else "Level"
    ggplot(d, aes(x = Year, y = Level, colour = Case, group = Case,
                  text = paste0(`Item name`, "<br>", Case, " ", Year, ": ",
                                formatC(Level, format = "f", big.mark = ",", digits = 1)))) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
      facet_wrap(~ `Item name`, scales = "free_y") +
      scale_colour_manual(values = c(Base = "#7d8b93", Rerun = "#2c6e91",
                                     Policy = "#b5442e"), drop = FALSE) +
      labs(title = var_label(input$fc_var, FALSE), x = NULL, y = ylab, colour = NULL) +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  fc_dev <- reactive({
    fc <- fc_data(); req(fc)
    cs <- sol_cases()
    pol <- if ("Policy" %in% cs) "Policy" else cs[length(cs)]
    ref <- if ("Base" %in% cs) "Base" else cs[1]
    wb_forecast_deviation(fc, pol, ref)
  })

  output$fc_dev_plot <- renderIPlot({
    d <- fc_dev()
    validate(need(!is.null(d) && nrow(d) > 0, "Need two runs to show a deviation."))
    d <- d[d$Item %in% (input$fc_item %||% unique(d$Item)), , drop = FALSE]
    req(nrow(d) > 0)
    ggplot(d, aes(x = Year, y = `Per cent difference`, colour = `Item name`,
                  group = `Item name`,
                  text = paste0(`Item name`, " ", Year, ": ",
                                formatC(`Per cent difference`, format = "f", digits = 3), "%"))) +
      geom_hline(yintercept = 0, colour = "grey60") +
      geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
      labs(title = paste0(var_label(input$fc_var, FALSE), ": deviation"),
           x = NULL, y = "% difference", colour = NULL) +
      theme_minimal(base_size = 13)
  })

  output$fc_tbl <- DT::renderDataTable({
    d <- fc_shown(); req(d)
    dt_table(d, digits = 2, page = 20, fname = paste0("forecast_", input$fc_var))
  })

  ## --- Variable panel ---------------------------------------------------------
  output$vp_var_ui <- renderUI({
    vs <- sol_vars()
    validate(need(length(vs) > 0, "Load solution files first."))
    sel <- isolate(input$vp_var)
    selectizeInput("vp_var", "Variable", stats::setNames(vs, var_label(vs)), width = "100%",
                   selected = if (!is.null(sel) && sel %in% vs) sel else
                     if ("qgdp" %in% vs) "qgdp" else vs[1],
                   options = list(placeholder = "type to search"))
  })

  output$vp_region_ui <- renderUI({
    req(rv$sol_meta, nrow(rv$sol_meta) > 0, input$vp_var)
    x <- rv$sol[[rv$sol_meta$Label[1]]][[input$vp_var]]
    req(!is.null(x))
    dn <- dimnames(x)
    regs0 <- set_elements(rv$dat %||% rv$base_db, rv$sets, "reg")
    hit <- if (!is.null(dn) && length(regs0))
      any(vapply(dn, function(e) any(regs0 %in% e), logical(1))) else FALSE
    if (!hit) return(p(class = "small-note", "This variable is not region indexed."))
    sel <- isolate(input$vp_region)
    selectizeInput("vp_region", "Slice to region", c("(none)" = "", elem_choices(regs0, "Region")),
                   width = "100%", selected = sel %||% "",
                   options = list(placeholder = "type to search"))
  })

  vp_data <- reactive({
    req(input$vp_var, nrow(rv$sol_meta %||% data.frame()) > 0)
    rg <- if (is.null(input$vp_region) || !nzchar(input$vp_region)) NULL else input$vp_region
    d <- wb_variable_panel(rv$sol, rv$sol_meta, input$vp_var, rg, cases = sol_cases())
    validate(need(!is.null(d), "That variable could not be reduced to one dimension. Slice it to a region."))
    if (identical(input$vp_mode, "cum")) d <- wb_cumulate(d)
    d
  })

  output$vp_tbl <- DT::renderDataTable({
    d <- vp_data(); req(d)
    dt_table(d, digits = 3, page = 25, fname = paste0("panel_", input$vp_var))
  })

  output$vp_plot <- renderIPlot({
    d <- vp_data(); req(nrow(d) > 0)
    vcol <- if (identical(input$vp_mode, "cum")) "Cumulative" else "Value"
    top <- stats::aggregate(list(m = abs(d[[vcol]])), list(Item = d$`Item name`), max)
    keep <- utils::head(top$Item[order(-top$m)], 9)
    d <- d[d$`Item name` %in% keep, , drop = FALSE]
    d$Plot <- d[[vcol]]
    ggplot(d, aes(x = Year, y = Plot, colour = Case, group = Case,
                  text = paste0(`Item name`, "<br>", Case, " ", Year, ": ",
                                formatC(Plot, format = "f", digits = 3)))) +
      geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.4) +
      geom_line(linewidth = 0.85) + geom_point(size = 1.6) +
      facet_wrap(~ `Item name`, scales = "free_y") +
      scale_colour_manual(values = c(Base = "#7d8b93", Rerun = "#2c6e91",
                                     Policy = "#b5442e"), drop = FALSE) +
      labs(title = var_label(input$vp_var, FALSE),
           x = NULL,
           y = if (identical(input$vp_mode, "cum")) "cumulative % change" else var_units(input$vp_var),
           colour = NULL) +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  output$vp_dl <- downloadHandler(
    filename = function() paste0("panel_", input$vp_var, ".csv"),
    content = function(file) utils::write.csv(vp_data(), file, row.names = FALSE))

  ## --- Reactives ------------------------------------------------------------
  regs  <- reactive({ req(rv$dat); set_elements(rv$dat, rv$sets, "reg") })
  comms <- reactive({ req(rv$dat); set_elements(rv$dat, rv$sets, "comm") })
  actss <- reactive({ req(rv$dat); set_elements(rv$dat, rv$sets, "acts") })

  macro <- reactive({ req(rv$dat); gtap_macro(rv$dat, rv$sets) })

  ## --- Overview -------------------------------------------------------------
  output$macro_tbl <- DT::renderDataTable(dt_table(macro(), digits = 1, page = 20))

  output$gdp_tbl <- DT::renderDataTable({
    req(rv$dat); dt_table(gtap_gdp_reconciliation(rv$dat, rv$sets), digits = 1, page = 20)
  })

  output$plot_gdp <- renderIPlot({
    m <- macro(); req(m)
    bar_chart(m$`Region name`, m$GDP, "GDP at market prices", "US$ million", n = 30)
  })

  output$plot_open <- renderIPlot({
    m <- macro(); req(m)
    bar_chart(m$`Region name`, m$`Openness ((X+M)/GDP, %)`,
              "Trade openness: exports plus imports over GDP", "%", n = 30)
  })

  ## --- Region profile -------------------------------------------------------
  output$region_ui <- renderUI({
    req(regs())
    selectizeInput("region", "Region", elem_choices(regs(), "Region"), width = "100%",
                   options = list(placeholder = "type to search"))
  })

  output$region_cards <- renderUI({
    req(input$region, macro())
    m <- macro(); i <- match(input$region, m$Region); req(!is.na(i))
    box <- function(lab, val, unit = "") {
      div(style = "display:inline-block;min-width:170px;margin:4px 14px 4px 0;",
          div(style = "font-size:12px;color:#666;", lab),
          div(style = "font-size:20px;font-weight:600;color:#1f4f68;",
              paste0(fmt_num(val, 0), unit)))
    }
    tagList(
      box("GDP (US$m)", m$GDP[i]),
      box("GDP per capita (US$)", m$`GDP per capita (US$)`[i]),
      box("Gross output (US$m)", m$`Gross output (all activities)`[i]),
      box("Gross value added (US$m)", m$`Gross value added (producers' prices)`[i]),
      box("Exports (US$m)", m$`Exports (FOB, incl. margins)`[i]),
      box("Imports (US$m)", m$`Imports (CIF)`[i]),
      box("Openness (%)", m$`Openness ((X+M)/GDP, %)`[i], "%"),
      box("Population (m)", m$`Population (m)`[i])
    )
  })

  act_tbl <- reactive({ req(rv$dat, input$region); gtap_activity_table(rv$dat, input$region, rv$sets) })
  comm_tbl <- reactive({ req(rv$dat, input$region); gtap_commodity_table(rv$dat, input$region, rv$sets) })

  output$act_tbl  <- DT::renderDataTable(dt_table(act_tbl(), digits = 1, page = 20))
  output$comm_tbl <- DT::renderDataTable(dt_table(comm_tbl(), digits = 1, page = 20))
  output$fac_tbl  <- DT::renderDataTable({
    req(rv$dat, input$region); dt_table(gtap_factor_table(rv$dat, input$region), digits = 1, page = 10)
  })

  output$plot_gva <- renderIPlot({
    a <- act_tbl(); req(a)
    bar_chart(a$`Activity name`, a$`Gross value added`,
              "Gross value added by industry", "US$ million", n = 25)
  })
  output$plot_expint <- renderIPlot({
    cm <- comm_tbl(); req(cm)
    bar_chart(cm$`Commodity name`, cm$`Export intensity (% of output)`,
              "Export intensity", "% of output", n = 20)
  })
  output$plot_tariff <- renderIPlot({
    cm <- comm_tbl(); req(cm)
    bar_chart(cm$`Commodity name`, cm$`Applied tariff rate (%)`,
              "Applied tariff on imports", "%", n = 20)
  })
  output$plot_fac <- renderIPlot({
    req(rv$dat, input$region)
    f <- gtap_factor_table(rv$dat, input$region); req(f)
    bar_chart(f$`Endowment name`, f$`Share of gross value added (%)`,
              "Factor shares in value added", "% of GVA", n = 12)
  })

  profile <- reactive({ req(rv$dat, input$region); gtap_trade_profile(rv$dat, input$region) })
  output$partner_tbl <- DT::renderDataTable(dt_table(profile()$partners, digits = 1, page = 15,
                                                     title = "Trade by partner"))
  output$product_tbl <- DT::renderDataTable(dt_table(profile()$products, digits = 1, page = 15,
                                                     title = "Trade by commodity"))

  ## --- Sector across regions ------------------------------------------------
  output$sector_ui <- renderUI({
    req(rv$dat)
    els <- if (identical(input$sector_basis, "acts")) actss() else comms()
    selectizeInput("sector", "Sector", elem_choices(els, "Commodity"), width = "100%",
                   options = list(placeholder = "type to search"))
  })

  sector_tbl <- reactive({
    req(rv$dat, input$sector)
    rr <- regs()
    if (identical(input$sector_basis, "acts")) {
      rows <- lapply(rr, function(r) {
        a <- gtap_activity_table(rv$dat, r, rv$sets)
        if (is.null(a)) return(NULL)
        i <- match(input$sector, a$Activity)
        if (is.na(i)) return(NULL)
        data.frame(Region = r, `Region name` = pretty_elems(r, "Region"),
                   a[i, setdiff(names(a), c("Activity", "Activity name")), drop = FALSE],
                   check.names = FALSE, stringsAsFactors = FALSE)
      })
    } else {
      rows <- lapply(rr, function(r) {
        cm <- gtap_commodity_table(rv$dat, r, rv$sets)
        if (is.null(cm)) return(NULL)
        i <- match(input$sector, cm$Commodity)
        if (is.na(i)) return(NULL)
        data.frame(Region = r, `Region name` = pretty_elems(r, "Region"),
                   cm[i, setdiff(names(cm), c("Commodity", "Commodity name")), drop = FALSE],
                   check.names = FALSE, stringsAsFactors = FALSE)
      })
    }
    rows <- rows[!vapply(rows, is.null, logical(1))]
    if (!length(rows)) return(NULL)
    do.call(rbind, rows)
  })

  output$sector_tbl <- DT::renderDataTable(dt_table(sector_tbl(), digits = 1, page = 20))

  output$plot_sec_out <- renderIPlot({
    s <- sector_tbl(); req(s)
    col <- if ("Gross value added" %in% names(s)) "Gross value added" else "Output (basic prices)"
    bar_chart(s$`Region name`, s[[col]],
              paste0(col, ": ", pretty_elems(input$sector, "Commodity")), "US$ million", n = 30)
  })
  output$plot_sec_trade <- renderIPlot({
    s <- sector_tbl(); req(s)
    req("Net trade (FOB less CIF)" %in% names(s))
    bar_chart(s$`Region name`, s$`Net trade (FOB less CIF)`,
              paste0("Net trade: ", pretty_elems(input$sector, "Commodity")),
              "US$ million (exports less imports)", n = 30)
  })

  ## --- Bilateral trade ------------------------------------------------------
  output$bt_comm_ui <- renderUI({
    req(rv$dat)
    selectizeInput("bt_comm", "Commodity",
                   c(c("All commodities" = ALL_COMM), elem_choices(comms(), "Commodity")),
                   width = "100%", options = list(placeholder = "type to search"))
  })

  bt_matrix <- reactive({
    req(rv$dat, input$bt_comm, input$bt_measure)
    switch(input$bt_measure,
           rate_tariff = gtap_tariff_matrix(rv$dat, input$bt_comm),
           rate_exptax = gtap_exptax_matrix(rv$dat, input$bt_comm),
           rate_margin = gtap_margin_matrix(rv$dat, input$bt_comm),
           gtap_trade_matrix(rv$dat, input$bt_measure, input$bt_comm))
  })

  bt_label <- reactive({
    lab <- names(which(c(
      "Exports, FOB" = "vfob", "Imports, CIF" = "vcif",
      "Exports at basic prices" = "vxsb", "Imports at domestic prices" = "vmsb",
      "Import duty collected" = "tfrv", "Export tax collected" = "xtrv",
      "Applied tariff rate (%)" = "rate_tariff", "Export tax rate (%)" = "rate_exptax",
      "Freight margin (% of FOB)" = "rate_margin") == input$bt_measure))
    paste0(lab, " - ", if (identical(input$bt_comm, ALL_COMM)) "all commodities"
           else pretty_elems(input$bt_comm, "Commodity"))
  })

  output$bt_heat <- renderIPlot({
    m <- bt_matrix(); req(m)
    mm <- m
    if (isTRUE(input$bt_log)) mm <- sign(m) * log10(1 + abs(m))
    heat_map(mm, bt_label(), if (isTRUE(input$bt_log)) "log10 scale" else "")
  })

  output$bt_matrix <- DT::renderDataTable({
    m <- bt_matrix(); req(m)
    df <- as.data.frame.matrix(m)
    names(df) <- pretty_elems(colnames(m), "Importer")
    df <- cbind(Exporter = pretty_elems(rownames(m), "Exporter"), df)
    dt_table(df, digits = if (grepl("^rate", input$bt_measure)) 2 else 0,
             page = 20, filter = "none")
  })

  output$bt_top <- DT::renderDataTable({
    m <- bt_matrix(); req(m)
    dt_table(top_flows(m, 25, "Exporter", "Importer", bt_label()),
             digits = if (grepl("^rate", input$bt_measure)) 2 else 1,
             page = 15, filter = "none")
  })

  ## --- Parameters -----------------------------------------------------------
  output$prm_summary <- DT::renderDataTable({
    req(rv$prm); dt_table(gtap_parameter_summary(rv$prm), digits = 3, page = 25)
  })

  output$prm_pick_ui <- renderUI({
    req(rv$prm)
    codes <- names(rv$prm)
    codes <- codes[vapply(codes, function(z) !is.character(rv$prm[[z]]), logical(1))]
    labs <- vapply(codes, header_label, "")
    selectizeInput("prm_pick", "Parameter", stats::setNames(codes, labs), width = "100%",
                   selected = isolate(input$prm_pick),
                   options = list(placeholder = "type to search"))
  })

  output$prm_note <- renderText({ req(input$prm_pick); header_info(input$prm_pick)$note })

  prm_long <- reactive({
    req(rv$prm, input$prm_pick)
    har_long(rv$prm[[input$prm_pick]], input$prm_pick,
             value_name = header_info(input$prm_pick)$coef)
  })

  output$prm_detail <- DT::renderDataTable(dt_table(prm_long(), digits = 3, page = 15))

  output$prm_plot <- renderIPlot({
    df <- prm_long(); req(df)
    vcol <- names(df)[ncol(df)]
    lab_cols <- grep(" name$", names(df), value = TRUE)
    lab <- if (length(lab_cols)) do.call(paste, c(df[lab_cols], sep = " / ")) else seq_len(nrow(df))
    bar_chart(lab, df[[vcol]], header_info(input$prm_pick)$label, vcol, n = 30)
  })

  ## --- Header browser -------------------------------------------------------
  hb_obj <- reactive({
    key <- input$hb_file %||% "dat"
    if (!key %in% unlist(hb_file_choices(), use.names = FALSE)) return(NULL)
    rv[[key]]
  })

  output$hb_header_ui <- renderUI({
    obj <- hb_obj()
    validate(need(!is.null(obj), "That file has not been loaded."))
    codes <- names(obj)
    labs  <- vapply(codes, header_label, "")
    grp   <- vapply(codes, function(z) header_info(z)$group, "")
    choices <- split(stats::setNames(codes, labs), grp)
    selectizeInput("hb_header", "Header", choices = choices, width = "100%",
                   selected = isolate(input$hb_header),
                   options = list(placeholder = "type to search"))
  })

  hb_x <- reactive({ req(hb_obj(), input$hb_header); hb_obj()[[input$hb_header]] })

  output$hb_filter_ui <- renderUI({
    x <- hb_x(); req(x)
    if (is.character(x) || is.null(dim(x))) return(p(class = "small-note", "No dimensions to filter."))
    filter_ui("hbf_", x, input$hb_header)
  })

  output$hb_pivot_ui <- renderUI({
    x <- hb_x(); req(x)
    if (!identical(input$hb_view, "wide") || is.character(x) || is.null(dim(x))) return(NULL)
    roles <- dim_roles(x, input$hb_header)
    if (length(roles) < 2) return(p(class = "small-note", "Cross-tab needs two dimensions."))
    tagList(
      selectInput("hb_row", "Rows", roles, selected = roles[1]),
      selectInput("hb_col", "Columns", roles, selected = roles[2])
    )
  })

  hb_long <- reactive({
    x <- hb_x(); req(x)
    code <- input$hb_header
    if (is.character(x)) return(har_long(x, code))
    df <- har_long(x, code, value_name = toupper(code))
    apply_filters(df, dim_roles(x, code), input, "hbf_")
  })

  output$hb_title <- renderText({ req(input$hb_header); header_label(input$hb_header) })

  output$hb_desc <- renderUI({
    req(input$hb_header)
    h <- header_info(input$hb_header)
    fromfile <- if (!is.null(rv$meta) && identical(input$hb_file, "dat")) {
      rv$meta$file_description[match(tolower(input$hb_header), rv$meta$code)]
    } else NA_character_
    HTML(paste0(
      "<p><b>Coefficient:</b> ", h$coef, " &nbsp;&nbsp; <b>Units:</b> ", h$units,
      " &nbsp;&nbsp; <b>Indexed over:</b> ", paste(h$dims, collapse = " \u00d7 "), "</p>",
      "<p>", h$note, "</p>",
      if (!is.na(fromfile) && nzchar(fromfile))
        paste0("<p class='small-note'>Name stored in the file: ", fromfile, "</p>") else ""))
  })

  output$hb_tbl <- DT::renderDataTable({
    df <- hb_long(); req(df)
    if (identical(input$hb_view, "wide") && !is.null(input$hb_row) && !is.null(input$hb_col) &&
        !identical(input$hb_row, input$hb_col) &&
        all(c(input$hb_row, input$hb_col) %in% names(df))) {
      vcol <- names(df)[ncol(df)]
      w <- har_wide(df, input$hb_row, input$hb_col, vcol)
      names(w) <- make.unique(pretty_elems(names(w), input$hb_col))
      w <- cbind(stats::setNames(data.frame(pretty_elems(rownames(w), input$hb_row),
                                            stringsAsFactors = FALSE), input$hb_row), w)
      return(dt_table(w, digits = 2, page = 25, filter = "none"))
    }
    dt_table(df, digits = 3, page = 25)
  })

  output$hb_plot <- renderIPlot({
    df <- hb_long(); req(df)
    req(ncol(df) > 0, is.numeric(df[[ncol(df)]]))
    vcol <- names(df)[ncol(df)]
    lab_cols <- grep(" name$", names(df), value = TRUE)
    lab <- if (length(lab_cols)) do.call(paste, c(df[lab_cols], sep = " / ")) else seq_len(nrow(df))
    bar_chart(lab, df[[vcol]], paste0(header_label(input$hb_header), ": largest values"),
              header_info(input$hb_header)$units, n = 25)
  })

  output$hb_dl <- downloadHandler(
    filename = function() paste0(input$hb_header, ".csv"),
    content = function(file) utils::write.csv(hb_long(), file, row.names = FALSE)
  )

  ## --- Simulation results ---------------------------------------------------
  output$sl_file_ui <- renderUI({
    validate(need(length(rv$sol) > 0, "No solution file loaded."))
    fs <- names(rv$sol)
    keep <- isolate(input$sl_file)
    selectizeInput("sl_file", "Solution file", fs, width = "100%",
                   selected = if (!is.null(keep) && keep %in% fs) keep else fs[1],
                   options = list(placeholder = "type to search"))
  })

  sl_obj <- reactive({ req(input$sl_file); rv$sol[[input$sl_file]] })

  ## Keep the chosen variable when the file changes, if that file has it.
  output$sl_var_ui <- renderUI({
    obj <- sl_obj(); req(obj)
    vs <- sort(names(obj))
    keep <- isolate(input$sl_var)
    selectizeInput("sl_var", "Variable", stats::setNames(vs, var_label(vs)),
                   width = "100%",
                   selected = if (!is.null(keep) && keep %in% vs) keep else vs[1],
                   options = list(placeholder = "type to search"))
  })

  sl_x <- reactive({
    obj <- sl_obj(); req(obj, input$sl_var)
    obj[[input$sl_var]]
  })

  ## Remember dimension selections by role, so switching variable or file
  ## keeps you on the same region and sector.
  observe({
    x <- sl_x(); req(x, !is.null(dim(x)))
    isolate(rv$sl_filt <- utils::modifyList(
      rv$sl_filt %||% list(),
      collect_filters(dim_roles(x, ""), input, "slf_")))
  })

  output$sl_filter_ui <- renderUI({
    x <- sl_x(); req(x)
    if (is.null(dim(x))) return(NULL)
    filter_ui("slf_", x, "", prev = isolate(rv$sl_filt))
  })

  sl_long <- reactive({
    x <- sl_x(); req(x)
    unit <- var_units(input$sl_var)
    df <- har_long(x, "", value_name = if (unit == "change") "Change" else "Per cent change")
    if (is.null(dim(x))) return(df)
    df <- apply_filters(df, dim_roles(x, ""), input, "slf_")
    df[order(-abs(df[[ncol(df)]])), , drop = FALSE]
  })

  output$sl_title <- renderText({
    req(input$sl_var)
    paste0(var_label(input$sl_var), "  [", var_units(input$sl_var), "]")
  })

  output$sl_tbl <- DT::renderDataTable(
    dt_table(sl_long(), digits = 3, page = 25,
             fname = paste0(input$sl_file %||% "solution", "_", input$sl_var %||% "var")))

  output$sl_plot <- renderIPlot({
    df <- sl_long(); req(nrow(df) > 0)
    vcol <- names(df)[ncol(df)]
    lab_cols <- grep(" name$", names(df), value = TRUE)
    lab <- if (length(lab_cols)) do.call(paste, c(df[lab_cols], sep = " / ")) else seq_len(nrow(df))
    bar_chart(lab, df[[vcol]],
              paste0(var_label(input$sl_var, FALSE), ": largest movements"), vcol, n = 25)
  })

  ## Path across every loaded solution file, one line per run.
  sl_path_data <- reactive({
    req(input$sl_var, nrow(rv$sol_meta %||% data.frame()) > 0)
    meta <- rv$sol_meta
    roles <- dim_roles(sl_x(), "")
    out <- lapply(seq_len(nrow(meta)), function(i) {
      x <- rv$sol[[meta$Label[i]]][[input$sl_var]]
      if (is.null(x)) return(NULL)
      df <- har_long(x, "", value_name = "Value")
      df <- apply_filters(df, roles, input, "slf_")
      if (!nrow(df)) return(NULL)
      key_cols <- grep(" name$", names(df), value = TRUE)
      key <- if (length(key_cols)) do.call(paste, c(df[key_cols], sep = " / ")) else "value"
      data.frame(Label = meta$Label[i], Case = meta$Case[i], Year = meta$Year[i],
                 Series = key, Value = df$Value, stringsAsFactors = FALSE)
    })
    out <- out[!vapply(out, is.null, logical(1))]
    if (!length(out)) return(NULL)
    res <- do.call(rbind, out)
    res$Case <- factor(res$Case, levels = RD_ROLES)
    res
  })

  output$sl_path_plot <- renderIPlot({
    df <- sl_path_data(); req(df, nrow(df) > 0)
    top <- stats::aggregate(list(m = abs(df$Value)), list(Series = df$Series), max)
    keep <- utils::head(top$Series[order(-top$m)], 8)
    df <- df[df$Series %in% keep, , drop = FALSE]
    req(nrow(df) > 0)
    has_year <- !all(is.na(df$Year))
    ttl <- paste0(var_label(input$sl_var, FALSE), " across the projection")
    if (has_year && nlevels(droplevels(df$Case)) >= 1) {
      p <- ggplot(df, aes(x = Year, y = Value, colour = Case, group = interaction(Case, Series),
                          text = paste0(Series, "<br>", Case, " ", Year, ": ",
                                        formatC(Value, format = "f", digits = 3)))) +
        geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.4) +
        geom_line(linewidth = 0.85) + geom_point(size = 1.7) +
        scale_colour_manual(values = c(Base = "#7d8b93", Rerun = "#2c6e91",
                                       Policy = "#b5442e"), drop = FALSE) +
        labs(title = ttl, x = NULL, y = var_units(input$sl_var), colour = NULL)
      if (length(keep) > 1) p <- p + facet_wrap(~ Series, scales = "free_y")
      p + theme_minimal(base_size = 13) + theme(legend.position = "top")
    } else {
      df$Label <- factor(df$Label, levels = unique(df$Label))
      ggplot(df, aes(x = Label, y = Value, group = Series, colour = Series,
                     text = paste0(Series, "<br>", Label, ": ",
                                   formatC(Value, format = "f", digits = 3)))) +
        geom_line(linewidth = 0.85) + geom_point(size = 1.7) +
        labs(title = ttl, x = NULL, y = var_units(input$sl_var), colour = NULL) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_text(angle = 30, hjust = 1))
    }
  })

  output$sl_dl <- downloadHandler(
    filename = function() paste0(input$sl_file, "_", input$sl_var, ".csv"),
    content = function(file) utils::write.csv(sl_long(), file, row.names = FALSE)
  )

  ## --- Compare databases ----------------------------------------------------

  ## Any two of the loaded databases, not just the first against the second.
  output$cmp_pair_ui <- renderUI({
    have <- db_loaded()
    validate(need(length(have) >= 2,
                  "Load a second database on the first tab to compare against."))
    ch <- stats::setNames(as.character(have), vapply(have, db_title, ""))
    a  <- isolate(input$cmp_a) %||% ""
    b  <- isolate(input$cmp_b) %||% ""
    sel_a <- if (a %in% ch) a else ch[[1]]
    rest  <- setdiff(ch, sel_a)
    sel_b <- if (b %in% rest) b else rest[[1]]
    tagList(
      selectInput("cmp_a", "Compare", ch, selected = sel_a),
      selectInput("cmp_b", "Against", ch, selected = sel_b)
    )
  })

  cmp_pair <- reactive({
    req(input$cmp_a, input$cmp_b)
    ka <- as.integer(input$cmp_a); kb <- as.integer(input$cmp_b)
    validate(need(!is.na(ka) && !is.na(kb) && ka != kb,
                  "Choose two different databases."))
    x <- rv[[db_key(ka, "dat")]]; y <- rv[[db_key(kb, "dat")]]
    req(x, y)
    list(ka = ka, kb = kb, x = x, y = y)
  })

  output$cmp_header_ui <- renderUI({
    pr <- cmp_pair()
    common <- intersect(names(pr$x), names(pr$y))
    same <- common[vapply(common, function(z) {
      a <- pr$x[[z]]; b <- pr$y[[z]]
      is.numeric(a) && is.numeric(b) && identical(dim(a), dim(b))
    }, logical(1))]
    validate(need(length(same) > 0, "No numeric headers with matching dimensions."))
    selectizeInput("cmp_header", "Header",
                   stats::setNames(same, vapply(same, header_label, "")),
                   width = "100%", selected = isolate(input$cmp_header),
                   options = list(placeholder = "type to search"))
  })

  cmp_long <- reactive({
    pr <- cmp_pair(); req(input$cmp_header)
    a <- pr$x[[input$cmp_header]]; b <- pr$y[[input$cmp_header]]
    req(a, b)
    validate(need(is.numeric(a) && is.numeric(b) && identical(dim(a), dim(b)),
                  "That header is not comparable across the two databases."))
    na <- db_title(pr$ka); nb <- db_title(pr$kb)
    df <- har_long(a, input$cmp_header, value_name = na)
    df[[nb]] <- as.vector(b)
    df$Change <- df[[nb]] - df[[na]]
    df$`Per cent change` <- zdiv(df$Change, df[[na]], 100)
    if (identical(input$cmp_metric, "pct")) { df[[na]] <- NULL; df[[nb]] <- NULL }
    if (identical(input$cmp_metric, "lev")) df$`Per cent change` <- NULL
    df[order(-abs(df$Change)), , drop = FALSE]
  })

  output$cmp_tbl <- DT::renderDataTable(dt_table(cmp_long(), digits = 2, page = 25))

  output$cmp_plot <- renderIPlot({
    df <- cmp_long(); req(df)
    pr <- cmp_pair()
    vcol <- if ("Per cent change" %in% names(df)) "Per cent change" else "Change"
    lab_cols <- grep(" name$", names(df), value = TRUE)
    lab <- if (length(lab_cols)) do.call(paste, c(df[lab_cols], sep = " / ")) else seq_len(nrow(df))
    bar_chart(lab, df[[vcol]],
              sprintf("%s: %s versus %s", header_label(input$cmp_header),
                      tolower(db_title(pr$ka)), tolower(db_title(pr$kb))),
              vcol, n = 25)
  })

  ## --- Checks and sets ------------------------------------------------------
  output$check_tbl <- DT::renderDataTable({
    req(rv$dat); dt_table(gtap_checks(rv$dat), digits = 6, page = 20, filter = "none")
  })

  output$set_tbl <- DT::renderDataTable({
    obj <- rv$sets %||% rv$dat
    req(obj)
    codes <- names(obj)
    codes <- codes[vapply(codes, function(z) is.character(obj[[z]]), logical(1))]
    validate(need(length(codes) > 0, "No character sets found."))
    df <- data.frame(
      Set = toupper(codes),
      `What it contains` = vapply(codes, function(z) header_info(z)$label, ""),
      Elements = vapply(codes, function(z) length(obj[[z]]), integer(1)),
      Members = vapply(codes, function(z) {
        e <- obj[[z]]
        s <- paste(utils::head(pretty_elems(e), 12), collapse = ", ")
        if (length(e) > 12) paste0(s, ", ...") else s
      }, ""),
      check.names = FALSE, stringsAsFactors = FALSE)
    dt_table(df, digits = 0, page = 25, filter = "none")
  })

  mapping_tbl <- function(detail, map, role) {
    if (is.null(detail) || is.null(map) || length(detail) != length(map)) return(NULL)
    data.frame(Code = detail, Name = pretty_elems(detail, role),
               `Aggregates into` = pretty_elems(map, role),
               check.names = FALSE, stringsAsFactors = FALSE)
  }
  output$map_reg <- DT::renderDataTable({
    req(rv$sets)
    dt_table(mapping_tbl(rv$sets$dreg, rv$sets$mreg, "Region"), digits = 0, page = 15,
             title = "Regions")
  })
  output$map_comm <- DT::renderDataTable({
    req(rv$sets)
    dt_table(mapping_tbl(rv$sets$dcom, rv$sets$mcom, "Commodity"), digits = 0, page = 15,
             title = "Commodities")
  })

  ## --- About ----------------------------------------------------------------
  output$about <- renderUI(HTML("
<h4>What this is</h4>
<p>A viewer for GEMPACK header-array files that needs no GEMPACK licence, no
ViewHAR, and no clipboard. It reads <code>.har</code>, <code>.prm</code> and
<code>.sl4</code> files with the <code>HARr</code> package and presents them
with plain-language names alongside the four-character header codes.</p>

<h4>How it fits the RunDynam workflow</h4>
<ol>
<li>Build and solve the dynamic model in RunDynam as usual.</li>
<li>Point this app at the run directory. Load the pre-simulation database as
database 1, an updated year's database as database 2, and every
<code>.sl4</code> you want to inspect as solution files.</li>
<li>Use <b>Data checks</b> first on any updated database: if an accounting
identity has drifted, the closure or the shock file is the place to look.</li>
<li>Use <b>Simulation results</b> to read variables period by period, and
<b>Compare databases</b> to see what the levels actually did.</li>
<li>Every table has copy, CSV and Excel buttons, so the hand-off to a note or a
deck is a download rather than a transcription.</li>
</ol>

<h4>Reading the value concepts</h4>
<ul>
<li><b>Basic prices</b>: what the producer receives.</li>
<li><b>Agents' or purchasers' prices</b>: what the buyer pays, including
commodity taxes.</li>
<li><b>Gross output</b>: the column sum of the MAKE matrix at supply prices,
which is identically total production cost.</li>
<li><b>Gross value added</b>: the primary factor bill at agents' prices, that is,
output less intermediate inputs.</li>
<li><b>FOB / CIF</b>: export values before freight, and import values after it.
The gap is the international transport margin.</li>
</ul>

<h4>Extending it</h4>
<p>Names live in <code>R/dictionary.R</code>; derived tables live in
<code>R/indicators.R</code>. Adding a sector aggregation or a new indicator means
editing one list, not touching the app.</p>
"))
}

shinyApp(ui, server)
