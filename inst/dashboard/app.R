# Flex run dashboard. Open with elmflex::run_dashboard().
# Reads the bridge's run log (one row per finished run). On the robot Mac
# the bridge keeps it in ~/Library/Application Support/elmflex/runs_log.csv;
# set ELMFLEX_RUN_LOG to read another file. "Rebuild from eLabFTW" reads
# the "Flex run" fields of the experiments instead.
library(shiny)
library(elmflex)
`%||%` <- function(x, y) if (is.null(x)) y else x

log_path <- Sys.getenv("ELMFLEX_RUN_LOG")
if (!nzchar(log_path)) {
  mac <- path.expand("~/Library/Application Support/elmflex/runs_log.csv")
  log_path <- if (file.exists(mac)) mac else "runs_log.csv"
}
cfg <- tryCatch(bridge_config(flex_host = Sys.getenv("FLEX_HOST", "simulator")), error = function(e) NULL)

# Colours: success / failure carry meaning, so status colours with labels.
col_ok <- "#257de0"
col_fail <- "#ec4647"
col_stop <- "#999999"

bars <- function(tab, main, ylab, col = col_ok, horiz = TRUE) {
  op <- par(mar = c(4, if (horiz) 12 else 4, 3, 1), las = 1)
  on.exit(par(op))
  if (!length(tab) || all(tab == 0)) {
    plot.new(); title(main); text(0.5, 0.5, "No runs in this selection", col = "#666666")
    return(invisible())
  }
  top <- max(if (is.matrix(tab)) colSums(tab) else tab, na.rm = TRUE) * if (is.matrix(tab)) 1.3 else 1.05
  lim <- c(0, top)
  barplot(tab, horiz = horiz, main = main, xlim = if (horiz) lim, ylim = if (!horiz) lim, xlab = if (horiz) ylab else "", ylab = if (horiz) "" else ylab,
          col = col, border = NA, cex.names = 0.85)
  if (is.matrix(tab)) legend("bottomright", legend = rownames(tab), fill = col, border = NA, bty = "n")
}

ui <- fluidPage(
  titlePanel("Opentrons Flex runs"),
  fluidRow(
    column(3, dateRangeInput("dates", "Runs started", start = Sys.Date() - 120, end = Sys.Date())),
    column(3, selectInput("owner", "Student", choices = "All")),
    column(3, selectInput("protocol", "Protocol", choices = "All")),
    column(3, checkboxInput("practice", "Include practice runs", FALSE),
           actionButton("rebuild", "Rebuild from eLabFTW"),
           downloadButton("report", "Class report"))
  ),
  fluidRow(column(12, uiOutput("tiles"))),
  fluidRow(
    column(6, plotOutput("by_owner", height = 320)),
    column(6, plotOutput("by_protocol", height = 320))
  ),
  fluidRow(
    column(6, plotOutput("per_week", height = 280)),
    column(6, plotOutput("tips_week", height = 280))
  ),
  h4("Runs"),
  tableOutput("table"),
  helpText("Run log: ", log_path)
)

server <- function(input, output, session) {
  runs <- reactiveVal(runs_log(path = log_path))
  observeEvent(input$rebuild, {
    if (is.null(cfg)) {
      showNotification("Set ELABFTW_URL and ELABFTW_API_KEY in ~/.Renviron first.", type = "error")
      return()
    }
    r <- tryCatch(runs_from_elab(cfg), error = function(e) {
      showNotification(conditionMessage(e), type = "error"); NULL
    })
    if (!is.null(r)) runs(r)
  })
  observe({
    r <- runs()
    updateSelectInput(session, "owner", choices = c("All", sort(unique(r$owner))))
    updateSelectInput(session, "protocol", choices = c("All", sort(unique(r$protocol))))
  })
  shown <- reactive({
    r <- runs()
    d <- as.Date(r$started)
    keep <- is.na(d) | (d >= input$dates[1] & d <= input$dates[2])
    if (!isTRUE(input$practice)) keep <- keep & !r$practice
    if (!identical(input$owner, "All")) keep <- keep & r$owner == input$owner
    if (!identical(input$protocol, "All")) keep <- keep & r$protocol == input$protocol
    r[keep, , drop = FALSE]
  })

  output$tiles <- renderUI({
    r <- shown()
    tile <- function(label, value) {
      div(style = "display:inline-block;min-width:150px;margin:8px 24px 8px 0",
          div(style = "font-size:12px;color:#666", label), div(style = "font-size:28px;font-weight:600", value))
    }
    ok <- sum(r$outcome == "succeeded")
    tagList(
      tile("Runs", nrow(r)),
      tile("Succeeded", if (nrow(r)) sprintf("%d (%.0f%%)", ok, 100 * ok / nrow(r)) else "0"),
      tile("Robot time", sprintf("%.1f h", sum(r$minutes, na.rm = TRUE) / 60)),
      tile("Tips used", format(sum(r$tips, na.rm = TRUE), big.mark = ",")),
      tile("Students", length(unique(r$owner)))
    )
  })

  outcome_table <- function(r, by) {
    lv <- c("succeeded", "failed", "stopped")
    t <- table(factor(r$outcome, levels = lv), r[[by]])
    t[, order(colSums(t)), drop = FALSE]
  }
  output$by_owner <- renderPlot(bars(outcome_table(shown(), "owner"), "Runs per student", "Runs",
                                     col = c(col_ok, col_fail, col_stop)))
  output$by_protocol <- renderPlot({
    r <- shown()
    if (!nrow(r)) return(bars(integer(), "Failed runs per protocol (%)", "%"))
    s <- runs_summary(r, "protocol")
    s <- s[!is.na(s$failure_rate), ]
    v <- stats::setNames(s$failure_rate, sprintf("%s (n=%d)", s$protocol, s$succeeded + s$failed))
    bars(sort(v), "Failed runs per protocol (%, stopped runs not counted)", "% of finished runs", col = col_fail)
  })
  week <- function(r) format(as.Date(r$started), "%Y-%W")
  output$per_week <- renderPlot({
    r <- shown()
    r <- r[!is.na(r$started), ]
    bars(if (nrow(r)) tapply(r$minutes, week(r), sum, na.rm = TRUE) / 60 else integer(),
         "Robot hours per week (year-week)", "Hours", horiz = FALSE)
  })
  output$tips_week <- renderPlot({
    r <- shown()
    r <- r[!is.na(r$started), ]
    bars(if (nrow(r)) tapply(r$tips, week(r), sum, na.rm = TRUE) else integer(),
         "Tips per week (year-week)", "Tips", horiz = FALSE)
  })
  # The class report for the dates and student picked above (print it to
  # PDF from the browser).
  output$report <- downloadHandler(
    filename = function() sprintf("flex_report_%s_to_%s.html", input$dates[1], input$dates[2]),
    content = function(file) {
      rcfg <- cfg %||% list(report_dir = tempdir())
      class_report(rcfg, from = input$dates[1], to = input$dates[2],
                   students = if (identical(input$owner, "All")) NULL else input$owner,
                   practice = isTRUE(input$practice), runs = runs(), file = file)
    }
  )
  output$table <- renderTable({
    r <- shown()
    if (!nrow(r)) return(NULL)
    r <- r[order(r$started, decreasing = TRUE), ]
    data.frame(Started = format(r$started, "%Y-%m-%d %H:%M"), Experiment = r$experiment, Title = r$title,
               Student = r$owner, Protocol = r$protocol, Outcome = r$outcome, Minutes = r$minutes,
               Tips = as.integer(r$tips), Samples = as.integer(r$samples), Errors = r$errors, check.names = FALSE)
  }, digits = 1)
}

shinyApp(ui, server)
