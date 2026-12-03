# Sample picker for the Opentrons Flex.
# Run with elmflex::run_picker(), or as the always-on service the macOS
# installer sets up (http://localhost:3838). The bridge
# (elmflex::bridge_run()) must be running on the computer the Flex is
# plugged into. Experiments are made with the bridge's eLabFTW account, so
# the student's name goes into the title and the body.
library(shiny)
library(elmflex)

# The picker only talks to eLabFTW, so it runs without a robot address.
cfg <- bridge_config(flex_host = Sys.getenv("FLEX_HOST", "simulator"))

load_items <- function() {
  items <- elab_items(cfg)
  data.frame(
    id = vapply(items, function(i) as.integer(i$id), integer(1)),
    title = vapply(items, function(i) i$title %||% "", character(1)),
    category = vapply(items, function(i) i$category_title %||% "", character(1)),
    stringsAsFactors = FALSE
  )
}
`%||%` <- function(x, y) if (is.null(x)) y else x

ui <- fluidPage(
  titlePanel("Send samples to the Opentrons Flex"),
  sidebarLayout(
    sidebarPanel(
      textInput("who", "Your name"),
      textInput("title", "Experiment title", paste("Flex run", format(Sys.Date()))),
      selectInput("protocol", "Protocol", choices = NULL),
      actionButton("refresh", "Reload from eLabFTW"),
      hr(),
      textAreaInput("barcodes", "Scan barcodes (one per line)", rows = 4,
                    placeholder = "Click here and scan tubes; each scan adds a line"),
      actionButton("select_scanned", "Tick scanned samples"),
      uiOutput("scan_result"),
      hr(),
      actionButton("send", "Send to robot", class = "btn-primary"),
      helpText("Creates an eLabFTW experiment with the ticked samples and marks it",
               "ready. The robot then waits for you to press Play."),
      uiOutput("result")
    ),
    mainPanel(
      h4("Tick the samples"),
      DT::DTOutput("samples")
    )
  )
)

server <- function(input, output, session) {
  items <- reactiveVal(load_items())
  observeEvent(input$refresh, items(load_items()))

  observe({
    it <- items()
    p <- it[it$category == cfg$protocol_category, ]
    updateSelectInput(session, "protocol", choices = stats::setNames(p$id, p$title))
  })

  sample_rows <- reactive({
    it <- items()
    it[!it$category %in% c(cfg$protocol_category, cfg$equipment_category, cfg$labware_category,
                           cfg$consumables_category), ]
  })

  observeEvent(input$select_scanned, {
    codes <- strsplit(input$barcodes %||% "", "[\r\n]+")[[1]]
    ids <- elab_find_by_barcode(cfg, codes)
    rows <- which(sample_rows()$id %in% ids)
    DT::selectRows(DT::dataTableProxy("samples"), union(input$samples_rows_selected, rows))
    missing <- names(ids)[is.na(ids)]
    output$scan_result <- renderUI(tags$p(
      sprintf("%d of %d codes matched.", sum(!is.na(ids)), length(ids)),
      if (length(missing)) tags$span(class = "text-danger", "Not found: ", paste(missing, collapse = ", "))
    ))
  })

  output$samples <- DT::renderDT({
    DT::datatable(sample_rows(), rownames = FALSE,
                  selection = "multiple", filter = "top")
  })

  observeEvent(input$send, {
    s <- sample_rows()[input$samples_rows_selected, ]
    who <- trimws(input$who %||% "")
    if (!nzchar(who)) {
      output$result <- renderUI(tags$p(class = "text-danger", "Type your name first."))
      return()
    }
    if (!nrow(s)) {
      output$result <- renderUI(tags$p(class = "text-danger", "Tick at least one sample."))
      return()
    }
    id <- tryCatch(
      {
        id <- elab_prepare_experiment(cfg, sprintf("%s (%s)", input$title, who), as.integer(input$protocol), s$id,
                                      ready = FALSE)
        elab_append_body(cfg, id, sprintf("<p>Prepared by %s with the sample picker.</p>", htmltools::htmlEscape(who)))
        elab_set_status(cfg, id, cfg$status_ready)
        id
      },
      error = function(e) {
        output$result <- renderUI(tags$p(class = "text-danger", conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(id)) {
      url <- sprintf("%s/experiments.php?mode=view&id=%s", cfg$elab_url, id)
      output$result <- renderUI(tags$p("Sent ", nrow(s), " samples. ",
                                       tags$a(href = url, target = "_blank", "Open experiment")))
    }
  })
}

shinyApp(ui, server)
