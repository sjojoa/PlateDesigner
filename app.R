# PlateDesigner: point-and-click plate layouts, exported as tidyqpcr-style tables.
# Run with: shiny::runApp("~/Documents/Scripts/PlateDesigner")
# (Shiny loads R/plate.R automatically.)
library(shiny)
library(bslib)

ui <- page_sidebar(
  title = "PlateDesigner", fillable = FALSE,
  sidebar = sidebar(width = 340,
    selectInput("n_wells", "Plate", names(PLATE_FORMATS), selected = "96"),
    actionButton("new_plate", "New blank plate", class = "btn-sm btn-outline-danger"),
    hr(),
    textInput("new_var", "New variable", placeholder = "e.g. sample, target, dilution"),
    actionButton("add_var", "Add variable", class = "btn-sm"),
    hr(),
    selectInput("var", "Variable to fill", character()),
    radioButtons("fill_mode", NULL, inline = TRUE,
                 c("One value" = "value", "Series" = "series")),
    conditionalPanel("input.fill_mode == 'value'",
      textInput("value", "Value (blank = clear)")),
    conditionalPanel("input.fill_mode == 'series'",
      textInput("values", "Values, comma-separated", placeholder = "S1, S2, S3"),
      selectInput("by", "Fill", c("Well by well across rows" = "across",
                                  "Well by well down columns" = "down",
                                  "Same value along each row" = "row",
                                  "Same value down each column" = "column")),
      numericInput("each", "Repeat each value (replicates)", 1, min = 1, step = 1)),
    actionButton("apply", "Fill selected wells", class = "btn-primary"),
    hr(),
    fileInput("import", "Import layout CSV", accept = ".csv"),
    downloadButton("dl_csv", "Layout CSV", class = "btn-sm"),
    downloadButton("dl_png", "PNG", class = "btn-sm"),
    downloadButton("dl_pdf", "PDF", class = "btn-sm")
  ),
  card(
    card_header("Drag to select a block, click a well to toggle it. Bare letters/numbers below pick whole rows/columns."),
    layout_columns(col_widths = c(5, 3, 2, 2),
      textInput("sel_text", NULL, placeholder = "Select by text, e.g. A1:B6, C, 12"),
      actionButton("sel_go", "Select", class = "btn-sm"),
      checkboxInput("sel_add", "Add to selection", FALSE),
      actionButton("sel_clear", "Clear selection", class = "btn-sm")),
    plotOutput("plate", height = "520px", click = "plate_click",
               brush = brushOpts("plate_brush", resetOnNew = TRUE)),
    layout_columns(
      selectInput("fill_var", "Colour by", character()),
      checkboxGroupInput("label_vars", "Show in wells", character(), inline = TRUE)),
    textOutput("status")
  ),
  card(card_header("Layout table"), DT::DTOutput("table"))
)

server <- function(input, output, session) {
  plate <- reactiveVal(blank_plate(96))
  selected <- reactiveVal(character())
  msg <- reactiveVal("")

  try_do <- function(expr) tryCatch(expr, error = function(e) { msg(conditionMessage(e)); NULL })

  known_vars <- character()
  observeEvent(plate(), {
    vars <- variable_names(plate())
    new_vars <- setdiff(vars, known_vars); known_vars <<- vars
    keep <- function(x) if (isTruthy(x) && all(x %in% vars)) x else NULL
    updateSelectInput(session, "var", choices = vars, selected = keep(input$var) %||% tail(vars, 1))
    updateSelectInput(session, "fill_var", choices = c("(none)" = "", vars), selected = keep(input$fill_var) %||% "")
    updateCheckboxGroupInput(session, "label_vars", choices = vars, inline = TRUE,
                             selected = intersect(c(input$label_vars, new_vars), vars))
  })

  observeEvent(input$new_plate, {
    plate(blank_plate(as.integer(input$n_wells))); selected(character())
    msg(paste("New", input$n_wells, "well plate."))
  })
  observeEvent(input$add_var, {
    p <- try_do(add_variable(plate(), input$new_var))
    if (!is.null(p)) {
      plate(p); updateTextInput(session, "new_var", value = "")
      msg(paste("Added variable", trimws(input$new_var)))
    }
  })

  set_sel <- function(w) selected(if (isTRUE(input$sel_add)) union(selected(), w) else w)
  observeEvent(input$plate_brush, {
    b <- input$plate_brush
    set_sel(wells_in_box(plate(), b$xmin, b$xmax, b$ymin, b$ymax))
  })
  observeEvent(input$plate_click, {
    w <- nearest_well(plate(), input$plate_click$x, input$plate_click$y)
    if (length(w)) selected(if (w %in% selected()) setdiff(selected(), w) else union(selected(), w))
  })
  observeEvent(input$sel_go, { w <- try_do(parse_wells(input$sel_text, plate())); if (!is.null(w)) set_sel(w) })
  observeEvent(input$sel_clear, selected(character()))

  observeEvent(input$apply, {
    if (!length(selected())) return(msg("Select some wells first."))
    if (!isTruthy(input$var)) return(msg("Add a variable first."))
    p <- try_do(if (input$fill_mode == "value") {
      assign_value(plate(), selected(), input$var, trimws(input$value))
    } else {
      fill_series(plate(), selected(), input$var, strsplit(input$values, ",")[[1]],
                  by = input$by, each = max(1, as.integer(input$each %||% 1)))
    })
    if (!is.null(p)) { plate(p); msg(paste("Filled", length(selected()), "wells of", input$var)) }
  })

  observeEvent(input$import, {
    r <- try_do(read_layout(input$import$datapath))
    if (!is.null(r)) {
      plate(r$plate); selected(character())
      updateSelectInput(session, "n_wells", selected = as.character(r$n_wells))
      msg(paste("Imported", input$import$name, "as a", r$n_wells, "well plate."))
    }
  })

  fig <- function(sel = character())
    plot_plate(plate(), input$fill_var, input$label_vars, sel)
  output$plate <- renderPlot(fig(selected()), res = 96)
  output$status <- renderText(paste0(length(selected()), " wells selected. ", msg()))
  output$table <- DT::renderDT(plate(), rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE))

  stamp <- function(ext) function() paste0("plate_layout_", format(Sys.Date()), ".", ext)
  output$dl_csv <- downloadHandler(stamp("csv"), function(file) write_layout(plate(), file))
  dims <- function() { d <- plate_dims(nrow(plate())); c(w = 1.1 * d[["cols"]] + 1, h = 1.1 * d[["rows"]] + 2) }
  output$dl_png <- downloadHandler(stamp("png"), function(file)
    ggplot2::ggsave(file, fig(), width = dims()[["w"]], height = dims()[["h"]], dpi = 200, bg = "white"))
  output$dl_pdf <- downloadHandler(stamp("pdf"), function(file)
    ggplot2::ggsave(file, fig(), width = dims()[["w"]], height = dims()[["h"]]))
}

shinyApp(ui, server)
