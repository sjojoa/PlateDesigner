# PlateDesigner: point-and-click plate layouts, exported as tidyqpcr-style tables.
# Run with: shiny::runApp("~/Documents/Scripts/PlateDesigner")
# (Shiny loads R/plate.R automatically.)
library(shiny)
library(bslib)

well_help <- "A1, A2 · A1-3 (row A, columns 1-3) · A-C:1-3 (rows A-C, columns 1-3) · B (whole row) · :5 (whole column)"

ui <- page_sidebar(
  title = "PlateDesigner", fillable = FALSE,
  sidebar = sidebar(width = 360,
    selectInput("n_wells", "Plate", names(PLATE_FORMATS), selected = "96"),
    hr(),
    h6("Add an assignment"),
    textInput("variable", "Variable name", placeholder = "e.g. sample"),
    textInput("values", "Values (comma-separated)", placeholder = "e.g. S1, S2, S3"),
    numericInput("each", "Repeat each value (times)", 1, min = 1, step = 1),
    radioButtons("by", "Fill direction", inline = TRUE,
                 c("Across rows (A1, A2...)" = "across", "Down columns (A1, B1...)" = "down")),
    textInput("wells", "Wells", placeholder = "e.g. A-C:1-3"),
    helpText(well_help, br(), "Or click a well / drag a box on the plate to fill this in."),
    actionButton("add", "Add to plate", class = "btn-primary"),
    textOutput("preview"),
    hr(),
    fileInput("import", "Import layout CSV", accept = ".csv"),
    downloadButton("dl_csv", "Layout CSV", class = "btn-sm"),
    downloadButton("dl_png", "PNG", class = "btn-sm"),
    downloadButton("dl_pdf", "PDF", class = "btn-sm")
  ),
  # Tell the server when a drag ends; the brush is only read then, so the
  # plot never redraws mid-drag (which used to leave stuck boxes behind).
  tags$script(HTML("let dragging = false;
    $(document).on('mousedown', '#plate', () => { dragging = true; });
    $(document).on('mouseup', () => { if (!dragging) return; dragging = false;
      setTimeout(() => Shiny.setInputValue('plate_mouseup', Date.now(), {priority: 'event'}), 0); });")),
  card(
    plotOutput("plate", height = "520px", click = "plate_click",
               brush = brushOpts("plate_brush", delay = 100, resetOnNew = TRUE)),
    layout_columns(
      selectInput("fill_var", "Colour by", character()),
      checkboxGroupInput("label_vars", "Show in wells", character(), inline = TRUE)),
    uiOutput("errors")
  ),
  card(card_header("Assignments (applied top to bottom; later ones overwrite earlier ones)"),
    DT::DTOutput("rules"),
    div(actionButton("del", "Delete selected", class = "btn-sm"),
        actionButton("clear", "Delete all", class = "btn-sm btn-outline-danger"))),
  card(card_header("Layout table"), DT::DTOutput("table"))
)

server <- function(input, output, session) {
  base <- reactiveVal(blank_plate(96))     # blank, or an imported layout
  rules <- reactiveVal(empty_rules())
  built <- reactive(build_plate(base(), rules()))
  plate <- reactive(built()$plate)

  observeEvent(input$n_wells, {
    if (nrow(base()) != as.integer(input$n_wells)) base(blank_plate(as.integer(input$n_wells)))
  }, ignoreInit = TRUE)

  # Wells currently typed in the Wells box (outlined on the plate).
  typed <- reactive(tryCatch(parse_wells(input$wells, plate()), error = function(e) e))
  output$preview <- renderText({
    w <- typed()
    if (!nzchar(trimws(input$wells))) "" else if (inherits(w, "error")) conditionMessage(w)
    else paste(length(w), "wells:", paste(head(w, 8), collapse = " "), if (length(w) > 8) "...")
  })

  observeEvent(input$add, {
    r <- data.frame(variable = trimws(input$variable), values = input$values,
                    each = max(1L, as.integer(input$each %||% 1)), wells = input$wells,
                    by = input$by, stringsAsFactors = FALSE)
    test <- build_plate(plate(), r)          # check before adding
    if (length(test$errors)) return(showNotification(sub("^#1: ", "", test$errors), type = "error"))
    rules(rbind(rules(), r))
    updateTextInput(session, "wells", value = "")
  })
  observeEvent(input$del, {
    i <- input$rules_rows_selected
    if (length(i)) rules(rules()[-i, , drop = FALSE])
  })
  observeEvent(input$clear, { rules(empty_rules()); base(blank_plate(as.integer(input$n_wells))) })

  redraw <- reactiveVal(0)
  # Mouse: a click toggles one well in the Wells box, a drag replaces it with
  # the box when the mouse is released.
  observeEvent(input$plate_click, {
    w <- nearest_well(plate(), input$plate_click$x, input$plate_click$y)
    if (!length(w)) return()
    cur <- if (inherits(typed(), "error")) character() else typed()
    keep <- if (w %in% cur) setdiff(cur, w) else c(cur, w)
    updateTextInput(session, "wells", value = paste(plate()$well[plate()$well %in% keep], collapse = ", "))
  })
  observeEvent(input$plate_mouseup, {
    b <- input$plate_brush
    if (is.null(b)) return()
    updateTextInput(session, "wells", value = box_text(plate(), b$xmin, b$xmax, b$ymin, b$ymax))
    redraw(redraw() + 1)   # a redraw clears the drawn box (session$resetBrush does not here)
  })

  observeEvent(input$import, {
    r <- tryCatch(read_layout(input$import$datapath), error = function(e) e)
    if (inherits(r, "error")) return(showNotification(conditionMessage(r), type = "error"))
    rules(empty_rules()); base(r$plate)
    updateSelectInput(session, "n_wells", selected = as.character(r$n_wells))
    showNotification(paste("Imported", input$import$name, "as a", r$n_wells, "well plate."))
  })

  known_vars <- character()
  observeEvent(plate(), {
    vars <- variable_names(plate())
    new_vars <- setdiff(vars, known_vars); known_vars <<- vars
    fv <- if (isTruthy(input$fill_var) && input$fill_var %in% vars) input$fill_var else head(new_vars, 1)
    updateSelectInput(session, "fill_var", choices = c("(none)" = "", vars), selected = fv %||% "")
    updateCheckboxGroupInput(session, "label_vars", choices = vars, inline = TRUE,
                             selected = intersect(c(input$label_vars, new_vars), vars))
  })

  output$errors <- renderUI({
    e <- built()$errors
    if (length(e)) div(class = "text-danger", "Not applied after the plate size changed:", tags$ul(lapply(e, tags$li)))
  })

  fig <- function(sel = character()) plot_plate(plate(), input$fill_var, input$label_vars, sel)
  output$plate <- renderPlot({ redraw(); fig(if (inherits(typed(), "error")) character() else typed()) }, res = 96)
  output$rules <- DT::renderDT(rules(), rownames = TRUE, selection = "multiple",
                               options = list(dom = "t", pageLength = 1000, ordering = FALSE))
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
