# PlateDesigner: point-and-click plate layouts, exported as tidyqpcr-style tables.
# Run with: shiny::runApp("path/to/PlateDesigner")
# (Shiny loads R/plate.R automatically.)
library(shiny)
library(bslib)


# A label with a "?" that opens a help box when clicked (or focused + Enter).
help_label <- function(text, help) tagList(text, " ", popover(
  tags$span("?", tabindex = "0", role = "button", `aria-label` = paste("Help:", text),
            class = "badge rounded-pill text-bg-secondary", style = "cursor: pointer;"),
  help, title = text, placement = "right"))

# Two-column help table: list of c(example, meaning).
help_table <- function(ex, head = c("Type", "Gives"), ...) tagList(
  tags$table(class = "table table-sm small mb-0",
    tags$thead(tags$tr(tags$th(head[1]), tags$th(head[2]))),
    tags$tbody(lapply(ex, function(e) tags$tr(tags$td(tags$code(e[1], style = "white-space: nowrap;")), tags$td(e[2]))))),
  ...)

values_help <- help_table(list(c("S1, S2, NTC", "plain text"), c("1-4", "1, 2, 3, 4"),
             c("seq(1, 10, by = 3)", "1, 4, 7, 10"), c("S(1-3)", "S1, S2, S3"),
             c("S(1-2)_(1-2)", "S1_1, S1_2, S2_1, S2_2"), c('"S(1-2)"', "S(1-2), kept as typed")))

wells_help <- help_table(list(
    c("A1, A2", "those wells"), c("A1-3", "row A, columns 1-3"), c("A-C:1-3", "rows A-C, columns 1-3"),
    c("A:5, A-C:5", "row(s), column 5"), c("B, B-D", "whole row(s)"), c(":5, :1-3", "whole column(s)"),
    c("A1:C3, A1-C3", "block from corner A1 to C3"), c("AA1-4", "two-letter rows on big plates (A-Z, then AA-AF)")),
  head = c("Type", "Means"),
  tags$p(class = "small mt-2 mb-1", "Mix them with commas, e.g. ", tags$code("A1-3, C, :12")),
  tags$p(class = "small mb-0", tags$b("Mouse:"), " click a well to add or remove it; drag a box to select a block."))

colours_help <- help_table(list(
    c("#E41A1C, #377EB8, #4DAF4A", "one colour per value, in order"),
    c("#E41A1C", "the same colour for every value"),
    c("#E41A1C, , #4DAF4A", "blank = default colour for that value"),
    c("#F00", "short HEX also works")),
  head = c("Type", "Means"),
  tags$p(class = "small mt-2 mb-1", "Leave the box empty to keep the current colours."),
  tags$p(class = "small mb-0", "You can also click a colour square under the plate to pick a colour."))

ui <- page_sidebar(
  title = "PlateDesigner", fillable = FALSE,
  sidebar = sidebar(width = 360,
    selectInput("n_wells", "Plate", c(setNames(names(PLATE_FORMATS), paste(names(PLATE_FORMATS), "wells")),
                                      "Custom (rows x columns)" = "custom"), selected = "96"),
    conditionalPanel("input.n_wells == 'custom'",
      layout_columns(
        numericInput("custom_rows", paste0("Rows (1-", length(ROW_LABELS), ")"), 8, min = 1, max = length(ROW_LABELS)),
        numericInput("custom_cols", paste0("Columns (1-", MAX_COLS, ")"), 12, min = 1, max = MAX_COLS))),
    actionButton("clear", "Clear whole plate", class = "btn-sm btn-outline-danger"),
    hr(),
    h6(textOutput("form_title", inline = TRUE)),
    textInput("variable", "Variable name", placeholder = "e.g. sample"),
    textInput("values", help_label("Values (comma-separated)", values_help), placeholder = "e.g. S1, S2, S3"),
    div(class = "small text-muted", style = "margin-top: -0.75rem; margin-bottom: 0.75rem;", textOutput("values_preview")),
    textInput("colours", help_label("Colours (optional, HEX)", colours_help), placeholder = "e.g. #E41A1C, #377EB8"),
    checkboxInput("diff_each", "Different repeats per value", FALSE),
    conditionalPanel("!input.diff_each",
      numericInput("each", "Repeat each value (times)", 1, min = 1, step = 1)),
    conditionalPanel("input.diff_each",
      textInput("each_list", "Repeats per value (comma-separated, one per value)", placeholder = "e.g. 3, 2, 1")),
    radioButtons("by", "Fill direction", inline = TRUE,
                 c("Across rows (A1, A2...)" = "across", "Down columns (A1, B1...)" = "down")),
    textInput("wells", help_label("Wells", wells_help), placeholder = "e.g. A-C:1-3"),
    helpText("Or click / drag on the plate."),
    div(actionButton("add", "Add to plate", class = "btn-primary"), uiOutput("cancel_ui", inline = TRUE)),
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
      setTimeout(() => Shiny.setInputValue('plate_mouseup', Date.now(), {priority: 'event'}), 0); });
    // Legend: a colour square opens the system colour picker; the arrow resets one value.
    $(document).on('change', '.pd-swatch', e => Shiny.setInputValue('pick_colour',
      {value: e.target.getAttribute('data-value'), colour: e.target.value}, {priority: 'event'}));
    $(document).on('click', '.pd-reset', e => { e.preventDefault(); Shiny.setInputValue('reset_colour',
      e.currentTarget.getAttribute('data-value'), {priority: 'event'}); });")),
  card(
    plotOutput("plate", height = "520px", click = "plate_click",
               brush = brushOpts("plate_brush", delay = 100, resetOnNew = TRUE)),
    uiOutput("legend"),
    layout_columns(
      selectInput("fill_var", "Colour by", character()),
      checkboxGroupInput("label_vars", "Show in wells", character(), inline = TRUE),
      numericInput("label_pt", "Well text size (pt, empty = fit to well)", NA, min = 1, max = 72, step = 1)),
    uiOutput("errors")
  ),
  card(card_header("Assignments: click one to edit it (applied top to bottom; later ones overwrite earlier ones)"),
    DT::DTOutput("rules"),
    div(actionButton("del", "Delete selected", class = "btn-sm"))),
  card(card_header("Layout table"), DT::DTOutput("table"))
)

server <- function(input, output, session) {
  base <- reactiveVal(blank_plate(96))     # blank, or an imported layout
  rules <- reactiveVal(empty_rules())
  built <- reactive(build_plate(base(), rules()))
  plate <- reactive(built()$plate)

  # The plate size picked in the sidebar. Debounced so that several inputs
  # changed together (e.g. by an import) settle before the plate is resized.
  new_blank <- function() if (input$n_wells == "custom") blank_plate(rows = input$custom_rows, cols = input$custom_cols)
                          else blank_plate(as.integer(input$n_wells))
  size_choice <- debounce(reactive(list(input$n_wells, input$custom_rows, input$custom_cols)), 300)
  observeEvent(size_choice(), {
    b <- tryCatch(new_blank(), error = function(e) e)
    if (inherits(b, "error")) return(showNotification(conditionMessage(b), type = "error"))
    if (identical(plate_shape(b), plate_shape(base()))) return()
    old <- base(); new <- resize_plate(old, b)   # keep imported values on the new size
    lost <- sum(!is.na(as.matrix(old[!old$well %in% new$well, variable_names(old), drop = FALSE])))
    if (lost) showNotification(paste(lost, if (lost == 1) "imported value was" else "imported values were", "outside the new plate and dropped."), type = "warning")
    base(new)
  }, ignoreInit = TRUE)
  # Switching to Custom starts from the current plate's shape.
  observeEvent(input$n_wells, if (input$n_wells == "custom") {
    d <- plate_shape(base())
    updateNumericInput(session, "custom_rows", value = d[["rows"]])
    updateNumericInput(session, "custom_cols", value = d[["cols"]])
  }, ignoreInit = TRUE)

  # Wells currently typed in the Wells box (outlined on the plate).
  typed <- reactive(tryCatch(parse_wells(input$wells, plate()), error = function(e) e))
  output$preview <- renderText({
    w <- typed()
    if (!nzchar(trimws(input$wells))) "" else if (inherits(w, "error")) conditionMessage(w)
    else paste(length(w), "wells:", paste(head(w, 8), collapse = " "), if (length(w) > 8) "...")
  })

  # Which assignment the form is editing (NULL = adding a new one).
  editing <- reactiveVal(NULL)
  stop_editing <- function() {
    editing(NULL)
    DT::selectRows(DT::dataTableProxy("rules"), NULL)
    updateActionButton(session, "add", label = "Add to plate")
  }
  output$form_title <- renderText(if (is.null(editing())) "Add an assignment" else paste("Editing assignment", editing()))
  output$cancel_ui <- renderUI(if (!is.null(editing())) actionButton("cancel_edit", "Cancel", class = "btn-sm"))
  observeEvent(input$cancel_edit, stop_editing())

  # The user's colours: list(variable = c(value = "#RRGGBB", ...)).
  colours <- reactiveVal(list())
  set_colours <- function(var, cl) {      # cl: value -> colour, NA = back to default
    m <- colours(); cur <- m[[var]] %||% character()
    cur[names(cl)] <- cl
    m[[var]] <- cur[!is.na(cur)]
    colours(m)
  }
  fill_colours <- function() if (isTruthy(input$fill_var)) colours()[[input$fill_var]]

  observeEvent(input$add, {
    each <- if (isTRUE(input$diff_each)) input$each_list else as.character(input$each %||% 1)
    r <- data.frame(variable = trimws(input$variable), values = input$values,
                    each = gsub("\\s+", " ", trimws(each)), wells = input$wells,
                    by = input$by, stringsAsFactors = FALSE)
    new <- rules(); i <- editing() %||% (nrow(new) + 1)
    new[i, ] <- r
    err <- grep(paste0("^#", i, ": "), build_plate(base(), new)$errors, value = TRUE)   # check before saving
    if (length(err)) return(showNotification(sub("^#[0-9]+: ", "", err), type = "error"))
    cl <- tryCatch(parse_colours(input$colours, parse_values(input$values)), error = function(e) e)
    if (inherits(cl, "error")) return(showNotification(conditionMessage(cl), type = "error"))
    set_colours(r$variable, cl)
    updateTextInput(session, "colours", value = "")
    rules(new)
    stop_editing()
    updateTextInput(session, "wells", value = "")
  })
  output$values_preview <- renderText({
    if (!nzchar(trimws(input$values))) return("")
    v <- tryCatch(parse_values(input$values), error = function(e) e)
    if (inherits(v, "error")) conditionMessage(v)
    else paste0(length(v), " value", if (length(v) > 1) "s", ": ", paste(head(v, 12), collapse = ", "), if (length(v) > 12) ", ...")
  })
  # Clicking an assignment loads it into the form; clicking it again cancels.
  observeEvent(input$rules_rows_selected, ignoreNULL = FALSE, {
    i <- input$rules_rows_selected
    if (!length(i)) { if (!is.null(editing())) stop_editing(); return() }
    x <- rules()[i, ]
    multi <- grepl(",", x$each)
    updateTextInput(session, "variable", value = x$variable)
    updateTextInput(session, "values", value = x$values)
    updateCheckboxInput(session, "diff_each", value = multi)
    if (multi) updateTextInput(session, "each_list", value = x$each)
    else updateNumericInput(session, "each", value = as.integer(x$each))
    updateRadioButtons(session, "by", selected = x$by)
    updateTextInput(session, "wells", value = x$wells)
    vals <- tryCatch(unique(parse_values(x$values)), error = function(e) character())
    own <- colours()[[x$variable]]
    updateTextInput(session, "colours", value =
      if (any(vals %in% names(own))) paste(ifelse(vals %in% names(own), own[vals], ""), collapse = ", ") else "")
    editing(i)
    updateActionButton(session, "add", label = paste("Update assignment", i))
  })
  observeEvent(input$del, {
    i <- input$rules_rows_selected
    if (length(i)) { rules(rules()[-i, , drop = FALSE]); stop_editing() }
  })
  observeEvent(input$clear, showModal(modalDialog(
    "This removes every assignment (and any imported layout). Download the CSV first if you want to keep it.",
    title = "Clear the whole plate?",
    footer = tagList(modalButton("Cancel"), actionButton("clear_ok", "Clear plate", class = "btn-danger")))))
  observeEvent(input$clear_ok, {
    removeModal(); stop_editing()
    rules(empty_rules()); colours(list()); base(tryCatch(new_blank(), error = function(e) blank_plate(96)))
    updateTextInput(session, "wells", value = "")
  })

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
    rules(empty_rules()); base(r$plate); colours(r$colours); stop_editing()
    d <- plate_shape(r$plate)
    updateSelectInput(session, "n_wells", selected = r$format)
    updateNumericInput(session, "custom_rows", value = d[["rows"]])
    updateNumericInput(session, "custom_cols", value = d[["cols"]])
    showNotification(paste0("Imported ", input$import$name, " (", d[["rows"]], " x ", d[["cols"]], " wells)."))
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

  observeEvent(input$pick_colour, if (isTruthy(input$fill_var))
    set_colours(input$fill_var, setNames(normalize_hex(input$pick_colour$colour), input$pick_colour$value)))
  observeEvent(input$reset_colour, if (isTruthy(input$fill_var))
    set_colours(input$fill_var, setNames(NA_character_, input$reset_colour)))
  observeEvent(input$reset_all_colours, colours(list()))

  # Clickable legend under the plate (exports draw ggplot's own legend).
  output$legend <- renderUI({
    lv <- fill_levels(plate(), input$fill_var)
    if (!length(lv)) return(NULL)
    pal <- fill_palette(lv, fill_colours()); own <- names(fill_colours())
    div(class = "d-flex flex-wrap align-items-center gap-3 small",
      tags$b(input$fill_var),
      lapply(lv, function(v) tags$span(class = "d-inline-flex align-items-center gap-1",
        tags$input(type = "color", class = "pd-swatch", value = tolower(pal[[v]]), `data-value` = v,
                   title = paste("Pick a colour for", v), `aria-label` = paste("Colour for", v),
                   style = "width: 1.6rem; height: 1.6rem; padding: 0; border: 1px solid #999; cursor: pointer;"),
        v,
        if (v %in% own) tags$a(href = "#", class = "pd-reset text-decoration-none", `data-value` = v,
                               title = paste("Back to the default colour for", v), "\u21ba"))),
      if (length(unlist(colours()))) actionLink("reset_all_colours", "Reset all colours"))
  })

  output$errors <- renderUI({
    e <- built()$errors
    if (length(e)) div(class = "text-danger", "Not applied after the plate size changed:", tags$ul(lapply(e, tags$li)))
  })

  fig <- function(sel = character(), well_in, show_legend = TRUE)
    plot_plate(plate(), input$fill_var, input$label_vars, sel, well_in = well_in, label_pt = input$label_pt,
               colours = fill_colours(), show_legend = show_legend)
  output$plate <- renderPlot({
    redraw()
    d <- plate_shape(plate())   # on screen: one well's share of the 520 px tall plot, at 96 px per inch
    w <- min((session$clientData$output_plate_width %||% 800) / (d[["cols"]] + 1), 400 / (d[["rows"]] + 1)) / 96
    fig(if (inherits(typed(), "error")) character() else typed(), w, show_legend = FALSE)
  }, res = 96)
  output$rules <- DT::renderDT({ r <- rules(); rownames(r) <- NULL; r }, rownames = TRUE, selection = "single",
                               options = list(dom = "t", pageLength = 1000, ordering = FALSE))
  output$table <- DT::renderDT(plate(), rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE))

  stamp <- function(ext) function() paste0("plate_layout_", format(Sys.Date()), ".", ext)
  output$dl_csv <- downloadHandler(stamp("csv"), function(file) write_layout(plate(), file, colours()))
  dims <- function() {   # ~1.1 inch per well, shrunk so big plates stay under 20 inches wide
    d <- plate_shape(plate()); f <- min(1, 20 / (1.1 * d[["cols"]] + 1))
    c(w = f * (1.1 * d[["cols"]] + 1), h = f * (1.1 * d[["rows"]]) + 2, well = f * 1.1)
  }
  output$dl_png <- downloadHandler(stamp("png"), function(file)
    ggplot2::ggsave(file, fig(well_in = dims()[["well"]]), width = dims()[["w"]], height = dims()[["h"]], dpi = 200, bg = "white"))
  output$dl_pdf <- downloadHandler(stamp("pdf"), function(file)
    ggplot2::ggsave(file, fig(well_in = dims()[["well"]]), width = dims()[["w"]], height = dims()[["h"]]))
}

shinyApp(ui, server)
