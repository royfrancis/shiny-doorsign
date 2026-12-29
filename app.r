## shiny-doorsign: A Shiny app to create door signs for offices
## Roy Francis

library(shiny)
library(bslib)
library(quarto)
library(markdown)
library(colourpicker)
library(shinyWidgets)

Sys.setlocale("LC_ALL", "en_US.UTF-8")
source("functions.r")
# temporary files are also deleted when the app is killed
fn_clean_after_exit(tempdir())

image_url <- "https://raw.githubusercontent.com/royfrancis/shiny-doorsign/HEAD/www/seo.jpg"
image_types <- c("image/png", "image/jpeg", "image/gif", "image/svg+xml")

background_choices <- get_asset_choices("www/backgrounds")
df_background <- build_picker_metadata(background_choices)
logo_choices <- get_asset_choices("www/logos", pattern = "\\.svg$")
df_logo <- build_picker_metadata(logo_choices)

# the input is created once, since the list is long. Shiny warns about long lists.
fonts <- c(default_font, readLines("google-fonts.txt"))
input_font <- suppressWarnings(selectizeInput(
  "in_font", "Font", choices = fonts, selected = defaults$font, width = "100%",
  options = list(maxOptions = length(fonts))
))

## ui --------------------------------------------------------------------------

# inputs for one person. They stay in the page when they are hidden, so no text is lost when the
# number of persons is changed.
ui_person <- function(i) {
  panel <- accordion_panel(
    paste("Person", i),
    icon = icon("circle-user", class = "fa-fw"),
    textInput(paste0("in_name_", i), "Name", value = default_persons[[i]]$name, width = "100%"),
    textAreaInput(paste0("in_text_", i), "Details", value = default_persons[[i]]$text, rows = 4, width = "100%"),
    uiOutput(paste0("ui_image_", i))
  )
  tagAppendAttributes(panel, "data-display-if" = sprintf("input.in_persons >= %d", i), "data-ns-prefix" = "")
}

ui <- page_fluid(
  title = "NBIS Doorsign",
  theme = bs_theme(
    preset = "zephyr", primary = "#A7C947",
    # the font is in www/fonts, so that the page does not need to load it from Google Fonts
    base_font = font_collection("Geist", "system-ui", "sans-serif"), "web-font-path" = "false"
  ),
  tags$head(
    tags$meta(property = "og:title", content = "NBIS Doorsign"),
    tags$meta(property = "og:description", content = "Generate door signs for offices"),
    tags$meta(property = "og:image", content = image_url),
    tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  lang = "en",
  card(
    class = "app-card",
    full_screen = TRUE,
    card_header(
      class = "app-card-header",
      tags$div(
        class = "app-header",
        span(tags$img(src = "logos/nbis.svg", style = "height:18px;"), style = "vertical-align:top;display:inline-block;"),
        span(tags$h5("•", style = "margin:0px;margin-left:6px;margin-right:6px;"), style = "vertical-align:top;display:inline-block;"),
        span(tags$h5("Doorsign", style = "margin:0px;"), style = "vertical-align:middle;display:inline-block;")
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        sliderInput("in_persons", "Number of persons", min = 1, max = max_persons, step = 1, value = defaults$persons, ticks = FALSE, width = "100%"),
        do.call(accordion, c(
          list(id = "settings", open = "Person 1"),
          lapply(seq_len(max_persons), ui_person),
          list(
            accordion_panel(
              "Logos",
              icon = icon("image", class = "fa-fw"),
              layout_columns(
                selectInput("in_logo_left_option", "Logo left", choices = c("Select", "Upload"), selected = "Select"),
                selectInput("in_logo_right_option", "Logo right", choices = c("Select", "Upload"), selected = "Select")
              ),
              layout_columns(
                uiOutput("ui_logo_left"),
                uiOutput("ui_logo_right")
              ),
              tooltip(fn_slider_input("in_logo_left_height"), number_settings$in_logo_left_height$help, placement = "right"),
              tooltip(fn_slider_input("in_logo_right_height"), number_settings$in_logo_right_height$help, placement = "right")
            ),
            accordion_panel(
              "Styling",
              icon = icon("palette", class = "fa-fw"),
              layout_columns(
                selectInput("in_background_option", "Background", choices = c("Select", "Upload"), selected = "Select"),
                uiOutput("ui_background")
              ),
              tooltip(
                input_font,
                "Type to search all Google fonts. Letters that a font does not have are taken from another font.",
                placement = "right"
              ),
              tooltip(fn_slider_input("in_fontsize"), number_settings$in_fontsize$help, placement = "right"),
              tooltip(fn_slider_input("in_tracking"), number_settings$in_tracking$help, placement = "right"),
              tooltip(fn_slider_input("in_image_height"), number_settings$in_image_height$help, placement = "right"),
              tooltip(fn_slider_input("in_gap_above"), number_settings$in_gap_above$help, placement = "right"),
              tooltip(fn_slider_input("in_gap_below"), number_settings$in_gap_below$help, placement = "right"),
              div(class = "help-note", "Font size, image height and gaps change with the number of persons."),
              layout_columns(
                tooltip(
                  colourInput("in_color_text", "Text color", value = defaults$color_text),
                  "Color for all text. A hexadecimal value."
                ),
                tooltip(
                  colourInput("in_color_trim", "Trim color", value = defaults$color_trim),
                  "Color for the line where the paper is cut or folded. A hexadecimal value."
                )
              ),
              checkboxInput("in_trim", "Show trim line", value = TRUE)
            )
          )
        )),
        popover(
          div(class = "help-note", HTML("<span><i class='fa fa-circle-info'></i></span><span style='margin-left:5px;'>Input guide</span>")),
          includeMarkdown("help.md"),
          title = "Input guide"
        ),
        # stays at the bottom while the inputs scroll
        div(
          class = "sidebar-actions",
          tooltip(
            input_task_button("btn_run", "Update", label_busy = "Creating preview ...", class = "w-100"),
            "Preview the door sign",
            placement = "top"
          ),
          layout_columns(
            style = "margin-top:5px;",
            tooltip(actionButton("btn_reset", "Reset", class = "btn-warning w-100"), "Reset all inputs", placement = "bottom"),
            uiOutput("ui_download"),
            col_widths = c(4, 8)
          )
        )
      ),
      uiOutput("out_pdf", fill = TRUE)
    ),
    card_footer(
      class = "app-footer",
      div(
        class = "help-note",
        paste0(format(Sys.time(), "%Y"), " NBIS • Version: ", fn_version()),
        HTML("• <a href='https://github.com/royfrancis/shiny-doorsign' target='_blank'><i class='fab fa-github'></i></a> • <a href='mailto:roy.francis@nbis.se' target='_blank'><i class='fa fa-envelope'></i></a>")
      )
    )
  )
)
ui <- fn_autocomplete_off(ui)

## -----------------------------------------------------------------------------
## server ----------------------------------------------------------------------

server <- function(session, input, output) {
  ## content block -------------------------------------------------------------
  ## create working directory, removed when the session ends

  wd <- fn_dir(session)
  job <- new.env()
  session$onSessionEnded(function() {
    cat(paste0("Removing working directory: ", wd, " ...\n"))
    fn_render_stop(job)
    fn_remove_dir(wd)
  })
  copy_dirs(wd)

  # image inputs are created again when this changes
  reset_n <- reactiveVal(0L)

  ## OBS: uploads --------------------------------------------------------------
  ## a file input that is created again keeps its last value on the server, so uploads are kept
  ## here and removed by reset

  uploads <- reactiveValues()
  upload_ids <- c(
    paste0("in_image_", seq_len(max_persons)),
    "in_background_upload", "in_logo_left_upload", "in_logo_right_upload"
  )
  lapply(upload_ids, function(id) {
    observeEvent(input[[id]], {
      uploads[[id]] <- input[[id]]
    })
  })

  ## OBS: in_persons -----------------------------------------------------------
  ## sizes that suit the number of persons

  fn_update_sizes <- function(n) {
    for (id in names(person_sizes)) {
      updateSliderInput(session, id, value = person_sizes[[id]][n])
    }
  }

  observeEvent(input$in_persons, fn_update_sizes(input$in_persons), ignoreInit = TRUE)

  ## UI: ui_image --------------------------------------------------------------
  ## ui to upload the image of every person

  lapply(seq_len(max_persons), function(i) {
    id <- paste0("ui_image_", i)
    output[[id]] <- renderUI({
      reset_n()
      tooltip(
        fileInput(
          paste0("in_image_", i), "Profile image",
          multiple = FALSE, accept = image_types, width = "100%", placeholder = "Upload image"
        ),
        paste0("Images with equal width and height work best. PNG, JPG, GIF or SVG, up to ", image_limit, " MB."),
        placement = "right"
      )
    })
    outputOptions(output, id, suspendWhenHidden = FALSE)
  })

  ## UI: ui_background, ui_logo_left, ui_logo_right ----------------------------
  ## ui to select or upload an image

  fn_image_ui <- function(kind, label, choices, metadata) {
    if (input[[paste0("in_", kind, "_option")]] == "Select") {
      shinyWidgets::pickerInput(
        paste0("in_", kind, "_select"), paste("Select", label),
        choices = choices, selected = defaults[[kind]],
        choicesOpt = list(content = metadata$img), multiple = FALSE
      )
    } else {
      tooltip(
        fileInput(
          paste0("in_", kind, "_upload"), paste("Upload", label),
          multiple = FALSE, accept = image_types, width = "100%", placeholder = "Upload image"
        ),
        paste0("PNG, JPG, GIF or SVG, up to ", image_limit, " MB."),
        placement = "right"
      )
    }
  }

  # the input is also empty when it is created again by changing the option
  lapply(c("background", "logo_left", "logo_right"), function(kind) {
    observeEvent(input[[paste0("in_", kind, "_option")]], {
      uploads[[paste0("in_", kind, "_upload")]] <- NULL
    }, ignoreInit = TRUE)
  })

  output$ui_background <- renderUI({
    reset_n()
    fn_image_ui("background", "background", background_choices, df_background)
  })

  output$ui_logo_left <- renderUI({
    reset_n()
    fn_image_ui("logo_left", "logo", logo_choices, df_logo)
  })

  output$ui_logo_right <- renderUI({
    reset_n()
    fn_image_ui("logo_right", "logo", logo_choices, df_logo)
  })

  # inputs in a closed section are also created again by reset
  for (id in c("ui_background", "ui_logo_left", "ui_logo_right")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  ## FN: fn_vars ---------------------------------------------------------------
  ## function to get meta variables

  fn_image <- function(kind, choices, label = kind) {
    handle_image_asset(
      option = input[[paste0("in_", kind, "_option")]],
      selected_value = input[[paste0("in_", kind, "_select")]],
      choices = choices,
      upload = uploads[[paste0("in_", kind, "_upload")]],
      workdir = wd,
      kind = label
    )
  }

  fn_vars <- reactive({
    n <- input$in_persons
    validate(need(isTRUE(n %in% seq_len(max_persons)), sprintf("The number of persons must be between 1 and %d.", max_persons)))
    validate(need(isTRUE(input$in_font %in% fonts), "The font is not in the list."))
    colors <- list(input$in_color_text, input$in_color_trim)
    validate(need(all(vapply(colors, fn_is_color, logical(1))), "Colors must be hexadecimal values."))

    persons <- lapply(seq_len(n), function(i) {
      name <- sanitize_text(input[[paste0("in_name_", i)]])
      validate(need(name, sprintf("Person %d: Name is required.", i)))
      compact_list(list(
        # quarto removes repeated items of a list, so that identical persons need a number
        id = i,
        name = name,
        text = sanitize_text(fn_keep_lines(input[[paste0("in_text_", i)]])),
        image = fn_person_image(uploads[[paste0("in_image_", i)]], wd, i)
      ))
    })

    compact_list(list(
      persons = persons,
      "profile-height" = fn_number(input, "in_image_height"),
      "gap-above" = fn_number(input, "in_gap_above"),
      "gap-below" = fn_number(input, "in_gap_below"),
      font = input$in_font,
      "font-size" = fn_number(input, "in_fontsize"),
      tracking = fn_number(input, "in_tracking"),
      "logo-left" = fn_image("logo_left", logo_choices, "left logo"),
      "logo-right" = fn_image("logo_right", logo_choices, "right logo"),
      "logo-left-height" = fn_number(input, "in_logo_left_height"),
      "logo-right-height" = fn_number(input, "in_logo_right_height"),
      "bg-image" = fn_image("background", background_choices),
      "text-color" = input$in_color_text,
      "trim-color" = if (isTRUE(input$in_trim)) input$in_color_trim else "none"
    ))
  })

  ## OBS: btn_run --------------------------------------------------------------
  ## the pdf is created in the background, so that other sessions are not blocked

  # the pdf or the error of the last run, the number of the reset it belongs to, and letters that
  # no font has
  store <- reactiveValues(result = NULL, run = 0L, reset = 0L, letters = NULL)

  task_pdf <- ExtendedTask$new(function(vars) {
    fn_render(wd, vars, job)
  })
  bind_task_button(task_pdf, "btn_run")

  observeEvent(input$btn_run, {
    # the last preview is kept when an input is not valid
    vars <- tryCatch(fn_vars(), validation = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 8)
      NULL
    })
    req(vars)
    store$run <- store$run + 1L
    store$reset <- reset_n()
    store$letters <- fn_unknown_letters(vars)
    task_pdf$invoke(vars)
  })

  observeEvent(task_pdf$status(), {
    if (!task_pdf$status() %in% c("success", "error")) return()
    # a result that is ready after a reset is not used
    if (store$reset != reset_n()) return()
    store$result <- tryCatch(
      list(path = task_pdf$result(), run = store$run),
      error = function(e) list(error = conditionMessage(e), run = store$run)
    )
    path <- store$result$path
    if (is.null(path)) return()
    pages <- fn_page_count(path)
    if (pages > 1) {
      showNotification(sprintf("The door sign has %d pages. Use less text, smaller images or a smaller font size to fit one page.", pages), type = "warning", duration = 10)
    }
    if (fn_font_missing(wd)) {
      showNotification("A font could not be downloaded from Google Fonts. Another font is used, and some letters can be printed as boxes.", type = "warning", duration = 10)
    }
    if (!is.null(store$letters)) {
      showNotification(paste0("No font has these letters and they can be printed as boxes: ", store$letters), type = "warning", duration = 10)
    }
  }, ignoreInit = TRUE)

  ## OUT: out_pdf --------------------------------------------------------------
  ## show pdf, the url is only valid for this session

  fn_pdf_url <- function(path) {
    session$registerDataObj("door-sign", path, function(data, req) {
      if (!file.exists(data)) {
        return(httpResponse(404, "text/plain", "Not found"))
      }
      httpResponse(200, "application/pdf", readBin(data, "raw", file.size(data)), list("Cache-Control" = "no-store"))
    })
  }

  output$out_pdf <- renderUI({
    res <- store$result
    if (is.null(res)) return(div(p("Click 'Update' to generate preview.")))
    if (!is.null(res$error)) stop(safeError(res$error))
    tags$iframe(class = "html-fill-item", src = fn_pdf_url(res$path), height = "100%", width = "100%")
  })

  ## DHL: btn_download ---------------------------------------------------------
  ## the button is only active when a pdf is available

  output$ui_download <- renderUI({
    if (!is.null(store$result$path) && task_pdf$status() != "running") {
      downloadButton("btn_download", "Download", style = "width:100%;")
    } else {
      tags$button(class = "btn btn-default", type = "button", disabled = NA, style = "width:100%;", icon("download"), "Download")
    }
  })

  output$btn_download <- downloadHandler(
    filename = "door-sign.pdf",
    content = function(file) {
      file.copy(store$result$path, file, overwrite = TRUE)
    }
  )

  ## OBS: btn_reset ------------------------------------------------------------
  ## observer for reset, asks first since all inputs are replaced

  observeEvent(input$btn_reset, {
    showModal(modalDialog(
      title = "Reset all inputs?",
      "All inputs go back to their defaults. Uploaded images and the preview are cleared.",
      footer = tagList(modalButton("Cancel"), actionButton("btn_reset_confirm", "Reset", class = "btn-warning")),
      size = "s"
    ))
  })

  observeEvent(input$btn_reset_confirm, {
    removeModal()
    updateSliderInput(session, "in_persons", value = defaults$persons)
    for (i in seq_len(max_persons)) {
      updateTextInput(session, paste0("in_name_", i), value = default_persons[[i]]$name)
      updateTextAreaInput(session, paste0("in_text_", i), value = default_persons[[i]]$text)
    }
    for (id in c("in_background_option", "in_logo_left_option", "in_logo_right_option")) {
      updateSelectInput(session, id, selected = "Select")
    }
    for (id in names(number_settings)) {
      updateSliderInput(session, id, value = number_settings[[id]]$value)
    }
    updateSelectizeInput(session, "in_font", selected = defaults$font)
    updateColourInput(session, "in_color_text", value = defaults$color_text)
    updateColourInput(session, "in_color_trim", value = defaults$color_trim)
    updateCheckboxInput(session, "in_trim", value = TRUE)
    for (id in upload_ids) uploads[[id]] <- NULL
    store$result <- NULL
    reset_n(reset_n() + 1L)
  })
}

## launch ----------------------------------------------------------------------

shinyApp(ui = ui, server = server)
