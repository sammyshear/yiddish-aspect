here::i_am("shiny/annotation_app/app.R")
library(shiny)
library(htmltools, include.only = "htmlEscape")
library(jsonlite, include.only = "fromJSON")
library(stringr)
library(tibble)

source(here::here("src/prep/WordAnnotations.R"), local = TRUE)

load_tag_config <- function(work) {
  tags_config <- fromJSON(file.path(work, "tags.json"))
  catalog <- fromJSON(file.path(work, "framenet_catalog.json"))
  frames <- catalog$frames
  if (!length(frames)) {
    frames <- data.frame(id = character(), name = character(),
                         definition = character(), category = character())
  }
  if (!is.data.frame(frames) || !all(c("id", "name", "definition") %in% names(frames))) {
    stop("Each frame needs an id, name, and definition.")
  }
  frames$id <- as.character(frames$id)
  for (field in c("id", "name", "definition")) {
    if (anyNA(frames[[field]]) || any(!nzchar(trimws(frames[[field]])))) {
      stop("Missing frame ", field, ".")
    }
  }
  if (anyDuplicated(frames$id) || anyDuplicated(frames$name) ||
      any(!grepl("^[0-9]+$", frames$id))) stop("Use unique FrameNet names and numeric IDs.")
  if (nrow(frames) && (length(catalog$release) != 1L ||
                      !is.character(catalog$release) || is.na(catalog$release) ||
                      !nzchar(trimws(catalog$release)))) {
    stop("Set the FrameNet release before adding frames.")
  }
  if (is.null(frames$category)) frames$category <- rep(NA_character_, nrow(frames))
  grouped <- !is.na(frames$category) & nzchar(frames$category)
  if (any(!frames$category[grouped] %in% tags_config$verb_tag)) {
    stop("Use a broad category from tags.json or omit the category.")
  }
  frames$category[!grouped] <- "Ungrouped"
  perfective <- tags_config$perfective
  if (!is.character(perfective) || !length(perfective) ||
      anyNA(perfective) || any(!nzchar(perfective)) || anyDuplicated(perfective)) {
    stop("Configure unique perfectivity choices in tags.json.")
  }
  list(frames = frames, perfective = perfective,
       category_order = unique(c(tags_config$verb_tag, "Ungrouped")))
}

highlight_word <- function(utterance, match_index) {
  locations <- str_locate_all(utterance, prefixed_verb_pattern)[[1]]
  if (match_index > nrow(locations)) return(utterance)
  start <- locations[match_index, "start"]
  end <- locations[match_index, "end"]
  escape <- htmlEscape
  HTML(paste0(escape(substr(utterance, 1L, start - 1L)),
              "<mark>", escape(substr(utterance, start, end)), "</mark>",
              escape(substring(utterance, end + 1L))))
}

annotation_app <- function(root = here::here()) {
  inputs <- load_word_inputs(root)
  config <- load_tag_config(inputs$work)
  frames <- config$frames
  path <- file.path(root, "data/for_analysis/annotations.csv")
  words <- inputs$words$word
  groups <- factor(frames$category, levels = config$category_order)
  choices <- lapply(split(seq_len(nrow(frames)), groups, drop = TRUE), function(rows) {
    rows <- rows[order(frames$name[rows])]
    setNames(frames$id[rows], frames$name[rows])
  })

  ui <- fluidPage(
    tags$head(tags$style(HTML("
      body { background: #f6f7f4; color: #22312b; }
      .container-fluid { max-width: 1440px; padding: 0 24px 32px; }
      h1 { margin: 26px 0 22px; font-size: 30px; }
      .panel-card { background: white; border: 1px solid #dce3df; border-radius: 8px; padding: 16px; }
      .word-grid { max-height: 68vh; overflow: auto; }
      .word-grid table { margin-bottom: 0; }
      .word-grid th { position: sticky; top: 0; background: #fff; }
      .word-grid button { border: 0; background: transparent; color: #175b47; text-align: left; padding: 0; }
      .word-grid tr.active-word td { background: #e3f0ea; }
      .example { padding: 12px 0; border-top: 1px solid #dce3df; }
      .example p { margin: 6px 0; }
      .context { color: #52645c; font-size: 0.92em; }
      .definition { white-space: pre-wrap; }
      mark { background: #ffe79a; }
      .actions { display: flex; flex-wrap: wrap; gap: 8px; }
    "))),
    tags$h1("Yiddish word annotation"),
    fluidRow(
      column(4, tags$div(class = "panel-card",
        textInput("query", "Filter words", width = "100%"),
        checkboxInput("hide_complete", "Hide completed"),
        checkboxInput("hide_incomplete", "Hide incomplete (including Needs review)"),
        textOutput("progress"),
        textOutput("perfectivity_counts"),
        tags$div(class = "word-grid", uiOutput("inventory"))
      )),
      column(8, tags$div(class = "panel-card",
        uiOutput("editor"),
        tags$div(class = "actions",
          actionButton("save", "Save"),
          actionButton("save_next", "Save and next", class = "btn-primary")
        ),
        uiOutput("definition"),
        uiOutput("examples")
      ))
    )
  )

  server <- function(input, output, session) {
    saved <- reactiveVal(read_word_annotations(path))
    first_incomplete <- function(rows, candidates = words) {
      pending <- candidates[!candidates %in% rows$word[rows$status == "Complete"]]
      if (length(pending)) pending[[1]] else NULL
    }
    selected <- reactiveVal(first_incomplete(isolate(saved())) %||% words[1])
    row_status <- reactive({
      values <- saved()$status[match(words, saved()$word)]
      replace(values, is.na(values), "Incomplete")
    })
    output$progress <- renderText({
      sprintf("%d of %d complete", sum(row_status() == "Complete"), length(words))
    })
    output$perfectivity_counts <- renderText({
      completed <- saved()$perfective[match(words[row_status() == "Complete"], saved()$word)]
      counts <- tabulate(match(completed, c("TRUE", "uncertain", "FALSE")), nbins = 3L)
      sprintf("Perfective %d · Uncertain %d · Non-perfective %d",
              counts[[1]], counts[[2]], counts[[3]])
    })
    output$inventory <- renderUI({
      statuses <- row_status()
      visible <- grepl(tolower(input$query %||% ""), tolower(words), fixed = TRUE)
      if (isTRUE(input$hide_complete)) visible <- visible & statuses != "Complete"
      if (isTRUE(input$hide_incomplete)) visible <- visible & statuses == "Complete"
      if (!any(visible)) return(tags$p("No words match these filters."))
      tags$table(class = "table table-condensed",
        tags$thead(tags$tr(tags$th("Word"), tags$th("Status"))),
        tags$tbody(lapply(which(visible), function(i) {
          tags$tr(class = if (identical(words[[i]], selected())) "active-word",
            tags$td(tags$button(type = "button", words[[i]],
              onclick = sprintf("Shiny.setInputValue('select_word', %d, {priority: 'event'})", i),
              `aria-current` = if (identical(words[[i]], selected())) "true" else NULL)),
            tags$td(statuses[[i]])
          )
        }))
      )
    })
    observeEvent(input$select_word, {
      req(input$select_word %in% seq_along(words))
      selected(words[[input$select_word]])
    })

    editor_id <- reactive(paste0("word_", match(selected(), words)))
    examples <- reactive(word_examples(inputs, selected()))
    output$examples <- renderUI({
      matches <- tryCatch(examples(), error = function(e) validate(need(FALSE, conditionMessage(e))))
      tagList(
        tags$h3(sprintf("Matched occurrences (%d)", nrow(matches))),
        if (nrow(matches) > 1L) {
          tags$p(class = "context",
            "Compare these examples for recurring senses. If they may need separate records, choose Needs review and describe the senses in the note.")
        },
        lapply(seq_len(nrow(matches)), function(i) {
          row <- matches[i, ]
          tags$article(class = "example",
            tags$strong(row$speaker),
            if (!is.na(row$context_before)) tags$p(class = "context",
              paste0("Before (", row$context_before_role, ")"), row$context_before),
            tags$p(highlight_word(row$utterance, row$match_index)),
            if (!is.na(row$context_after)) tags$p(class = "context",
              paste0("After (", row$context_after_role, ")"), row$context_after)
          )
        })
      )
    })

    output$editor <- renderUI({
      word <- selected()
      req(word %in% words)
      id <- NS(editor_id())
      rows <- isolate(saved())
      row <- rows[match(word, rows$word), ]
      frame <- if (is.na(row$frame_id)) "" else row$frame_id
      perfective <- if (is.na(row$perfective)) "" else row$perfective
      frame_options <- c(list("Choose a frame" = ""), choices)
      if (nzchar(frame) && !frame %in% frames$id) {
        frame_options <- c(frame_options, setNames(list(frame), paste("Unavailable frame", frame)))
      }
      tagList(
        tags$h2(word),
        selectizeInput(id("frame"), "FrameNet frame", frame_options, selected = frame, width = "100%"),
        if (!nrow(frames)) tags$p("The frame catalog is empty. You can save a word as Needs review while you curate it."),
        selectInput(id("perfective"), "Perfectivity",
          choices = unique(c("Choose perfectivity" = "", config$perfective, perfective[!perfective %in% c("", config$perfective)])),
          selected = perfective),
        checkboxInput(id("review"), "Needs review", value = isTRUE(row$status == "Needs review")),
        textAreaInput(id("note"), "Note (optional)", value = if (is.na(row$note)) "" else row$note, width = "100%")
      )
    })
    output$definition <- renderUI({
      frame <- input[[NS(editor_id(), "frame")]]
      if (is.null(frame) || !nzchar(frame)) return(NULL)
      i <- match(frame, frames$id)
      if (is.na(i)) return(tags$p("This frame ID is missing from the catalog."))
      tagList(tags$h3(frames$name[[i]]), tags$p(class = "definition", frames$definition[[i]]))
    })

    save <- function(advance) {
      id <- NS(editor_id())
      req(!is.null(input[[id("note")]]), !is.null(input[[id("review")]]))
      word <- selected()
      frame <- input[[id("frame")]] %||% ""
      perfective <- input[[id("perfective")]] %||% ""
      review <- isTRUE(input[[id("review")]])
      if (!review && (!frame %in% frames$id || !perfective %in% config$perfective)) {
        showNotification("Choose a catalog frame and perfectivity, or mark Needs review.", type = "warning")
        return()
      }
      row <- tibble(
        word = word, frame_id = na_if(frame, ""), perfective = na_if(perfective, ""),
        status = if (review) "Needs review" else "Complete", note = na_if(input[[id("note")]], "")
      )
      original <- isolate(saved())
      updated <- tryCatch(
        save_word_annotation(path, row, original[original$word == word, , drop = FALSE]),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error")
          NULL
        }
      )
      if (is.null(updated)) return()
      saved(updated)
      showNotification(paste("Saved", word), type = "message")
      if (advance) {
        later <- words[seq_along(words) > match(word, words)]
        next_word <- first_incomplete(updated, later) %||%
          first_incomplete(updated, setdiff(words, word))
        if (!is.null(next_word)) selected(next_word)
      }
    }
    observeEvent(input$save, save(FALSE))
    observeEvent(input$save_next, save(TRUE))
  }

  shinyApp(ui, server)
}

annotation_app()
